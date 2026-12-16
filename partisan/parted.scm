;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan parted)
  #:use-module (partisan parted errors)
  #:use-module (partisan parted operations)
  #:use-module (partisan runtime)
  #:use-module ((partisan tools util-linux) #:select (blockdev-rereadpt!))
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module ((parted device)
                #:select (device-sync
                          get-device
                          probe-all-devices!))
  #:use-module ((parted disk)
                #:select (DISK-FLAG-GPT-PMBR-BOOT
                          PARTITION-FLAG-BIOS-GRUB
                          PARTITION-FLAG-BOOT
                          PARTITION-FLAG-ESP
                          PARTITION-FLAG-HIDDEN
                          PARTITION-FLAG-LBA
                          PARTITION-FLAG-LEGACY-BOOT
                          PARTITION-FLAG-LVM
                          PARTITION-FLAG-MSFT-DATA
                          PARTITION-FLAG-MSFT-RESERVED
                          PARTITION-FLAG-RAID
                          PARTITION-FLAG-ROOT
                          PARTITION-FLAG-SWAP
                          PARTITION-TYPE-NORMAL
                          data-partition?
                          disk-add-partition
                          disk-commit
                          disk-new
                          disk-new-fresh
                          disk-partitions
                          disk-set-flag
                          disk-type-get
                          partition-new
                          partition-set-flag
                          partition-set-name
                          partition-set-system))
  #:use-module ((parted exception)
                #:select (EXCEPTION-OPTION-UNHANDLED
                          exception-set-handler))
  #:use-module ((parted filesystem)
                #:select (filesystem-type-get))
  #:use-module ((parted constraint)
                #:select (constraint-any))
  #:use-module ((parted structs)
                #:select (device-path
                          disk-device))
  #:export (%partition-flag-name
            %gpt-partition-name

            gpt-table
            gpt-table?
            gpt-table-schema
            gpt-table-device
            gpt-table-partitions
            gpt-table-pmbr-boot?

            partition-spec
            partition-spec?
            partition-spec-schema
            partition-spec-number
            partition-spec-name
            partition-spec-start-sector
            partition-spec-end-sector
            partition-spec-filesystem-type-name
            partition-spec-flags

            compile-operations
            operation->command
            operations->commands
            apply-operations!
            commit-partitions!

            data-partitions))

;; This code partially comes from Guix' gnu/installer/parted.scm,
;; check it out, it's pretty cool.

;; Symbolic names for GPT partition flags.  Each
;; symbol is translated to a libparted PARTITION-FLAG-*.
(define %partition-flag-name
  (enumeration bios-grub boot esp hidden lba legacy-boot lvm
               msft-data msft-reserved raid root swap))

;; libparted 3.7 converts a GPT partition name to UCS-2LE, terminating
;; NUL included, into the 72 bytes of the GPT entry
;; (gpt_partition_set_name in libparted/labels/gpt.c).  A character
;; outside the Basic Multilingual Plane fails the conversion and leaves
;; the name empty; a 36th character leaves no room for the NUL and makes
;; libparted warn, more are cut off.
(define %gpt-partition-name-max-length 35)

;; A GPT partition name: text normalized to NFC, at most
;; %gpt-partition-name-max-length characters, all in the Basic
;; Multilingual Plane.
(define %gpt-partition-name
  (field-type
   (name 'gpt-partition-name)
   (sanitiser
    (lambda* (value source)
      (define (basic-multilingual-plane? char)
        (<= (char->integer char) #xFFFF))
      (define name
        (and (string? value) (string-normalize-nfc value)))
      (if (and name
               (<= (string-length name) %gpt-partition-name-max-length)
               (string-every basic-multilingual-plane? name))
          name
          (raise-exception
           (field-type-error %gpt-partition-name value source)))))
   (example "root")))

(define (parted-error message)
  (make-exception
   (make-parted-error)
   (make-exception-with-message message)
   (make-exception-with-origin 'partisan)))

(define (parted-mklabel-error device-path)
  (make-exception
   (make-parted-mklabel-failed device-path)
   (make-exception-with-message
    (format #f "libparted refused to create a GPT label on ~a"
            device-path))
   (make-exception-with-origin 'partisan)))

(define (destructive-operation-error device-path)
  (make-exception
   (make-destructive-operation-refused device-path)
   (make-exception-with-message
    (format #f "refusing to perform destructive operation on ~a: \
the runtime is not authorised"
            device-path))
   (make-exception-with-origin 'partisan)))

;;;
;;; Partitions
;;;

(define-schema <partition-spec> partition-spec
  make-partition-spec partition-spec?

  partition-spec-schema
  (number partition-spec-number %integer
          "1 based GPT slot number this partition occupies.")
  (name partition-spec-name %gpt-partition-name
        "Partition name, written into the GPT partition entry (PARTLABEL on
Linux).  At most 35 characters, none outside the Unicode Basic
Multilingual Plane.")
  (start-sector partition-spec-start-sector %integer
                "First LBA sector belonging to this partition.")
  (end-sector partition-spec-end-sector %integer
              "Last LBA sector belonging to this partition (inclusive).")
  (filesystem-type-name partition-spec-filesystem-type-name %string
                        "Filesystem type string passed to \
libparted's @code{filesystem-type-get}, for example @code{\"fat32\"}, \
@code{\"ext4\"} or @code{\"linux-swap(v1)\"}.")
  (flags partition-spec-flags (list-of %partition-flag-name)
         "Symbolic GPT partition flags applied to the slot."
         (default '())))

(define (partition-order-error prior current)
  (make-exception
   (make-partition-order-violation prior current)
   (make-exception-with-message
    (format #f "partition ~a starts at sector ~a, \
which is not strictly after partition ~a's end sector ~a"
            (partition-spec-number current)
            (partition-spec-start-sector current)
            (partition-spec-number prior)
            (partition-spec-end-sector prior)))
   (make-exception-with-origin 'partisan)))

;;;
;;; GPT partition table
;;;

(define %partition-spec-list
  (field-type
   (name 'partition-spec-list)
   (sanitiser
    (lambda* (value source)
      (define (check-order remaining prior)
        (match remaining
          (() value)
          ((current . rest)
           (when (and prior
                      (<= (partition-spec-start-sector current)
                          (partition-spec-end-sector prior)))
             (raise-exception
              (partition-order-error prior current)))
           (check-order rest current))))
      (unless (and (list? value)
                   (every partition-spec? value))
        (raise-exception
         (field-type-error %partition-spec-list value source)))
      (check-order value #f)))))

(define-schema <gpt-table> gpt-table
  make-gpt-table gpt-table?

  gpt-table-schema
  (device gpt-table-device %absolute-file-name
          "Absolute file name of the block device the table will be \
written to.")
  (partitions gpt-table-partitions %partition-spec-list
              "List of @code{<partition-spec>} values, ascending and \
non overlapping by sector range."
              (default '()))
  (pmbr-boot? gpt-table-pmbr-boot? %boolean
              "Whether to set the @code{DISK-FLAG-GPT-PMBR-BOOT} flag, \
needed by BIOS firmware that boots via the protective MBR."
              (default #f)))

;;;
;;; Compilation: lower gpt-table records into list of operations.
;;;

;; See Guix issue #55549
;; Emit the per-partition operation sequence for SPEC under DEVICE.
(define (compile-partition-operations device spec)
  (define number (partition-spec-number spec))
  (append
   (list (mkpart-op
          (device device)
          (number number)
          (start-sector (partition-spec-start-sector spec))
          (end-sector (partition-spec-end-sector spec))
          (filesystem-type-name (partition-spec-filesystem-type-name spec)))
         (set-name-op
          (device device)
          (number number)
          (name (partition-spec-name spec)))
         (set-system-op
          (device device)
          (number number)
          (filesystem-type-name (partition-spec-filesystem-type-name spec))))
   (map (lambda (flag)
          (set-flag-op
           (device device)
           (number number)
           (flag flag)))
        (partition-spec-flags spec))))

(define (compile-operations table)
  "Return the ordered list of @code{parted-operation} records that
creates TABLE."
  (define device (gpt-table-device table))
  (append
   (list (mklabel-op (device device)))
   (if (gpt-table-pmbr-boot? table)
       (list (set-pmbr-boot-op (device device)))
       '())
   (append-map (lambda (spec) (compile-partition-operations device spec))
               (gpt-table-partitions table))
   (list (commit-op (device device))
         (sync-op (device device)))))

;;;
;;; Render lists of operation records to list of commands.
;;;

(define (operation->command operation)
  "Render OPERATION, a parted-operation record, into a list of
strings shaped like an argv."
  (match operation
    ((? mklabel-op?
        (= mklabel-op-device device))
     (list "libparted" "mklabel" device "gpt"))
    ((? mkpart-op?
        (= mkpart-op-device device)
        (= mkpart-op-number number)
        (= mkpart-op-start-sector start-sector)
        (= mkpart-op-end-sector end-sector)
        (= mkpart-op-filesystem-type-name filesystem-type-name))
     (list "libparted" "mkpart" device
           (number->string number)
           (number->string start-sector)
           (number->string end-sector)
           filesystem-type-name))
    ((? set-name-op?
        (= set-name-op-device device)
        (= set-name-op-number number)
        (= set-name-op-name name))
     (list "libparted" "set-name" device
           (number->string number)
           name))
    ((? set-system-op?
        (= set-system-op-device device)
        (= set-system-op-number number)
        (= set-system-op-filesystem-type-name filesystem-type-name))
     (list "libparted" "set-system" device
           (number->string number)
           filesystem-type-name))
    ((? set-flag-op?
        (= set-flag-op-device device)
        (= set-flag-op-number number)
        (= set-flag-op-flag flag))
     (list "libparted" "set-flag" device
           (number->string number)
           (symbol->string flag)
           "on"))
    ((? set-pmbr-boot-op?
        (= set-pmbr-boot-op-device device))
     (list "libparted" "set-pmbr-boot" device "on"))
    ((? commit-op?
        (= commit-op-device device))
     (list "libparted" "commit" device))
    ((? sync-op?
        (= sync-op-device device))
     (list "blockdev" "--rereadpt" device))
    (_
     (raise-exception
      (parted-error
       (format #f "operation->command: not a parted operation: ~s"
               operation))))))

(define (operations->commands operations)
  "Apply @code{operation->command} to each element of
OPERATIONS and return the resulting list."
  (map operation->command operations))

;; Translate FLAG, a symbol from %partition-flag-name, into the
;; libparted PARTITION-FLAG-* integer constant.
(define (flag-symbol->integer flag)
  (match flag
    ('bios-grub     PARTITION-FLAG-BIOS-GRUB)
    ('boot          PARTITION-FLAG-BOOT)
    ('esp           PARTITION-FLAG-ESP)
    ('hidden        PARTITION-FLAG-HIDDEN)
    ('lba           PARTITION-FLAG-LBA)
    ('legacy-boot   PARTITION-FLAG-LEGACY-BOOT)
    ('lvm           PARTITION-FLAG-LVM)
    ('msft-data     PARTITION-FLAG-MSFT-DATA)
    ('msft-reserved PARTITION-FLAG-MSFT-RESERVED)
    ('raid          PARTITION-FLAG-RAID)
    ('root          PARTITION-FLAG-ROOT)
    ('swap          PARTITION-FLAG-SWAP)))

(define (data-partitions disk)
  "Return only the data partitions of DISK, filtering out
free-space, metadata and protected slots."
  (filter data-partition? (disk-partitions disk)))

;; Probe DEVICE-PATH, return its <device> record, raising &parted-error
;; when libparted refuses to open it.
(define (open-table device-path)
  (define device (get-device device-path))
  (unless device
    (raise-exception
     (parted-error
      (format #f "libparted can't to open ~s" device-path))))
  device)

;; Create a fresh GPT label on DEVICE and return the resulting <disk>
;; record.  Raises &parted-mklabel-failed when disk-new-fresh returns #f.
(define (create-fresh-gpt device)
  (define disk (disk-new-fresh device (disk-type-get "gpt")))
  (unless disk
    (raise-exception (parted-mklabel-error (device-path device))))
  disk)

(define %rereadpt-attempts 16)

;; Return #t when PATH is a block device.
(define (block-device-path? path)
  (with-exception-handler
      (lambda (exception)
        (if (eq? 'system-error (exception-kind exception))
            #f
            (raise-exception exception)))
    (lambda () (eq? 'block-special (stat:type (stat path))))
    #:unwind? #t))

;; Run the post-commit kernel sync dance for DEVICE-PATH through
;; RUNTIME's exec hook.  Returns when the device stops returning
;; non-zero, or after %rereadpt-attempts attempts.  Skips the poll loop
;; when DEVICE-PATH is a loop device.
(define (rereadpt! device-path runtime)
  (define (loop-device? path)
    (string-prefix? "/dev/loop" path))
  (define (poll remaining)
    (or (<= remaining 0)
        (eqv? 0 (blockdev-rereadpt! runtime device-path))
        (poll (- remaining 1))))
  (or (loop-device? device-path)
      (poll %rereadpt-attempts)))

(define (init-parted!)
  (probe-all-devices!)
  (exception-set-handler
   (lambda (_exception) EXCEPTION-OPTION-UNHANDLED)))

;; Open DEVICE-PATH, create a fresh GPT label on it, and return the
;; resulting (device . disk) pair.
(define (apply-mklabel device-path)
  (define device (open-table device-path))
  (define disk (create-fresh-gpt device))
  (cons device disk))

;; Run a mkpart-op against DISK and return the resulting <partition>
;; record.
(define (apply-mkpart disk operation)
  (define filesystem-type
    (filesystem-type-get
     (mkpart-op-filesystem-type-name operation)))
  (define device (mkpart-op-device operation))
  (define start (mkpart-op-start-sector operation))
  (define end (mkpart-op-end-sector operation))
  (define partition (partition-new
                     disk
                     #:type PARTITION-TYPE-NORMAL
                     #:filesystem-type filesystem-type
                     #:start start
                     #:end end))
  (define constraint (constraint-any (disk-device disk)))
  (unless (disk-add-partition disk partition constraint)
    (raise-exception
     (parted-error
      (format #f "libparted refused to add partition ~a on ~a"
              (mkpart-op-number operation)
              device))))
  partition)

(define (apply-set-name partition operation)
  (partition-set-name partition (set-name-op-name operation)))

(define (apply-set-system partition operation)
  (define filesystem-type
    (filesystem-type-get
     (set-system-op-filesystem-type-name operation)))
  (partition-set-system partition filesystem-type))

(define (apply-set-flag partition operation)
  (define flag (flag-symbol->integer (set-flag-op-flag operation)))
  (partition-set-flag partition flag 1))

(define (apply-set-pmbr-boot disk)
  (disk-set-flag disk DISK-FLAG-GPT-PMBR-BOOT 1))

(define (commit-disk! disk operation)
  (unless (disk-commit disk)
    (raise-exception
     (parted-error
      (format #f "libparted refused to commit table on ~a"
              (commit-op-device operation))))))

(define (apply-operations! operations runtime)
  "Execute OPERATIONS' side-effects against libparted.

The first operation must be a @code{mklabel-op}.  The last two
operations must be a @code{commit-op} followed by a @code{sync-op}."
  ;; Walk the partition operations.
  (define (walk-operations device disk remaining current-partition)
    (define (next rest partition)
      (walk-operations device disk rest partition))
    (match remaining
      (() #t)
      ((operation . rest)
       (match operation
         ((? set-pmbr-boot-op?)
          (apply-set-pmbr-boot disk)
          (next rest current-partition))
         ((? mkpart-op?)
          (next rest (apply-mkpart disk operation)))
         ((? set-name-op?)
          (apply-set-name current-partition operation)
          (next rest current-partition))
         ((? set-system-op?)
          (apply-set-system current-partition operation)
          (next rest current-partition))
         ((? set-flag-op?)
          (apply-set-flag current-partition operation)
          (next rest current-partition))
         ((? commit-op?)
          (commit-disk! disk operation)
          (next rest current-partition))
         ((? sync-op?)
          ;; Syncing a committed file device would abort inside
          ;; libparted.
          (when (block-device-path? (sync-op-device operation))
            (device-sync device)
            (rereadpt! (sync-op-device operation) runtime))
          (next rest current-partition))
         (_ *unspecified*)))))
  (dynamic-wind
    init-parted!
    (lambda ()
      (match operations
        (((? mklabel-op? first-op) . rest)
         (match (apply-mklabel (mklabel-op-device first-op))
           ((device . disk)
            (walk-operations device disk rest #f))))
        (_
         (raise-exception
          (parted-error
           "apply-operations! expects a list beginning with mklabel-op")))))
    (const #t)))

;;;
;;; The commit API
;;;

(define (commit-partitions! table runtime)
  "Drive the commit of TABLE through RUNTIME.

When @code{(runtime-destroy? RUNTIME)} is false, raise
@code{&destructive-operation-refused}.

When @code{(runtime-dry-run? RUNTIME)} is true, store every operation
in a list of commands and passi it to @code{(runtime-exec RUNTIME)}.

Otherwise, execute the operations against libparted."
  (unless (runtime-destroy? runtime)
    (raise-exception
     (destructive-operation-error (gpt-table-device table))))
  (define operations (compile-operations table))
  (if (runtime-dry-run? runtime)
      (for-each (lambda (vector)
                  (apply (runtime-exec runtime) vector))
                (operations->commands operations))
      (apply-operations! operations runtime)))
