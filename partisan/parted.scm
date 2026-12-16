;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan parted)
  #:use-module (partisan parted errors)
  #:use-module (partisan parted operations)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (ice-9 exceptions)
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
  (name partition-spec-name %string
        "Partition name, written into the GPT partition entry (PARTLABEL on
Linux).")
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
  (letrec ((self
            (field-type
             (name 'partition-spec-list)
             (sanitiser
              (lambda* (value source)
                (unless (and (list? value)
                             (every partition-spec? value))
                  (raise-exception
                   (field-type-error self value source)))
                (let loop ((remaining value) (prior #f))
                  (match remaining
                    (() value)
                    ((current . rest)
                     (when (and prior
                                (<= (partition-spec-start-sector current)
                                    (partition-spec-end-sector prior)))
                       (raise-exception
                        (partition-order-error prior current)))
                     (loop rest current)))))))))
    self))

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
(define (compile-partition-operations device spec)
  "Emit the per-partition operation sequence for SPEC under DEVICE."
  (let ((number (partition-spec-number spec)))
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
          (partition-spec-flags spec)))))

(define (compile-operations table)
  "Return the ordered list of @code{parted-operation} records that
creates TABLE."
  (let ((device (gpt-table-device table)))
    (append
     (list (mklabel-op (device device)))
     (if (gpt-table-pmbr-boot? table)
         (list (set-pmbr-boot-op (device device)))
         '())
     (append-map (lambda (spec) (compile-partition-operations device spec))
                 (gpt-table-partitions table))
     (list (commit-op (device device))
           (sync-op (device device))))))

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

(define (flag-symbol->integer flag)
  "Translate FLAG, a symbol from @code{%partition-flag-name}, into the
libparted @code{PARTITION-FLAG-*} integer constant."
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

(define (open-table device-path)
  "Probe DEVICE-PATH, return its @code{<device>} record, raising
@code{&parted-error} when libparted refuses to open it."
  (let ((device (get-device device-path)))
    (unless device
      (raise-exception
       (parted-error
        (format #f "libparted can't to open ~s" device-path))))
    device))

(define (create-fresh-gpt device)
  "Create a fresh GPT label on DEVICE and return the resulting
@code{<disk>} record.  Raises @code{&parted-mklabel-failed} when
@code{disk-new-fresh} returns @code{#f}."
  (let ((disk (disk-new-fresh device (disk-type-get "gpt"))))
    (unless disk
      (raise-exception (parted-mklabel-error (device-path device))))
    disk))

(define %rereadpt-attempts 16)

(define (block-device-path? path)
  "Return @code{#t} when PATH is a block device."
  (catch 'system-error
    (lambda () (eq? 'block-special (stat:type (stat path))))
    (const #f)))

(define (rereadpt! device-path runtime)
  "Run the post-commit kernel sync dance for DEVICE-PATH through
RUNTIME's @code{exec} hook.  Returns when the device stops returning
non-zero, or after @code{%rereadpt-attempts} attempts.  Skips the
poll loop when DEVICE-PATH is a loop device."
  (define (loop-device? path)
    (string-prefix? "/dev/loop" path))
  (let loop ((remaining %rereadpt-attempts))
    (cond
     ((loop-device? device-path) #t)
     ((<= remaining 0) #t)
     (else
      (let ((status ((runtime-exec runtime)
                     "blockdev" "--rereadpt" device-path)))
        (if (eqv? status 0)
            #t
            (loop (- remaining 1))))))))

(define (init-parted!)
  (probe-all-devices!)
  (exception-set-handler
   (lambda (_exception) EXCEPTION-OPTION-UNHANDLED)))

(define (apply-mklabel device-path)
  "Open DEVICE-PATH, create a fresh GPT label on it, and return the
resulting @code{(device . disk)} pair."
  (let* ((device (open-table device-path))
         (disk (create-fresh-gpt device)))
    (cons device disk)))

(define (apply-mkpart disk operation)
  "Run a @code{mkpart-op} against DISK and return the resulting
@code{<partition>} record."
  (let* ((filesystem-type
          (filesystem-type-get
           (mkpart-op-filesystem-type-name operation)))
         (device (mkpart-op-device operation))
         (start (mkpart-op-start-sector operation))
         (end (mkpart-op-end-sector operation))
         (partition (partition-new
                     disk
                     #:type PARTITION-TYPE-NORMAL
                     #:filesystem-type filesystem-type
                     #:start start
                     #:end end))
         (constraint (constraint-any (disk-device disk))))
    (unless (disk-add-partition disk partition constraint)
      (raise-exception
       (parted-error
        (format #f "libparted refused to add partition ~a on ~a"
                (mkpart-op-number operation)
                device))))
    partition))

(define (apply-set-name partition operation)
  (partition-set-name partition (set-name-op-name operation)))

(define (apply-set-system partition operation)
  (let ((filesystem-type
         (filesystem-type-get
          (set-system-op-filesystem-type-name operation))))
    (partition-set-system partition filesystem-type)))

(define (apply-set-flag partition operation)
  (let ((flag (flag-symbol->integer (set-flag-op-flag operation))))
    (partition-set-flag partition flag 1)))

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
  (dynamic-wind
    init-parted!
    (lambda ()
      (match operations
        (((? mklabel-op? first-op) . rest)
         (match (apply-mklabel (mklabel-op-device first-op))
           ((device . disk)
            ;; Walk the partition operations.
            (let loop ((remaining rest) (current-partition #f))
              (match remaining
                (() #t)
                ((operation . rest)
                 (cond
                  ((set-pmbr-boot-op? operation)
                   (apply-set-pmbr-boot disk)
                   (loop rest current-partition))
                  ((mkpart-op? operation)
                   (loop rest (apply-mkpart disk operation)))
                  ((set-name-op? operation)
                   (apply-set-name current-partition operation)
                   (loop rest current-partition))
                  ((set-system-op? operation)
                   (apply-set-system current-partition operation)
                   (loop rest current-partition))
                  ((set-flag-op? operation)
                   (apply-set-flag current-partition operation)
                   (loop rest current-partition))
                  ((commit-op? operation)
                   (commit-disk! disk operation)
                   (loop rest current-partition))
                  ((sync-op? operation)
                   ;; Syncing a committed file device would abort inside
                   ;; libparted.
                   (when (block-device-path? (sync-op-device operation))
                     (device-sync device)
                     (rereadpt! (sync-op-device operation) runtime))
                   (loop rest current-partition)))))))))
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
  (let ((operations (compile-operations table)))
    (if (runtime-dry-run? runtime)
        (for-each (lambda (vector)
                    (apply (runtime-exec runtime) vector))
                  (operations->commands operations))
        (apply-operations! operations runtime))))
