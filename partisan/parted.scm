;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan parted)
  #:use-module ((partisan errors) #:select (unreadable-device-error))
  #:use-module (partisan parted errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module ((parted device)
                #:select (get-device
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
                          disk-get-flag
                          disk-new
                          disk-new-fresh
                          disk-partitions
                          disk-remove-partition*
                          disk-set-flag
                          disk-type-get
                          partition-get-flag
                          partition-get-name
                          partition-is-flag-available?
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
                          device-sector-size
                          disk-device
                          disk-disk-type
                          disk-type-name
                          geometry-end
                          geometry-start
                          partition-geom
                          partition-number))
  #:export (%sector-size

            %partition-flag-name
            %partition-flags
            %gpt-partition-name
            %pending-partition-name-prefix
            pending-partition-name
            pending-partition-name?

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

            observed-partition
            observed-partition?
            observed-partition-number
            observed-partition-name
            observed-partition-start-sector
            observed-partition-end-sector
            observed-partition-flags

            table-observation
            table-observation?
            table-observation-device
            table-observation-label
            table-observation-partitions
            table-observation-pmbr-boot?
            table-observation-sector-size

            table-edit->string
            table-edits->command
            read-partition-table
            commit-partition-table!

            data-partitions))

;; This code partially comes from Guix' gnu/installer/parted.scm,
;; check it out, it's pretty cool.

;; Symbolic names for GPT partition flags.  Each
;; symbol is translated to a libparted PARTITION-FLAG-*.
(define %partition-flag-name
  (enumeration bios-grub boot esp hidden lba legacy-boot lvm
               msft-data msft-reserved raid root swap))

;; libparted 3.7 stores the name as NUL-terminated UCS-2LE in 72 bytes
;; ('gpt_partition_set_name'): a character outside the BMP empties it, and a
;; 36th leaves no room for the NUL.
(define %gpt-partition-name-max-length 35)

(define %pending-partition-name-prefix "partisan-pending-")

(define (pending-partition-name number)
  "Return the name partition NUMBER carries while its content is made."
  (string-append %pending-partition-name-prefix (number->string number)))

(define (pending-partition-name? name)
  "Return @code{#t} when NAME marks a partition whose content is not
complete."
  (string-prefix? %pending-partition-name-prefix name))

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
               (string-every basic-multilingual-plane? name)
               (not (pending-partition-name? name)))
          name
          (raise-exception
           (field-type-error %gpt-partition-name value source)))))
   (example "root")))

;;;
;;; Geometry.
;;;

;; Logical sector size in bytes: the 512-byte LBA unit libparted assumes
;; for regular files, and the unit of the start-sector and end-sector
;; fields of <partition>.
(define %sector-size 512)

(define (sectors-per-device-sector device)
  (quotient (device-sector-size device) %sector-size))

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
                        "libparted filesystem type, such as @code{\"fat32\"} \
or @code{\"linux-swap(v1)\"}.")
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
;;; Reading partition tables.
;;;

;; The flags of '%partition-flag-name', in the order they are read.
(define %partition-flags
  '(bios-grub boot esp hidden lba legacy-boot lvm msft-data msft-reserved
    raid root swap))

(define-record-type* <observed-partition> observed-partition
  make-observed-partition observed-partition?
  (number observed-partition-number)
  (name observed-partition-name)
  (start-sector observed-partition-start-sector)
  (end-sector observed-partition-end-sector)
  (flags observed-partition-flags (default '())))

;; The partition table of DEVICE as read from the medium.  LABEL is the
;; libparted label type, such as "gpt" or "msdos", or #f when libparted
;; recognises none.  PARTITIONS and PMBR-BOOT? are only read for "gpt".
;; SECTOR-SIZE is the logical sector size of the medium in bytes, read
;; whatever the label.
(define-record-type* <table-observation> table-observation
  make-table-observation table-observation?
  (device table-observation-device)
  (label table-observation-label (default #f))
  (partitions table-observation-partitions (default '()))
  (pmbr-boot? table-observation-pmbr-boot? (default #f))
  (sector-size table-observation-sector-size (default %sector-size)))

(define (parted-error message)
  (make-exception
   (make-parted-error)
   (make-exception-with-message message)
   (make-exception-with-origin 'partisan)))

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

;; Make libparted report failures through return values instead of
;; asking questions, and refresh its device list.
(define (init-parted!)
  (probe-all-devices!)
  (exception-set-handler
   (lambda (_exception) EXCEPTION-OPTION-UNHANDLED)))

;; Raise &unreadable-device when DEVICE-PATH exists but the process may
;; not read it.  libparted would fail to open it and say only that it
;; can't, after its device-mapper probe printed errors about
;; /dev/mapper/control: check before 'init-parted!'.
(define (assert-device-readable device-path)
  (when (and (file-exists? device-path)
             (not (access? device-path R_OK)))
    (raise-exception (unreadable-device-error device-path))))

;; Return the libparted <device> of DEVICE-PATH, raising &parted-error
;; when libparted can't open it.  guile-parted 0.0.7 dereferences the
;; NULL libparted returns for a missing file instead of returning #f.
(define (open-device device-path)
  (define device
    (and (file-exists? device-path)
         (false-if-exception (get-device device-path))))
  (unless device
    (raise-exception
     (parted-error
      (format #f "libparted can't open ~s" device-path))))
  device)

(define (partition->observed partition factor)
  (define (set? flag)
    (define value (flag-symbol->integer flag))
    (and (partition-is-flag-available? partition value)
         (partition-get-flag partition value)))
  (observed-partition
   (number (partition-number partition))
   (name (string-normalize-nfc (partition-get-name partition)))
   (start-sector (* factor (geometry-start (partition-geom partition))))
   (end-sector (- (* factor (+ 1 (geometry-end (partition-geom partition))))
                  1))
   (flags (filter set? %partition-flags))))

(define (read-partition-table device-path)
  "Read the partition table of DEVICE-PATH, a block device or a disk
image, with libparted and return a @code{<table-observation>}."
  (assert-device-readable device-path)
  (init-parted!)
  (define device (open-device device-path))
  (define disk (disk-new device))
  (define label (and disk (disk-type-name (disk-disk-type disk))))
  (define factor (sectors-per-device-sector device))
  (define medium-sector-size (device-sector-size device))
  (if (equal? label "gpt")
      (table-observation
       (device device-path)
       (label label)
       (sector-size medium-sector-size)
       (partitions (sort (map (lambda (partition)
                                (partition->observed partition factor))
                              (data-partitions disk))
                         (lambda (left right)
                           (< (observed-partition-number left)
                              (observed-partition-number right)))))
       ;; guile-parted 0.0.7 returns libparted's int as is.
       (pmbr-boot? (match (disk-get-flag disk DISK-FLAG-GPT-PMBR-BOOT)
                     ((? integer? value) (not (zero? value)))
                     (value (and value #t)))))
      (table-observation
       (device device-path)
       (label label)
       (sector-size medium-sector-size))))

;;;
;;; Table edits: the changes one commit makes to a partition table.
;;;
;;;   (label)                 write a new, empty GPT label
;;;   (delete NUMBER)         remove partition NUMBER
;;;   (add PARTITION-SPEC)    add a partition with its pending name, see
;;;                           'pending-partition-name', and set its system
;;;                           and its flags
;;;   (set-name NUMBER NAME)  rename partition NUMBER
;;;   (set-flag NUMBER FLAG)  set FLAG on partition NUMBER
;;;   (set-pmbr-boot ON?)     set or clear the protective MBR boot flag
;;;
;;; Their text form reuses the commands of parted(8), as listed by
;;; 'parted --help' in GNU parted 3.7.
;;;

(define (table-edit->string edit)
  "Return EDIT, a table edit, as text naming the equivalent parted(8)
command."
  (match edit
    (('label) "mklabel gpt")
    (('delete number) (format #f "rm ~a" number))
    (('add spec)
     (format #f "mkpart ~a ~s ~s ~a ~a~{ set:~a~}"
             (partition-spec-number spec)
             (pending-partition-name (partition-spec-number spec))
             (partition-spec-filesystem-type-name spec)
             (partition-spec-start-sector spec)
             (partition-spec-end-sector spec)
             (partition-spec-flags spec)))
    (('set-name number name) (format #f "name ~a ~s" number name))
    (('set-flag number flag) (format #f "set ~a ~a on" number flag))
    (('set-pmbr-boot on?)
     (format #f "disk_set pmbr_boot ~a" (if on? "on" "off")))))

(define (table-edits->command device edits)
  "Return the argv-shaped list of strings standing for committing EDITS
to DEVICE: what dry runs record and plans print."
  (cons* "libparted" "commit" device (map table-edit->string edits)))

;; Return the data partition of DISK numbered NUMBER, or raise.
(define (partition-numbered disk number)
  (or (find (lambda (partition) (= number (partition-number partition)))
            (data-partitions disk))
      (raise-exception
       (parted-error
        (format #f "no partition ~a on ~a" number
                (gpt-device-path disk))))))

(define (gpt-device-path disk)
  (device-path (disk-device disk)))

(define (add-partition! disk spec)
  (define filesystem-type
    (filesystem-type-get (partition-spec-filesystem-type-name spec)))
  (define factor (sectors-per-device-sector (disk-device disk)))
  (define start (partition-spec-start-sector spec))
  (define end (partition-spec-end-sector spec))
  (unless (and (zero? (modulo start factor))
               (zero? (modulo (+ end 1) factor)))
    (raise-exception
     (parted-error
      (format #f "partition ~a of ~a must start and end on the ~a-byte \
sectors of the device"
              (partition-spec-number spec) (gpt-device-path disk)
              (* factor %sector-size)))))
  (define partition
    (partition-new disk
                   #:type PARTITION-TYPE-NORMAL
                   #:filesystem-type filesystem-type
                   #:start (quotient start factor)
                   #:end (- (quotient (+ end 1) factor) 1)))
  (unless (disk-add-partition disk partition
                              (constraint-any (disk-device disk)))
    (raise-exception
     (parted-error
      (format #f "libparted refused to add partition ~a on ~a"
              (partition-spec-number spec) (gpt-device-path disk)))))
  (unless (= (partition-number partition) (partition-spec-number spec))
    (raise-exception
     (parted-error
      (format #f "libparted numbered partition ~a of ~a as ~a"
              (partition-spec-number spec) (gpt-device-path disk)
              (partition-number partition)))))
  (partition-set-name partition
                      (pending-partition-name (partition-spec-number spec)))
  (partition-set-system partition filesystem-type)
  (for-each (lambda (flag)
              (partition-set-flag partition (flag-symbol->integer flag) 1))
            (partition-spec-flags spec)))

(define (apply-table-edit! disk edit)
  (match edit
    (('delete number)
     (disk-remove-partition* disk (partition-numbered disk number)))
    (('add spec)
     (add-partition! disk spec))
    (('set-name number name)
     (partition-set-name (partition-numbered disk number) name))
    (('set-flag number flag)
     (partition-set-flag (partition-numbered disk number)
                         (flag-symbol->integer flag) 1))
    (('set-pmbr-boot on?)
     (disk-set-flag disk DISK-FLAG-GPT-PMBR-BOOT (if on? 1 0)))))

(define (edited-disk device device-path edits)
  (match edits
    ((('label) . _)
     (or (disk-new-fresh device (disk-type-get "gpt"))
         (raise-exception
          (parted-error
           (format #f "libparted refused to create a GPT label on ~a"
                   device-path)))))
    (_
     (define disk (disk-new device))
     (unless (and disk (equal? "gpt" (disk-type-name (disk-disk-type disk))))
       (raise-exception
        (parted-error
         (format #f "~a holds no GPT to edit" device-path))))
     disk)))

;; Return #t when PATH is a block device, #f when it is anything else or
;; does not exist.
(define (block-device-path? path)
  (match (stat path #f)
    (#f #f)
    (status (eq? 'block-special (stat:type status)))))

(define (call-with-device-lock device-path thunk)
  (define port (open device-path O_WRONLY))
  (dynamic-wind
    (lambda () (flock port LOCK_EX))
    thunk
    (lambda () (close-port port))))

(define (commit-partition-table! device-path edits reread)
  "Apply EDITS, a list of table edits, to the partition table of
DEVICE-PATH and write them in one libparted commit, holding an exclusive
lock on the device; libparted flushes the device when the commit closes
it.  Then, for a block device, call REREAD with DEVICE-PATH so the kernel
sees the new table."
  (assert-device-readable device-path)
  (init-parted!)
  (define device (open-device device-path))
  (call-with-device-lock device-path
    (lambda ()
      (define disk (edited-disk device device-path edits))
      (for-each (lambda (edit)
                  (match edit
                    (('label) *unspecified*)
                    (_ (apply-table-edit! disk edit))))
                edits)
      ;; No device-sync after the commit: ped_disk_commit closes the
      ;; device, and ped_device_sync asserts that it is open, aborting the
      ;; process.  Closing already flushes: linux_close flushes the cache
      ;; of a dirty device and calls fsync before close, see
      ;; libparted/disk.c and libparted/arch/linux.c in GNU parted 3.7.
      (unless (disk-commit disk)
        (raise-exception
         (parted-error
          (format #f "libparted refused to commit the table of ~a"
                  device-path))))))
  (when (block-device-path? device-path)
    (reread device-path)))
