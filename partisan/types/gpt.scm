;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types gpt)
  #:use-module (partisan errors)
  #:use-module (partisan log)
  #:use-module (partisan parted)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:use-module (partisan types gpt errors)
  #:use-module (partisan types partition)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:export (gpt
            gpt?
            gpt-schema
            gpt-name
            gpt-device
            gpt-pmbr-boot?
            gpt-partitions
            gpt-size
            gpt-sector-size
            gpt-partition-specs

            gpt-storage))

;;;
;;; Wrapper translating a list of high level partition records into
;;; <partition-spec> values that libparted understands.
;;;

;; The logical sector sizes a GPT may be written for, in bytes.
(define %gpt-sector-size
  (field-type
   (name '(enumeration 512 4096))
   (sanitiser
    (lambda* (value source)
      (match value
        ((or 512 4096) value)
        (_ (raise-exception
            (field-type-error %gpt-sector-size value source))))))))

(define-schema <gpt> gpt
  make-gpt gpt?

  gpt-schema
  #:summary gpt-summary
  (name gpt-name %string
        "Name of the record.")
  (device gpt-device %absolute-file-name
          "Absolute file name of the block device the table will be \
written to.")
  (pmbr-boot? gpt-pmbr-boot? %boolean
              "Whether to set the protective MBR boot flag.  Needed by \
BIOS firmware that boots via the protective MBR."
              (default #f))
  (partitions gpt-partitions (list-of %layout)
              "List of @code{partition} records describing the GPT slots."
              (default '()))
  (size gpt-size (maybe %size)
        "Size of the medium, such as @code{(1 . TB)}.  Required when a \
partition has a @code{size}."
        (default %unset))
  (sector-size gpt-sector-size (maybe %gpt-sector-size)
               "Logical sector size of the medium in bytes, 512 or 4096.  \
When unset, plans use the sector size of the device, and disk images are \
built with 512-byte sectors.  When set, planning refuses a device whose \
sector size differs.  Partition geometry is always given in 512-byte \
sectors; with 4096-byte sectors, partitions must start and end on \
4096-byte boundaries."
               (default %unset)))

;; Return the cells 'parti explain' prints on SELF's heading line.
(define (gpt-summary self)
  (define size (gpt-size self))
  (list (summary-text '(device) (gpt-device self))
        (if (unset? size)
            (summary-text '(size) "")
            (summary-bytes '(size) size))))

(define (gpt-non-partition-child-error value)
  (make-exception
   (make-gpt-non-partition-child value)
   (make-exception-with-message
    (format #f "gpt partitions slot contains a non-<partition> value: ~s"
            value))
   (make-exception-with-origin 'partisan)))

(define (partition-geometry-conflict-error partition)
  (make-exception
   (make-partition-geometry-conflict partition)
   (make-exception-with-message
    (format #f "partition ~s declares both size and explicit sectors"
            (partition-name partition)))
   (make-exception-with-origin 'partisan)))

(define (partition-geometry-unspecified-error partition)
  (make-exception
   (make-partition-geometry-unspecified partition)
   (make-exception-with-message
    (format #f "partition ~s declares neither size nor explicit sectors"
            (partition-name partition)))
   (make-exception-with-origin 'partisan)))

(define (medium-size-required-error partition)
  (make-exception
   (make-medium-size-required partition)
   (make-exception-with-message
    (format #f "partition ~s uses size-based geometry but its gpt \
declares no size"
            (partition-name partition)))
   (make-exception-with-origin 'partisan)))

(define (partition-empty-error partition start-sector end-sector)
  (make-exception
   (make-partition-empty partition start-sector end-sector)
   (make-exception-with-message
    (format #f "partition ~s has no room: it would start at sector ~a and \
end at sector ~a" (partition-name partition) start-sector end-sector))
   (make-exception-with-origin 'partisan)))

(define (layout-exceeds-medium-error partition end-sector last-usable)
  (make-exception
   (make-layout-exceeds-medium partition end-sector last-usable)
   (make-exception-with-message
    (format #f "partition ~s ends at sector ~a, past the medium's last \
usable sector ~a"
            (partition-name partition) end-sector last-usable))
   (make-exception-with-origin 'partisan)))

(define (sector-size-mismatch-error device declared observed)
  (make-exception
   (make-sector-size-mismatch device declared observed)
   (make-exception-with-message
    (format #f "~a has ~a-byte sectors, the layout declares ~a-byte sectors"
            device observed declared))
   (make-exception-with-origin 'partisan)))

(define (partition-sector-misaligned-error partition sector-size)
  (make-exception
   (make-partition-sector-misaligned partition sector-size)
   (make-exception-with-message
    (format #f "partition ~s must start and end on ~a-byte sector \
boundaries"
            (partition-spec-name partition) sector-size))
   (make-exception-with-origin 'partisan)))

;;;
;;; Size-based geometry.
;;;

;; Partition-start alignment in sectors: 2048 * 512 B = 1 MiB, the modern
;; default parted, sgdisk and util-linux align partitions to.
(define %alignment-sectors 2048)
;; Bytes of the partition entry array: 128 entries of 128 bytes, the
;; GPT_DEFAULT_PARTITION_ENTRY_ARRAY_SIZE of libparted/labels/gpt.c:290 in
;; parted 3.7, also the minimum the UEFI specification requires.  The
;; backup GPT is this array followed by a one-sector header, at the end
;; of the medium.
(define %gpt-entry-array-bytes 16384)
;; First LBA a partition may start at: the 1-MiB (2048 sector) alignment
;; boundary, clear of the protective MBR and primary GPT at LBA 0–33.
(define %first-usable-sector %alignment-sectors)

;; Return the number of whole sectors BYTES occupies, rounding up.
(define (bytes->sectors bytes)
  (quotient (+ bytes (- %sector-size 1)) %sector-size))

;; Round SECTOR up to the next @code{%alignment-sectors} boundary.
(define (align-up sector)
  (* %alignment-sectors
     (quotient (+ sector (- %alignment-sectors 1)) %alignment-sectors)))

;; Return the last usable LBA (Logical Block Address) of the disk SELF
;; describes.  PARTITION is the size-based partition that needed it,
;; reported if SELF has no size.
(define (medium-last-usable-sector self partition sector-size)
  ;; In logical sectors of SECTOR-SIZE bytes, the last usable LBA is the
  ;; last one minus the backup header and entry array, as libparted and
  ;; libfdisk compute it.  It is returned in 512-byte sectors.
  (define size (gpt-size self))
  (when (unset? size)
    (raise-exception (medium-size-required-error partition)))
  (define last-usable-lba
    (- (quotient size sector-size)
       2
       (quotient %gpt-entry-array-bytes sector-size)))
  (- (* (+ last-usable-lba 1) (quotient sector-size %sector-size)) 1))

(define (remaining-end-sector last-usable)
  (- (* %alignment-sectors
        (quotient (+ last-usable 1) %alignment-sectors))
     1))

;;;
;;; Partitions declaring a 'size' are laid out sequentially, in declaration
;;; order, each aligned to '%alignment-sectors'.
;;;

;; Return the inclusive (START . END) LBAs of PARTITION, where CURSOR is
;; the first free sector after the previous partition.
(define (resolve-partition-geometry self partition cursor sector-size)
  (define size (partition-size partition))
  (define start (partition-start-sector partition))
  (define end (partition-end-sector partition))
  (define (size-based-geometry)
    (define last-usable
      (medium-last-usable-sector self partition sector-size))
    (define placed-start (align-up cursor))
    (define placed-end (if (eq? size 'remaining)
                           (remaining-end-sector last-usable)
                           (+ placed-start (bytes->sectors size) -1)))
    (when (> placed-end last-usable)
      (raise-exception
       (layout-exceeds-medium-error partition placed-end last-usable)))
    (cons placed-start placed-end))
  ;; A 'remaining partition after the medium is full, a size of zero or
  ;; an end before the start would give libparted an empty or inverted
  ;; range.
  (define (non-empty geometry)
    (match geometry
      ((first . last)
       (when (< last first)
         (raise-exception (partition-empty-error partition first last)))
       geometry)))
  (non-empty
   (match (map unset? (list size start end))
     ((#f #t #t)
      (size-based-geometry))
     ((#f _ _)
      (raise-exception (partition-geometry-conflict-error partition)))
     ((#t #f #f)
      (cons start end))
     (_
      (raise-exception (partition-geometry-unspecified-error partition))))))

;; Return the @code{partition-spec} record that mirrors PARTITION at the
;; resolved START-SECTOR and END-SECTOR.
(define (partition->partition-spec partition start-sector end-sector)
  (partition-spec
   (number (partition-number partition))
   (name (partition-name partition))
   (start-sector start-sector)
   (end-sector end-sector)
   (filesystem-type-name
    (partition-filesystem-type-name partition))
   (flags (partition-flags partition))))

;; Raise unless SPEC starts and ends on a logical sector of SECTOR-SIZE
;; bytes.
(define (assert-sector-aligned! spec sector-size)
  (define factor (quotient sector-size %sector-size))
  (unless (and (zero? (modulo (partition-spec-start-sector spec) factor))
               (zero? (modulo (+ 1 (partition-spec-end-sector spec))
                              factor)))
    (raise-exception (partition-sector-misaligned-error spec sector-size))))

;; Return the sector size SELF declares, or 512 bytes when it declares
;; none.
(define (declared-sector-size self)
  (match (gpt-sector-size self)
    ((? unset?) %sector-size)
    (sector-size sector-size)))

;; Return the 'partition-spec' records for SELF's partitions, in order,
;; resolved to concrete sectors on a medium with SECTOR-SIZE-byte logical
;; sectors.
(define (place-partitions self sector-size)
  (define (place partitions cursor specs)
    (match partitions
      (() (reverse specs))
      ((child . rest)
       (unless (partition? child)
         (raise-exception (gpt-non-partition-child-error child)))
       (match (resolve-partition-geometry self child cursor sector-size)
         ((start . end)
          (place rest (+ end 1)
                 (cons (aligned-spec child start end) specs)))))))
  (define (aligned-spec child start end)
    (define spec (partition->partition-spec child start end))
    (assert-sector-aligned! spec sector-size)
    spec)
  (place (gpt-partitions self) %first-usable-sector '()))

(define* (gpt-partition-specs self
                              #:optional
                              (sector-size (declared-sector-size self)))
  "Return the @code{partition-spec} records of the partitions of SELF, a
@code{gpt}, in declaration order, with partitions declared by size placed
at concrete sectors of a medium with SECTOR-SIZE-byte logical sectors, by
default the one SELF declares or 512.  Raise
@code{&partition-sector-misaligned} when a partition does not start and
end on those sectors."
  (place-partitions self sector-size))

;; Return the @code{gpt-table} record (from @code{(partisan parted)})
;; corresponding to SELF, a @code{gpt} record.
(define (gpt->gpt-table self)
  (gpt-table
   (device (gpt-device self))
   (pmbr-boot? (gpt-pmbr-boot? self))
   (partitions (place-partitions self (declared-sector-size self)))))

;;;
;;; Planning.
;;;

(define (partition-slot-error number free-slot)
  (make-exception
   (make-partition-slot-unreachable number free-slot)
   (make-exception-with-message
    (format #f "can't add partition ~a while slot ~a is free: libparted \
numbers a new partition with the lowest free slot"
            number free-slot))
   (make-exception-with-origin 'partisan)))

;; Return the device of the content of PARTITION, or #f when it has no
;; content or its content names no device.
(define (partition-content-device partition)
  (define content (partition-content partition))
  (define (device-of content)
    (define fields
      (schema-fields (storage-schema (find-storage-for-record content))))
    (and (find (lambda (field) (eq? 'device (schema-field-name field)))
               fields)
         ((record-accessor (record-type-descriptor content) 'device)
          content)))
  (and (not (unset? content))
       (device-of content)))

(define (assert-reachable-slots! added occupied)
  (define (lowest-free taken)
    (find (lambda (slot) (not (memv slot taken)))
          (iota (+ 1 (length taken)) 1)))
  (fold (lambda (number taken)
          (define free (lowest-free taken))
          (unless (= number free)
            (raise-exception (partition-slot-error number free)))
          (cons number taken))
        occupied
        (sort added <))
  #t)

;; Return CONTEXT knowing the partitions of SELF, the ones in FRESH, a list
;; of numbers, made from scratch and renamed last.
(define (gpt-context self context fresh)
  (define device (gpt-device self))
  (fold (lambda (partition context)
          (define number (partition-number partition))
          (define name (partition-name partition))
          (define content-device (partition-content-device partition))
          (define known
            (if content-device
                (context-add-partition context content-device
                                       device number name)
                context))
          (cond ((not (memv number fresh)) known)
                (content-device
                 (context-defer-rename
                  (context-mark-fresh known content-device)
                  device number name))
                (else (context-defer-rename known device number name))))
        context
        (gpt-partitions self)))

;; The severity of a table edit's kind: a step is as severe as its most
;; severe edit.
(define (kind-rank kind)
  (match kind ('update 0) ('create 1) ('destroy 2)))

;; Return the step committing KINDS-AND-EDITS, a list of (KIND . EDIT), to
;; the table of SELF, or no step when there are none.
(define (table-steps self runtime kinds-and-edits)
  (define device (gpt-device self))
  (define edits (map cdr kinds-and-edits))
  (define kind
    (fold (lambda (kind most)
            (if (> (kind-rank kind) (kind-rank most)) kind most))
          'update
          (map car kinds-and-edits)))
  (define structural?
    (any (match-lambda (((or 'label 'delete 'add) . _) #t) (_ #f))
         edits))
  (when (and structural? (device-in-use? runtime device))
    (raise-exception
     (device-in-use-error device "add or remove partitions")))
  (match edits
    (() '())
    (_ (list (step (kind kind)
                   (device device)
                   (summary (format #f "~a the partition table of ~a: ~a"
                                    (if (eq? kind 'update) "update" "write")
                                    device
                                    (string-join
                                     (map table-edit->string edits) "; ")))
                   (run (lambda (runtime)
                          ((runtime-commit-partition-table runtime)
                           device edits))))))))

;; Return the steps writing a new GPT on SELF's disk, as KIND, and the
;; context after them.
(define (new-table-plan self declared context runtime kind)
  (define numbers (map partition-spec-number declared))
  (assert-reachable-slots! numbers '())
  (values (table-steps self runtime
                       (append
                        `((,kind label))
                        (map (lambda (spec) `(,kind add ,spec))
                             (sort declared
                                   (lambda (left right)
                                     (< (partition-spec-number left)
                                        (partition-spec-number right)))))
                        (if (gpt-pmbr-boot? self)
                            `((update set-pmbr-boot #t))
                            '())))
          (gpt-context self context numbers)))

(define (same-geometry? spec observed)
  (and (= (partition-spec-start-sector spec)
          (observed-partition-start-sector observed))
       (= (partition-spec-end-sector spec)
          (observed-partition-end-sector observed))))

(define (edit-table-plan self declared observed context runtime)
  (define partitions (table-observation-partitions observed))
  (define (observed-numbered number)
    (find (lambda (partition)
            (= number (observed-partition-number partition)))
          partitions))
  (define declared-numbers (map partition-spec-number declared))
  (define undeclared
    (remove (lambda (partition)
              (memv (observed-partition-number partition) declared-numbers))
            partitions))
  (define (status spec)
    (match (observed-numbered (partition-spec-number spec))
      (#f 'new)
      ((? (lambda (partition) (same-geometry? spec partition))) 'kept)
      (_ 'moved)))
  (define (with-status wanted)
    (filter (lambda (spec) (eq? wanted (status spec))) declared))
  (define kept (with-status 'kept))
  (define moved (with-status 'moved))
  (define new (with-status 'new))
  (define (pending? spec)
    (pending-partition-name?
     (observed-partition-name
      (observed-numbered (partition-spec-number spec)))))
  (define (kept-edits spec)
    (define number (partition-spec-number spec))
    (define partition (observed-numbered number))
    (append
     (if (or (pending? spec)
             (string=? (partition-spec-name spec)
                       (observed-partition-name partition)))
         '()
         `((update set-name ,number ,(partition-spec-name spec))))
     (map (lambda (flag) `(update set-flag ,number ,flag))
          (lset-difference eq? (partition-spec-flags spec)
                           (observed-partition-flags partition)))))
  (define deleted
    (append (map observed-partition-number undeclared)
            (map partition-spec-number moved)))
  (define added
    (sort (append new moved)
          (lambda (left right)
            (< (partition-spec-number left) (partition-spec-number right)))))
  (assert-reachable-slots!
   (map partition-spec-number added)
   (lset-difference = (map observed-partition-number partitions) deleted))
  (values
   (table-steps
    self runtime
    (append
     (map (lambda (number) `(destroy delete ,number)) (sort deleted <))
     (map (lambda (spec)
            `(,(if (memq spec moved) 'destroy 'create) add ,spec))
          added)
     (append-map kept-edits kept)
     (if (eq? (gpt-pmbr-boot? self) (table-observation-pmbr-boot? observed))
         '()
         `((update set-pmbr-boot ,(gpt-pmbr-boot? self))))))
   (gpt-context self context
                (map partition-spec-number
                     (append added (filter pending? kept))))))

(define (plan-sector-size self observed)
  (define medium (table-observation-sector-size observed))
  (match (gpt-sector-size self)
    ((? unset?) medium)
    ((? (lambda (declared) (= declared medium))) medium)
    (declared
     (raise-exception
      (sector-size-mismatch-error (gpt-device self) declared medium)))))

(define (gpt-plan self context runtime)
  (define device (gpt-device self))
  (define observed ((runtime-read-partition-table runtime) device))
  (define declared (place-partitions self (plan-sector-size self observed)))
  (match (table-observation-label observed)
    ("gpt" (edit-table-plan self declared observed context runtime))
    (#f (new-table-plan self declared context runtime
                        (if (blank-device? runtime device) 'create 'destroy)))
    (_ (new-table-plan self declared context runtime 'destroy))))

(define (gpt-noop self runtime)
  *unspecified*)

(define gpt-storage
  (storage
   (schema gpt-schema)
   (actions (list (storage-action 'mount gpt-noop)
                  (storage-action 'unmount gpt-noop)))
   (specs (list (storage-spec 'plan gpt-plan)))
   ;; Plans read the table with libparted and probe the disk with blkid,
   ;; cmp and lsblk.  Committing to a block device asks the kernel to
   ;; reread it with blockdev, and the final renames sync first.
   (tools '((apply . ("blkid" "cmp" "lsblk" "blockdev" "sync"))))))
