;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types gpt)
  #:use-module (partisan errors)
  #:use-module (partisan log)
  #:use-module (partisan parted)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:use-module (partisan types gpt errors)
  #:use-module (partisan types partition)
  #:use-module (partisan tools util-linux)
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

            gpt-storage))

;;;
;;; Wrapper translating a list of high level partition records into
;;; <partition-spec> values that libparted understands.
;;;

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

(define (layout-exceeds-medium-error partition end-sector last-usable)
  (make-exception
   (make-layout-exceeds-medium partition end-sector last-usable)
   (make-exception-with-message
    (format #f "partition ~s ends at sector ~a, past the medium's last \
usable sector ~a"
            (partition-name partition) end-sector last-usable))
   (make-exception-with-origin 'partisan)))

;;;
;;; Size-based geometry.
;;;

;; Partition-start alignment in sectors: 2048 * 512 B = 1 MiB, the modern
;; default parted, sgdisk and util-linux align partitions to.
(define %alignment-sectors 2048)
;; Sectors the backup GPT reserves at the disk's end: a 1-sector header
;; plus 32 entry sectors (128 entries * 128 B ÷ 512 B), offset by one so
;; a total sector count maps to the last usable LBA (33 + 1 = 34).
(define %gpt-backup-sectors 34)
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
(define (medium-last-usable-sector self partition)
  (define size (gpt-size self))
  (when (unset? size)
    (raise-exception (medium-size-required-error partition)))
  (- (quotient size %sector-size) %gpt-backup-sectors))

;;;
;;; Partitions declaring a 'size' are laid out sequentially, in declaration
;;; order, each aligned to '%alignment-sectors'.
;;;

;; Return the inclusive (START . END) LBAs of PARTITION, where CURSOR is
;; the first free sector after the previous partition.
(define (resolve-partition-geometry self partition cursor)
  (define size (partition-size partition))
  (define start (partition-start-sector partition))
  (define end (partition-end-sector partition))
  (define (size-based-geometry)
    (define last-usable (medium-last-usable-sector self partition))
    (define placed-start (align-up cursor))
    (define placed-end (if (eq? size 'remaining)
                           last-usable
                           (+ placed-start (bytes->sectors size) -1)))
    (when (> placed-end last-usable)
      (raise-exception
       (layout-exceeds-medium-error partition placed-end last-usable)))
    (cons placed-start placed-end))
  (match (map unset? (list size start end))
    ((#f #t #t)
     (size-based-geometry))
    ((#f _ _)
     (raise-exception (partition-geometry-conflict-error partition)))
    ((#t #f #f)
     (cons start end))
    (_
     (raise-exception (partition-geometry-unspecified-error partition)))))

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

;; Return the 'partition-spec' records for SELF's partitions, in order,
;; resolved to concrete sectors.
(define (place-partitions self)
  (define (place partitions cursor specs)
    (match partitions
      (() (reverse specs))
      ((child . rest)
       (unless (partition? child)
         (raise-exception (gpt-non-partition-child-error child)))
       (match (resolve-partition-geometry self child cursor)
         ((start . end)
          (place rest (+ end 1)
                 (cons (partition->partition-spec child start end)
                       specs)))))))
  (place (gpt-partitions self) %first-usable-sector '()))

;; Return the @code{gpt-table} record (from @code{(partisan parted)})
;; corresponding to SELF, a @code{gpt} record.
(define (gpt->gpt-table self)
  (gpt-table
   (device (gpt-device self))
   (pmbr-boot? (gpt-pmbr-boot? self))
   (partitions (place-partitions self))))

;;;
;;; Actions.
;;;

(define %gpt-probe-columns
  "PATH,TYPE,PTTYPE,PARTLABEL,PARTN,START,SIZE,LOG-SEC")

;; Return the @code{block-device} lsblk reports for DEVICE, or
;; @code{#f} when the probe fails or reports nothing.
(define (probe-block-device runtime device)
  (receive (exit stderr devices)
      (lsblk-devices runtime %gpt-probe-columns (list device))
    (and (eqv? exit 0)
         (match devices
           ((first . _) first)
           (_ #f)))))

(define (spec->tuple spec)
  (list (partition-spec-number spec)
        (partition-spec-name spec)
        (partition-spec-start-sector spec)
        (partition-spec-end-sector spec)))

(define (block-device-partition-tuple device)
  (and (equal? (block-device-type device) "part")
       (match (block-device-sectors device)
         ((start . end)
          (define number (as-integer (block-device-partn device)))
          (and number start end
               (list number (as-string (block-device-partlabel device))
                     start end))))))

;; Order two partition tuples by their partition number.
(define (tuple<? left right)
  (< (car left) (car right)))

;; Return #t when TABLE's disk already carries a GPT whose partitions
;; match TABLE's in number, PARTLABEL and sector range.
(define (gpt-table-matches? table runtime)
  (define device (probe-block-device runtime (gpt-table-device table)))
  (define (same-partitions? declared probed)
    (and (= (length declared) (length probed))
         (equal? (sort declared tuple<?)
                 (sort probed tuple<?))))
  (and device
       (equal? (block-device-pttype device) "gpt")
       (same-partitions? (map spec->tuple (gpt-table-partitions table))
                         (filter-map block-device-partition-tuple
                                     (block-device-child-list device)))))

;; Translate SELF into a @code{gpt-table} record and commit it to the device
;; through RUNTIME.
(define (gpt-create self runtime)
  (define table (gpt->gpt-table self))
  (if (and (runtime-destroy? runtime)
           (not (runtime-dry-run? runtime))
           (not (runtime-force? runtime))
           (gpt-table-matches? table runtime))
      (warn "skipping partitioning of ~a: GPT table already matches the layout"
            (gpt-device self))
      (commit-partitions! table runtime)))

(define (gpt-noop self runtime)
  *unspecified*)

(define gpt-storage
  (storage
   (schema gpt-schema)
   (actions (list (storage-action 'create gpt-create)
                  (storage-action 'mount gpt-noop)
                  (storage-action 'unmount gpt-noop)))
   (tools '((create . ("parted" "lsblk" "blockdev"))))))
