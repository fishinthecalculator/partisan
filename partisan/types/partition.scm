;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types partition)
  #:use-module (partisan parted)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:use-module (ice-9 match)
  #:export (partition
            partition?
            partition-schema
            partition-name
            partition-number
            partition-start-sector
            partition-end-sector
            partition-size
            partition-filesystem-type-name
            partition-flags
            partition-content

            partition-storage))

;;;
;;; User-facing partition record, as opposed to the low-level
;;; '<partition-spec>' of (partisan parted).  It has no side effects.
;;;

(define-schema <partition> partition make-partition partition? partition-schema
  #:summary partition-summary
  (name partition-name %gpt-partition-name
        "Name of the partition, it is also used as the PARTLABEL value.
At most 35 characters, none outside the Unicode Basic Multilingual
Plane, the GPT partition entry stores it as UCS-2.")
  (number partition-number %integer
          "1 index based GPT slot this partition occupies.")
  (start-sector partition-start-sector (maybe %integer)
                "First sector belonging to this partition.  It is mutually
exclusive with the @code{size} field."
                (default %unset))
  (end-sector partition-end-sector (maybe %integer)
              "Last sector belonging to this partition (inclusive).
It is mutually exclusive with the @code{size} field."
              (default %unset))
  (size partition-size (maybe %size)
        "Partition size as a @code{(NUMBER . UNIT)} pair, for example
@code{'(512 . MiB)} or @code{'(50 . GiB)}, or the symbol @code{'remaining}
to fill the medium.  Mutually exclusive with
@code{start-sector} and @code{end-sector}.  When set, the partition table
lays the partition out sequentially with 1 MiB alignment."
        (default %unset))
  (filesystem-type-name partition-filesystem-type-name %string
                        "Filesystem type string forwarded to
libparted, for example @code{\"fat32\"}, @code{\"ext4\"} or
@code{\"linux-swap(v1)\"}.")
  (flags partition-flags (list-of %partition-flag-name)
         "GPT partition flags applied to the partition."
         (default '()))
  (content partition-content (maybe %layout)
           "Child node, typically a @code{<filesystem>} or
@code{<swap>}."
           (default %unset)))

;; Return the cell standing for SELF's geometry: its sector range or
;; its size.
(define (partition-size-cell self)
  (define start (partition-start-sector self))
  (define end (partition-end-sector self))
  (define fields '(start-sector end-sector size))
  (match (partition-size self)
    ('remaining (summary-text fields "remaining"))
    ((? exact-integer? size) (summary-bytes fields size))
    (_ (if (or (unset? start) (unset? end))
           (summary-text fields "")
           (summary-sectors fields (+ (- end start) 1))))))

(define (flags-text flags)
  (match flags
    (() "")
    (_ (string-append "flags: "
                      (string-join (map symbol->string flags) ", ")))))

;; Return the cells 'parti explain' prints on SELF's heading line.
(define (partition-summary self)
  (list (summary-text '(number) (number->string (partition-number self)))
        (partition-size-cell self)
        (summary-text '(filesystem-type-name)
                      (partition-filesystem-type-name self))
        (summary-text '(flags) (flags-text (partition-flags self)))))

;;;
;;; Actions
;;;

(define (partition-noop self runtime)
  *unspecified*)

(define partition-storage
  (storage
   (schema partition-schema)
   (actions (list (storage-action 'create partition-noop)
                  (storage-action 'mount partition-noop)
                  (storage-action 'unmount partition-noop)))))
