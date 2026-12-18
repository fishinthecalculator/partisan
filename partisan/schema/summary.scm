;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan schema summary)
  #:use-module (guix-lib guix records)
  #:export (summary-cell
            summary-cell?
            summary-cell-fields
            summary-cell-kind
            summary-cell-value

            summary-text
            summary-bytes
            summary-sectors))

(define-record-type* <summary-cell> summary-cell
  make-summary-cell summary-cell?

  ;; Symbols naming the schema fields this cell stands for.
  (fields summary-cell-fields)

  ;; One of 'text, 'bytes or 'sectors.
  (kind summary-cell-kind)

  ;; A string for 'text, an exact non-negative integer otherwise.
  (value summary-cell-value))

(define (summary-text fields text)
  "Return a cell printing the string TEXT verbatim and standing for FIELDS, a
list of field-name symbols."
  (summary-cell (fields fields) (kind 'text) (value text)))

(define (summary-bytes fields count)
  "Return a cell printing the size COUNT, in bytes, in the unit style
selected by the reader, and standing for FIELDS."
  (summary-cell (fields fields) (kind 'bytes) (value count)))

(define (summary-sectors fields count)
  "Return a cell printing the size COUNT, in 512-byte logical sectors, in the
unit style selected by the reader, and standing for FIELDS."
  (summary-cell (fields fields) (kind 'sectors) (value count)))
