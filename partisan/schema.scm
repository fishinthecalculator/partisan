;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan schema)
  #:use-module (guix-lib guix records)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:export (schema
            schema?
            schema-record-type
            schema-fields
            schema-source
            schema-documentation))

;;;
;;; Record types.
;;;

(define-record-type* <schema> schema
  make-schema schema?

  ;; The record-type descriptor of this schema, as produced by
  ;; define-record-type*.
  (record-type schema-record-type)

  ;; List of <schema-field> records, in declaration order.
  (fields schema-fields)

  ;; Description of the schema.
  (documentation schema-documentation
                 (default "")))

  ;; Source properties (an alist of 'filename, 'line, 'column) of the
  ;; schema at its define-schema form, captured at expansion through
  ;; SYNTAX-SOURCE.
  (source      schema-source (default #f)))
