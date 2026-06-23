;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan schema)
  #:use-module (guix-lib guix records)
  #:export (schema
            schema?
            schema-record-type
            schema-fields
            schema-documentation))

;;; This code has been adapted from Guix' gnu/services/configuration.scm.
;;; Check out the original, it's remarkable.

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
                 (default ""))))
