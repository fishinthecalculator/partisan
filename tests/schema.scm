;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests schema)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (ice-9 exceptions)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

(test-begin "schema")

(define-schema <garden> garden make-garden garden? garden-schema
  (owner garden-garden-owner %symbol
        "Garden owner.")
  (size garden-size %integer
        "Size in acres."
        (default 0))
  (label garden-label %string
         "Human-readable label."
         (default "A Nice garden")
         (example "Hajar's beautiful garden with geese."))
  (steep? garden-steep? %boolean
             "Whether to set the boot flag."
             (default #f)))

(define-schema <orchard> plant-orchard make-orchard orchard? orchard-schema
  (owner orchard-owner %symbol
         "Orchard owner."))

;; The #:summary procedure is defined after the form that names it.
(define-schema <grove> grove make-grove grove? grove-schema
  #:summary grove-summary
  (owner grove-owner %symbol
         "Grove owner."))

(define (grove-summary self)
  (list (summary-text '(owner) (symbol->string (grove-owner self)))))

(test-group "record construction"
  (define instance
    (garden (owner 'hajar)
            (size 1073741824)
            (label "Hajar's beautiful garden with geese.")
            (steep? #t)))

  (test-assert "construction rejects a value that fails the sanitiser"
    (guard (exn ((field-type-violation? exn) #t))
      (garden (owner "not-a-symbol")
              (size 0)
              (label "A broken garden")
              (steep? #f))
      #f)))

(test-group "schema introspection"
  (define fields (schema-fields garden-schema))

  (test-equal "schema-fields lists every declared garden owner in order"
    '(owner size label steep?)
    (map schema-field-name fields))

  (test-equal "documentations round-trip into the schema"
    "Garden owner."
    (schema-field-documentation (first fields)))

  (test-equal "default is captured on the schema-field"
    0
    (schema-field-default (second fields)))

  (test-equal "example is captured on the schema-field"
    "Hajar's beautiful garden with geese."
    (schema-field-example (third fields)))

  (test-eq "fields without (example …) carry %unset on the example field"
    %unset
    (schema-field-example (first fields)))

  (test-eq "the selector is the constructor given to define-schema"
    'garden
    (schema-selector garden-schema))

  (test-eq "the selector ignores the record type name"
    'plant-orchard
    (schema-selector orchard-schema))

  (test-eq "a schema declared without #:summary has none"
    #f
    (schema-summary orchard-schema))

  (test-equal "#:summary names a procedure defined after define-schema"
    '("hajar")
    (map summary-cell-value
         ((schema-summary grove-schema) (grove (owner 'hajar)))))

  (test-equal "summary cells name the fields they stand for"
    '((owner))
    (map summary-cell-fields
         ((schema-summary grove-schema) (grove (owner 'hajar))))))

(test-group "schema-field sanitiser alias"
  (define fields (schema-fields garden-schema))
  (test-assert "schema-field-sanitiser equals (field-type-sanitiser type)"
    (eq? (schema-field-sanitiser (first fields))
         (field-type-sanitiser (schema-field-type (first fields))))))

(test-end "schema")
