;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (guix-lib guix records)
  #:use-module (srfi srfi-1)
  #:export (schema
            schema?
            schema-record-type
            schema-fields
            schema-documentation

            schema-field
            schema-field?
            schema-field-name
            schema-field-type
            schema-field-default
            schema-field-documentation
            schema-field-example

            schema-field-sanitiser

            define-schema))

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
                 (default "")))

(define-record-type* <schema-field> schema-field
  make-schema-field schema-field?

  ;; Name of the field as a symbol. Matches the literal identifier wrote
  ;; in the line of define-schema.
  (name schema-field-name)

  ;; The field-type record of this field.
  (type schema-field-type)

  ;; Default value, as written in a (default EXPR) clause of define-schema.
  ;; %unset when no default is specified.
  (default schema-field-default (default %unset))

  ;; A string documenting the field behavior.
  (documentation schema-field-documentation)

  ;; Example value, as written in an (example EXPR) clause of define-schema.
  ;; %unset when no example is specified.
  (example schema-field-example (default %unset)))

(define schema-field-sanitiser
  (compose field-type-sanitiser schema-field-type))

(define-syntax define-schema
  (lambda (stx)
    "The macro at the base of partisan DSL.

  (define-schema RECORD-TYPE-DESCRIPTOR CONSTRUCTOR MAKER PREDICATE
                 SCHEMA-NAME
    (FIELD-NAME ACCESSOR TYPE-EXPRESSION DOCUMENTATION CLAUSE ...) ...)

CLAUSE is one of:
  (default EXPR)   forwarded to the record and captured into the schema
  (thunked)        forwarded to the record (schema does not carry it)
  (example EXPR)   captured into the schema only

TYPE-EXPRESSION evaluates to a field-type record. A syntax error in
TYPE-EXPRESSION is an error at expansion pointing at the line of the file
where it's used."
    (define record-clause-keywords '(default thunked))

    (define (clauses->list clauses-syntax)
      ;; Convert a syntax object representing a list of clauses into
      ;; a Scheme list of per-clause syntax objects.
      (syntax-case clauses-syntax ()
        (() '())
        ((clause rest ...) (cons #'clause (clauses->list #'(rest ...))))))

    (define (clause-keyword? clause keywords)
      (syntax-case clause ()
        ((head . _) (memq (syntax->datum #'head) keywords))
        (_ #f)))

    (define (filter-record-clauses clauses)
      (filter (lambda (clause)
                (clause-keyword? clause record-clause-keywords))
              clauses))

    (define (lookup-clause keyword clauses)
      (let loop ((remaining clauses))
        (cond ((null? remaining) #f)
              ((clause-keyword? (car remaining) (list keyword))
               (car remaining))
              (else (loop (cdr remaining))))))

    (define (clause-arg keyword clauses)
      (let ((clause (lookup-clause keyword clauses)))
        (and clause (syntax-case clause ()
                      ((_ value) #'value)
                      (_ #f)))))

    (define (clause-present? keyword clauses)
      (and (lookup-clause keyword clauses) #t))

    (define (build-record-field-clause field-name accessor
                                       clauses sanitiser-name)
      ;; Hand (guix records) a macro sanitiser (SANITISER-NAME).
      (let ((record-clauses (filter-record-clauses clauses)))
        #`(#,field-name #,accessor
           #,@record-clauses
           (sanitize #,sanitiser-name))))

    (define (build-sanitiser-definition sanitiser-name field-name
                                        type-expression source-location)
      ;; Emit the macro (guix records) invokes as (SANITISER-NAME value)
      ;; at each constructor call site.  Being a macro, it reads the
      ;; syntax-source of VALUE.
      (let ((fallback (datum->syntax stx source-location)))
        #`(define-syntax #,sanitiser-name
            (lambda (call-stx)
              (syntax-case call-stx ()
                ((_ value-expression)
                 (with-syntax
                     ((call-source
                       (datum->syntax #'value-expression
                                      (or (syntax-source #'value-expression)
                                          '#,fallback))))
                   #'(sanitise-field '#,field-name
                                     #,type-expression
                                     value-expression
                                     'call-source))))))))

    (define (build-schema-field-form field-name type-expression documentation
                                     clauses)
      ;; Emit the schema-field constructor for one field, for runtime
      ;; introspection.
      (let ((default-form (or (clause-arg 'default clauses) #'%unset))
            (example-form (or (clause-arg 'example clauses) #'%unset)))
        #`(schema-field
           (name '#,field-name)
           (type #,type-expression)
           (documentation #,documentation)
           (default #,default-form)
           (example #,example-form))))

    (define (parse-field-spec field-spec)
      (syntax-case field-spec ()
        ((field-name accessor type-expression documentation clause ...)
         (values #'field-name
                 #'accessor
                 #'type-expression
                 #'documentation
                 (clauses->list #'(clause ...))
                 (syntax-source field-spec)))))

    (define (build-from-spec field-spec sanitiser-name)
      (call-with-values
          (lambda () (parse-field-spec field-spec))
        (lambda (field-name accessor type-expression documentation
                 clauses source-location)
          (values
           (build-record-field-clause field-name accessor
                                      clauses sanitiser-name)
           (build-schema-field-form field-name type-expression documentation
                                    clauses)
           (build-sanitiser-definition sanitiser-name field-name
                                       type-expression source-location)))))

    (syntax-case stx ()
      ((_ record-type-descriptor constructor maker predicate schema-name
          field-spec ...)
       (let* ((field-specs (clauses->list #'(field-spec ...)))
              (sanitiser-names (generate-temporaries field-specs))
              (built (map (lambda (field-spec sanitiser-name)
                            (call-with-values
                                (lambda ()
                                  (build-from-spec field-spec sanitiser-name))
                              list))
                          field-specs sanitiser-names))
              (record-clauses (map first  built))
              (schema-field-forms (map second built))
              (sanitiser-definitions (map third built)))
         (with-syntax (((record-clause ...) record-clauses)
                       ((schema-field-form ...) schema-field-forms)
                       ((sanitiser-definition ...) sanitiser-definitions))
           #'(begin
               sanitiser-definition ...
               (define-record-type* record-type-descriptor
                 constructor maker predicate
                 record-clause ...)
               (define schema-name
                 (schema (record-type record-type-descriptor)
                         (fields (list schema-field-form ...)))))))))))
