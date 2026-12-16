;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan cli explain)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan topology)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (explain-layout))

;;;
;;; Pretty-printer for 'partisan explain'.
;;;

(define (collapse-whitespace string)
  (string-join
   (filter (negate string-null?)
           (string-split string char-whitespace?))
   " "))

(define (find-schema-field fields name)
  (find (lambda (field) (eq? (schema-field-name field) name)) fields))

(define (schema-field-accessor node field)
  (record-accessor (record-type-descriptor node)
                   (schema-field-name field)))

(define (node-name-value node fields)
  (define name-field (find-schema-field fields 'name))
  (and name-field ((schema-field-accessor node name-field) node)))

(define (list-of-structs? value)
  (and (list? value) (pair? value) (every struct? value)))

(define (explain-node port node indent bullet? show-unset?)
  (define fields (schema-fields (node-schema node)))
  (define selector (node-selector node))
  (define name (node-name-value node fields))
  (define heading-column (+ indent (if bullet? 2 0)))
  (define field-indent (+ heading-column 2))

  (format port "~a~a~a~@[ ~s~]~%"
          (make-string indent #\space)
          (if bullet? "- " "")
          selector
          name)

  (for-each (lambda (field)
              (explain-field port node field field-indent show-unset?))
            fields))

(define (explain-field port node field field-indent show-unset?)
  (define field-name (schema-field-name field))
  (define value ((schema-field-accessor node field) node))
  (define docstring (collapse-whitespace
                     (schema-field-documentation field)))

  (unless (or (eq? field-name 'name)
              (and (unset? value) (not show-unset?)))
    (match value
      ((? struct?)
       (format port "~a~a:~%"
               (make-string field-indent #\space) field-name)
       (explain-node port value (+ field-indent 2) #f show-unset?))

      ((? list-of-structs?)
       (format port "~a~a:~%"
               (make-string field-indent #\space) field-name)
       (for-each (lambda (child)
                   (explain-node port child (+ field-indent 2) #t
                                 show-unset?))
                 value))

      (_
       (format port "~a~a: ~s~a~%"
               (make-string field-indent #\space)
               field-name
               value
               (if (string=? docstring "")
                   ""
                   (string-append "   ; " docstring)))))))

(define* (explain-layout layout
                         #:optional (port (current-output-port))
                         #:key show-unset?)
  "Print LAYOUT to PORT: one heading per node, one line per field with its
value and documentation.  Omit unset fields unless SHOW-UNSET?."
  (explain-node port layout 0 #f show-unset?))
