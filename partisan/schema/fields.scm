;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan schema fields)
  #:use-module (partisan errors)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:export (%unset
            unset?

            field-type
            field-type?
            field-type-name
            field-type-sanitiser
            field-type-example

            &field-type-violation
            make-field-type-violation
            field-type-violation?
            field-type-violation-value
            field-type-violation-field-type

            field-type-error

            %symbol
            %string
            %boolean
            %integer
            %size
            %absolute-file-name
            %layout

            enumeration
            maybe
            list-of

            sanitise-field
            apply-sanitiser))

;;; This code has been adapted from Guix' gnu/services/configuration.scm.
;;; Check out the original, it's remarkable.

(define %unset '%partisan-unset)
(define (unset? value) (eq? value %unset))

;;;
;;; Field type record type.
;;;

(define-record-type* <field-type> field-type
  make-field-type field-type?

  ;; Printable identifier as a symbol.
  (name field-type-name)

  ;; Procedure that both validates and normalises an input value.
  ;;   Signature: (value source) -> canonical-value
  ;;
  ;; SOURCE, when supplied, is the source-properties alist of the call
  ;; site that produced VALUE. Raises &field-type-violation when VALUE
  ;; is not acceptable. Otherwise, returns VALUE itself or its canonical form.
  (sanitiser field-type-sanitiser)

  ;; Example value.
  (example field-type-example (default %unset)))

;;;
;;; Errors
;;;

(define-exception-type &field-type-violation &partisan-error
  make-field-type-violation field-type-violation?
  (field-type field-type-violation-field-type)
  (value field-type-violation-value))

(define* (field-type-error field-type value source #:optional origin)
  (make-exception
   (make-field-type-violation field-type value)
   (make-exception-with-source source)
   (make-exception-with-message
    (format #f "field-type ~a rejected ~s"
            (field-type-name field-type) value))
   (make-exception-with-origin (or origin 'partisan))))

(define (sanitise-field field-name field-type value source)
  "Run FIELD-TYPE's sanitiser on VALUE, passing SOURCE (the call-site
source-properties, captured by @code{define-schema}) so a
failure points at the layout file.  On a @code{&field-type-violation}
attach FIELD-NAME. This is the sanitiser @code{define-schema}
wires into every field."
  (with-exception-handler
   (lambda (exception)
     (raise-exception
      (if (field-type-violation? exception)
          (make-exception exception
                          (make-exception-with-field-name field-name))
          exception)))
   (lambda ()
     ((field-type-sanitiser field-type) value source))
   #:unwind? #t))

;;;
;;; Base field types.
;;;

(define %symbol
  (field-type
   (name 'symbol)
   (sanitiser
    (lambda* (value source)
      (if (symbol? value)
          value
          (raise-exception (field-type-error %symbol value source)))))
   (example 'name)))

(define %string
  (field-type
   (name 'string)
   (sanitiser
    (lambda* (value source)
      (if (string? value)
          value
          (raise-exception (field-type-error %string value source)))))
   (example "value")))

(define %boolean
  (field-type
   (name 'boolean)
   (sanitiser
    (lambda* (value source)
      (if (boolean? value)
          value
          (raise-exception (field-type-error %boolean value source)))))))

(define %integer
  (field-type
   (name 'integer)
   (sanitiser
    (lambda* (value source)
      (if (exact-integer? value)
          value
          (raise-exception (field-type-error %integer value source)))))))

;;  Units spelled with an "i" (MiB) are binary (1024-based). The plain "B" forms
;; (MB) are decimal (1000-based).
(define %size-unit-multiplier
  `((B   . 1)
    (KB  . ,(expt 1000 1)) (KiB . ,(expt 1024 1))
    (MB  . ,(expt 1000 2)) (MiB . ,(expt 1024 2))
    (GB  . ,(expt 1000 3)) (GiB . ,(expt 1024 3))
    (TB  . ,(expt 1000 4)) (TiB . ,(expt 1024 4))
    (PB  . ,(expt 1000 5)) (PiB . ,(expt 1024 5))))

(define (size-pair->bytes value)
  "Return the byte count denoted by VALUE a @code{(NUMBER . UNIT)} size pair
such as @code{(512 . MiB)}, or @code{#f} otherwise."
  (and (pair? value)
       (exact-integer? (car value))
       (>= (car value) 0)
       (symbol? (cdr value))
       (let ((multiplier (assq-ref %size-unit-multiplier (cdr value))))
         (and multiplier (* (car value) multiplier)))))

;; The size field type accepts a byte count, a @code{(NUMBER . UNIT)}
;; pair normalised to bytes, or the symbol 'remaining.
(define %size
  (letrec ((self
            (field-type
             (name 'size)
             (sanitiser
              (lambda* (value source)
                (cond
                 ((eq? value 'remaining) value)
                 ((and (exact-integer? value) (>= value 0)) value)
                 ((size-pair->bytes value) => (lambda (bytes) bytes))
                 (else
                  (raise-exception (field-type-error self value source))))))
             (example '(512 . MiB)))))
    self))

(define %absolute-file-name
  ;; A string that begins with a forward slash.
  (letrec ((self
            (field-type
             (name 'absolute-file-name)
             (sanitiser
              (lambda* (value source)
                (if (and (string? value)
                         (not (string-null? value))
                         (eqv? (string-ref value 0) #\/))
                    value
                    (raise-exception
                     (field-type-error self value source))))))))
    self))

(define %layout
  ;; A field type accepting any struct value.
  (letrec ((self
            (field-type
             (name 'layout-node)
             (sanitiser
              (lambda* (value source)
                (if (struct? value)
                    value
                    (raise-exception
                     (field-type-error self value source))))))))
    self))

;;;
;;; Combinators.
;;;

(define-syntax-rule (enumeration value ...)
  "Return a field type accepting any of the literal symbols in VALUE.
Quotes its arguments at expansion, so the call site reads:

@lisp
(enumeration raid0 raid1 mirror)
@end lisp

rather than

@lisp
(enumeration 'raid0 'raid1 'mirror)
@end lisp"
  (let ((allowed '(value ...)))
    (letrec ((self
              (field-type
               (name (cons 'enumeration allowed))
               (sanitiser
                (lambda* (input source)
                  (if (and (symbol? input)
                           (memq input allowed))
                      input
                      (raise-exception
                       (field-type-error self input source))))))))
      self)))

(define (maybe inner-field-type)
  "Return a field type accepting either @code{%unset} or any value the
INNER-FIELD-TYPE field type accepts.  When @code{%unset} is rejected by
the outer call, the source is propagated to the inner sanitiser."
  (field-type
   (name (list 'maybe (field-type-name inner-field-type)))
   (sanitiser
    (lambda* (value source)
      (if (unset? value)
          value
          ((field-type-sanitiser inner-field-type) value source))))))

(define (list-of inner-field-type)
  "Return a field type accepting a list whose elements all pass
INNER-FIELD-TYPE's sanitiser.  The same source is forwarded
to each element's sanitiser."
  (letrec ((self
            (field-type
             (name (list 'list-of (field-type-name inner-field-type)))
             (sanitiser
              (lambda* (value source)
                (if (list? value)
                    (map (lambda (element)
                           ((field-type-sanitiser inner-field-type)
                            element source))
                         value)
                    (raise-exception
                     (field-type-error self value source))))))))
    self))

(define-syntax apply-sanitiser
  (lambda (stx)
    "Captures syntax-source at expansion time and calls the sanitiser of
FIELD-TYPE on VALUE and the captured source.  The optional SOURCE expression
defaults to @code{#f}, is evaluated at runtime and overrides the captured
value when set."
    (syntax-case stx ()
      ((_ field-type value)
       #'(apply-sanitiser field-type value #f))
      ((_ field-type value source)
       (let ((src (or (syntax-source #'value)
                      (syntax-source stx))))
         (with-syntax ((source-properties
                        (datum->syntax stx src)))
           #'((field-type-sanitiser field-type)
              value
              (or source 'source-properties))))))))
