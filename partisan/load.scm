;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan load)
  #:use-module (partisan errors)
  #:use-module (partisan storage)
  #:use-module ((partisan topology) #:select (layout?))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 sandbox)
  #:use-module (srfi srfi-1)
  #:export (load-layout
            call-with-layout
            layout-sandbox-bindings

            error-message
            render-error

            &layout-evaluation-failed
            make-layout-evaluation-failed
            layout-evaluation-failed?
            layout-evaluation-failed-file

            &layout-module-form
            make-layout-module-form
            layout-module-form?
            layout-module-form-file
            layout-module-form-line

            &not-a-layout
            make-not-a-layout
            not-a-layout?
            not-a-layout-file
            not-a-layout-value))

(define-exception-type &module-sever-failure &partisan-error
  make-module-sever-failure module-sever-failure?
  (module module-sever-failure-module))

(define (module-sever-failure-error module)
  (make-exception
   (make-module-sever-failure module)
   (make-exception-with-message
    (format #f "can't sever module ~s from its parent"
            (module-name module)))
   (make-exception-with-origin 'partisan)))

(define-exception-type &layout-evaluation-failed &partisan-error
  make-layout-evaluation-failed layout-evaluation-failed?
  (file layout-evaluation-failed-file))

(define (exception-text exception)
  (string-trim-right
   (call-with-output-string
     (lambda (port)
       (print-exception port #f (exception-kind exception)
                        (exception-args exception))))))

(define (layout-evaluation-error file exception)
  (make-exception
   (make-layout-evaluation-failed file)
   (make-exception-with-message
    (format #f "~a: ~a" file (exception-text exception)))
   (make-exception-with-origin 'partisan)))

(define (truncated-object->string value)
  (define text (object->string value))
  (if (> (string-length text) 60)
      (string-append (string-take text 59) "…")
      text))

(define-exception-type &not-a-layout &partisan-error
  make-not-a-layout not-a-layout?
  (file not-a-layout-file)
  (value not-a-layout-value))

(define (not-a-layout-error file value)
  (make-exception
   (make-not-a-layout file value)
   (make-exception-with-message
    (format #f "~a: evaluates to ~a, not to a (layout …) form"
            file (truncated-object->string value)))
   (make-exception-with-origin 'partisan)))

(define-exception-type &layout-module-form &partisan-error
  make-layout-module-form layout-module-form?
  (file layout-module-form-file)
  (line layout-module-form-line))

(define (layout-module-form-error file line form)
  (make-exception
   (make-layout-module-form file line)
   (make-exception-with-message
    (format #f "~a:~a: remove this ~a form: layout files get the layout \
constructors without importing any module" file line form))
   (make-exception-with-origin 'partisan)))

(define %module-forms '(use-modules define-module))

(define (check-module-forms file forms)
  (for-each (lambda (form)
              (match form
                (((? (lambda (head) (memq head %module-forms)) head) . _)
                 (raise-exception
                  (layout-module-form-error
                   file
                   (match (assq-ref (source-properties form) 'line)
                     (#f "?")
                     (line (+ line 1)))
                   head)))
                (_ #t)))
            forms))

;;;
;;; Evaluate layout files in an '(ice-9 sandbox)' module that only exposes
;;; the DSL constructors and pure bindings, as Guix does for channels.scm
;;; (commit 36d431c).  The helpers below are adapted from (guix ui).
;;;

;; Adapted from 'read/safe' in Guix' (guix ui).  Unlike upstream, enable
;; 'positions so 'define-schema' sanitisers get source properties.
(define (read/safe port)
  (define (loop result)
    (match (read port)
      ((? eof-object?)
       (match result
         ((exp) exp)                          ;a single expression
         (_ `(begin ,@(reverse result)))))    ;multiple expressions
      (exp
       (loop (cons exp result)))))
  (read-enable 'positions)
  (with-fluids ((read-eval? #f))
    (parameterize ((read-hash-procedures '()))
      (loop '()))))

;; Copied from Guix' (guix ui), which copied it from (ice-9 sandbox),
;; which does not export it.
(define (sever-module! module)
  (define (sever-from-parent head tail)
    (define parent (resolve-module head #f))
    (unless (eq? module (module-ref-submodule parent tail))
      (raise-exception (module-sever-failure-error module)))
    (hashq-remove! (module-submodules parent) tail))
  (match (module-name module)
    ((head ... tail)
     (sever-from-parent head tail))))

;; Allocators excluded from 'all-pure-bindings': they ignore
;; 'call-with-allocation-limit' <https://codeberg.org/guile/guile/issues/181>.
;; List copied from Guix' 'pure-bindings-sans-allocators'.
(define %banned-allocators
  '(make-list make-array make-typed-array make-shared-array
    make-vector make-bitvector make-string
    make-f32vector make-f64vector make-s16vector make-s32vector
    make-s64vector make-s8vector make-u16vector make-u32vector
    make-u64vector make-u8vector))

(define (pure-bindings-sans-allocators)
  (map (match-lambda
         ((module . bindings)
          (cons module
                (remove (lambda (binding) (memq binding %banned-allocators))
                        bindings))))
       all-pure-bindings))

;; Return (MODULE-NAME CONSTRUCTOR ...) import specs, one per module, for
;; the constructor of every '<storage>' on '%partisan-storage-path'.
(define (layout-sandbox-bindings)
  "Return the bindings layout files can use: @code{layout} and the
constructor of each discovered @code{(partisan types …)} type."
  (cons (list '(partisan topology) 'layout)
        (storage-constructor-bindings)))

;; Adapted from 'load/isolated' in Guix' (guix ui).  The allocation limit
;; is raised from 1 MB to 10 MB: interpreting a whole layout tree
;; intermittently tripped 1 MB.
(define* (load/isolated file bindings
                        #:key (time-limit 30) (allocation-limit #e1e7))
  (define module (make-sandbox-module
                  (append bindings (pure-bindings-sans-allocators))))
  (dynamic-wind
    (const #t)
    (lambda ()
      (call-with-time-and-allocation-limits time-limit allocation-limit
        (lambda ()
          (call-with-input-file file
            (lambda (port)
              (set-port-filename! port file)
              (define expression (read/safe port))
              (check-module-forms
               file
               (match expression
                 (('begin forms ...) forms)
                 (form (list form))))
              (eval expression module))
            #:encoding "UTF-8"))))
    (lambda ()
      (sever-module! module))))

(define* (load-layout file #:key (bindings (layout-sandbox-bindings)))
  "Evaluate FILE in a sandbox providing BINDINGS and return the
@code{<layout>} it constructs.  Raise @code{&layout-evaluation-failed} when
evaluation fails other than with a partisan error, and
@code{&not-a-layout} when FILE evaluates to something else."
  (define value
    (with-exception-handler
        (lambda (exception)
          (raise-exception
           (if (partisan-error? exception)
               exception
               (layout-evaluation-error file exception))))
      (lambda () (load/isolated file bindings))
      #:unwind? #t))
  (unless (layout? value)
    (raise-exception (not-a-layout-error file value)))
  value)

;;;
;;; Error rendering.  The file:line:column diagnostic with source excerpt
;;; and caret is modelled on Blue's diagnostics, reimplemented to avoid the
;;; dependency.
;;;

(define (error-message exception)
  "Return the message of EXCEPTION with its irritants substituted, or
@code{#f} if it has none."
  (define carrier (find exception-with-message? (simple-exceptions exception)))
  (define (substitute-irritants message)
    (if (exception-with-irritants? exception)
        (apply format #f message (exception-irritants exception))
        message))
  (and carrier
       (substitute-irritants (exception-message carrier))))

;; Return the text of the LINE-th (0-based) line of FILENAME, or #f
;; when it cannot be read.
(define (read-source-line filename line)
  (define (line-at port index)
    (match (read-line port)
      ((? eof-object?) #f)
      (text (if (= index line)
                text
                (line-at port (+ index 1))))))
  (false-if-exception
   (call-with-input-file filename
     (lambda (port) (line-at port 0))
     #:encoding "UTF-8")))

(define (render-error exception port)
  "Print EXCEPTION to PORT, with the offending source line when it carries
a source location."
  (define message (error-message exception))
  (define field (and (exception-with-field-name? exception)
                     (exception-field-name exception)))
  (define source (and (exception-with-source? exception)
                      (exception-source exception)))
  (define filename (and (pair? source) (assq-ref source 'filename)))
  (define line (and (pair? source) (assq-ref source 'line)))
  (define column (and (pair? source) (assq-ref source 'column)))
  (define field-part
    (if field (format #f "field '~a': " field) ""))
  (define (render-excerpt text)
    (when text
      (format port "    ~a~%" text)
      (format port "    ~a^~%" (make-string column #\space))))
  (if (and filename line column)
      (begin
        (format port "~a:~a:~a: ~a~a~%"
                filename (+ line 1) column field-part (or message ""))
        (render-excerpt (read-source-line filename line)))
      (format port "parti: ~a~a~%"
              field-part (or message (object->string exception)))))

(define* (call-with-layout file thunk
                           #:key (handler render-error)
                                 (error-port (current-error-port)))
  "Load FILE, then return the result of calling THUNK.  On error, call
HANDLER with the exception and ERROR-PORT and return @code{#f}."
  (with-exception-handler
      (lambda (exn)
        (handler exn error-port)
        #f)
    (lambda ()
      (load-layout file)
      (thunk))
    #:unwind? #t))
