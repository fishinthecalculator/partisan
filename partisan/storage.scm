;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan storage)
  #:use-module (partisan discovery)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 vlist)
  #:use-module (srfi srfi-1)
  #:export (storage
            storage?
            storage-name
            storage-schema
            storage-actions
            storage-specs
            storage-actions-ref
            storage-specs-ref
            storage-action
            storage-spec
            storage-tools
            storage-tools-ref
            storage-deps
            storage-mount-path
            storage-validate

            %partisan-storage-path-pattern
            %partisan-storage-path
            fold-storages
            find-storage-for-record
            storage-defining-module

            &unknown-storage-type
            make-unknown-storage-type
            unknown-storage-type?
            unknown-storage-type-name
            unknown-storage-type-error

            &duplicate-storage-type
            make-duplicate-storage-type
            duplicate-storage-type?
            duplicate-storage-type-name
            duplicate-storage-type-files))

;;; This code has been adapted from Guix' guix/packages.scm.
;;; Check out the original, it's remarkable.

;;;
;;; Record types.
;;;

;;; Each partisan storage type module exports a schema record and a storage
;;; record.
;;; The schema holds data and metadata about the type, the storage codifies the
;;; strategy (or the operations if you will) partisan will use to operate with
;;; instance.
(define-record-type* <storage> storage
  make-storage storage?

  ;; A symbol. The name of the schema record.
  (name storage-name)

  ;; <schema> value.
  (schema storage-schema)

  ;; Alist of side effected procedure keyed by symbol.
  ;; Each entry is a @code{(KEY . PROCEDURE)} pair,
  ;; PROCEDURE has signature: @code{(self runtime) -> void}.
  (actions storage-actions
           (default '()))

  ;; Alist of emitters procedures keyed by symbol.
  ;; Each entry is a @code{(KEY . PROCEDURE)} pair,
  ;; PROCEDURE has signature @code{(self ctx) -> spec-or-#f}
  (specs storage-specs
         (default '()))

  ;; External commands this content type expects on $PATH, declared per
  ;; action.  An alist keyed by action symbol, each value is a list of
  ;; command strings.
  (tools storage-tools
         (default '()))

  ;; Procedure yielding the edges this instance contributes to the
  ;; topology layer's topo-sort.
  ;;   Signature: (self) -> ((kind . name) ...)
  ;;
  ;; Each pair names a node this instance depends on, the walker
  ;; orders dependencies before dependents.
  (deps storage-deps
        (default (const '())))

  ;; Procedure yielding the absolute path this instance's mount action
  ;; attaches at (the declared mountpoint of a filesystem, the
  ;; directory holding a swapfile) or #f when the instance attaches at
  ;; no path (whole disks, partition tables, swap partitions).
  ;;   Signature: (self) -> string-or-#f
  (mount-path storage-mount-path
              (default (const #f)))

  ;; A predicate that returns #t when SELF is well-formed, raises
  ;; otherwise.
  (validate storage-validate
            (default (const #t))))

;;;
;;; Helpers.
;;;

(define (storage-action key procedure)
  "Build an entry for the @code{actions} field of @code{<storage>}.
KEY is a symbol. PROCEDURE has signature @code{(self runtime) -> void}."
  (cons key procedure))

(define (storage-spec key procedure)
  "Build an entry for the @code{specs} field of @code{<storage>}."
  (cons key procedure))

(define* (storage-actions-ref storage key #:optional default)
  "Return the procedure registered under KEY in STORAGE's
@code{actions} alist, or DEFAULT (@code{#f}) when no entry
matches.  KEY is compared with @code{eq?}."
  (cond ((assq key (storage-actions storage)) => cdr)
        (else default)))

(define* (storage-specs-ref storage key #:optional default)
  "Return the procedure registered under KEY in STORAGE's
@code{specs} alist, or DEFAULT (@code{#f}) when no entry
matches.  KEY is compared with @code{eq?}."
  (cond ((assq key (storage-specs storage)) => cdr)
        (else default)))

(define* (storage-tools-ref storage key #:optional (default '()))
  "Return the list of command strings registered under KEY in STORAGE's
@code{tools} alist, or DEFAULT (the empty list) when no entry matches."
  (cond ((assq key (storage-tools storage)) => cdr)
        (else default)))

;;;
;;; Errors
;;;

(define-exception-type &unknown-storage-type &partisan-error
  make-unknown-storage-type unknown-storage-type?
  (name unknown-storage-type-name))

(define-exception-type &duplicate-storage-type &partisan-error
  make-duplicate-storage-type duplicate-storage-type?
  (name  duplicate-storage-type-name)
  (files duplicate-storage-type-files))

(define (unknown-storage-type-error name)
  (make-exception
   (make-unknown-storage-type name)
   (make-exception-with-message
    (format #f "no <storage> strategy registered for ~s" name))
   (make-exception-with-origin 'partisan)))

(define (duplicate-storage-type-error name files)
  (make-exception
   (make-duplicate-storage-type name files)
   (make-exception-with-message
    (format #f "two storage records registered for ~s:~%  ~a~%  ~a"
            name (car files) (cadr files)))
   (make-exception-with-origin 'partisan)))

;;;
;;; Discovery and caching.
;;;

(define %partisan-storage-path-pattern "partisan/types")

(define %partisan-storage-path
  (make-parameter
   (filter
    (lambda (directory)
      (file-exists?
       (string-append directory "/" %partisan-storage-path-pattern)))
    %load-path)))

(define (storage-module-entries)
  (map (lambda (root)
         (cons root %partisan-storage-path-pattern))
       (%partisan-storage-path)))

(define (all-storage-modules)
  (all-modules (storage-module-entries)
               #:warn
               (lambda (file exception)
                 (format (current-error-port)
                         "(partisan storage) failed to load ~a: ~s~%"
                         file exception))))

(define (module-source-file module)
  (module-filename (resolve-module (module-name module))))

(define (fold-storages procedure seed)
  "Call (PROC STORAGE RESULT) for each available storage defined, using SEED as
the initial value of RESULT.  It is guaranteed to never traverse the same
storage twice."
  (fold-module-public-variables
   (lambda (value result)
     (if (storage? value)
         (procedure value result)
         result))
   seed
   (all-storage-modules)))

(define (module-exports-value? module value)
  (define found #f)
  (module-map (lambda (symbol variable)
                (when (and (variable-bound? variable)
                           (eq? (variable-ref variable) value))
                  (set! found #t)))
              module)
  found)

(define (storage-defining-module strategy)
  "Return the name of the module reachable through
@code{%partisan-storage-path} whose public interface exports STRATEGY,
or @code{#f} when no reachable module does."
  (and=> (find (lambda (module)
                 (module-exports-value? module strategy))
               (all-storage-modules))
         module-name))

(define (build-record-type-dispatch-table)
  (fold-storages
   (lambda (entry table)
     (vhash-consq (schema-record-type (storage-schema entry))
                  entry table))
   vlist-null))

(define (find-storage-for-record record)
  "Return the @code{storage} record strategy whose schema was defined
for RECORD's record type.  Raise @code{&unknown-storage-type} when
RECORD's record type has no registered storage."
  (define descriptor (record-type-descriptor record))
  (cond ((vhash-assq descriptor (build-record-type-dispatch-table))
         => cdr)
        (else
         (raise-exception
          (unknown-storage-type-error (record-type-name descriptor))))))
