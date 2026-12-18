;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan storage)
  #:use-module (partisan discovery)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 vlist)
  #:use-module (srfi srfi-1)
  #:export (storage
            storage?
            storage-selector
            storage-schema
            storage-actions
            storage-specs
            storage-actions-ref
            storage-specs-ref
            storage-action
            storage-spec
            storage-tools
            storage-record-tools
            storage-deps
            storage-mount-path
            storage-validate

            %partisan-storage-path-pattern
            %partisan-storage-path
            fold-storages
            find-storage-for-record

            invariant
            invariant?
            invariant-name
            invariant-procedure
            define-invariant
            fold-invariants

            storage-registry?
            storage-registry-path
            discover-storages
            %storage-registry
            current-storage-registry
            storage-constructor-bindings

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
  ;; command strings, or a procedure taking the record and returning one,
  ;; for commands that depend on what the record declares.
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

(define (storage-selector storage)
  "Return the symbol layout files use to build an instance of STORAGE: the
selector of its schema."
  (schema-selector (storage-schema storage)))

(define (storage-action key procedure)
  "Build an entry for the @code{actions} field of @code{<storage>}.
KEY is a symbol. PROCEDURE has signature @code{(self runtime) -> void}."
  (cons key procedure))

(define (storage-spec key procedure)
  "Build an entry for the @code{specs} field of @code{<storage>}."
  (cons key procedure))

(define* (storage-actions-ref storage key #:optional default)
  "Return the action registered under KEY in STORAGE, or DEFAULT."
  (match (assq key (storage-actions storage))
    ((_ . value) value)
    (#f default)))

(define* (storage-specs-ref storage key #:optional default)
  "Return the procedure registered under KEY in STORAGE's
@code{specs} alist, or DEFAULT (@code{#f}) when no entry
matches.  KEY is compared with @code{eq?}."
  (match (assq key (storage-specs storage))
    ((_ . value) value)
    (#f default)))

(define (storage-record-tools storage record key)
  "Return the command strings RECORD, of type STORAGE, needs for the action
KEY: the list registered under KEY in STORAGE's @code{tools} alist, or the
list the procedure registered there returns for RECORD.  Return the empty
list when no entry matches."
  (match (assq key (storage-tools storage))
    ((_ . (? procedure? tools)) (tools record))
    ((_ . tools) tools)
    (#f '())))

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

;; A directory may appear twice on '%load-path', for example when
;; pre-inst-env adds a build directory that is also the source directory.
(define %partisan-storage-path
  (make-parameter
   (delete-duplicates
    (filter
     (lambda (directory)
       (file-exists?
        (string-append directory "/" %partisan-storage-path-pattern)))
     %load-path))))

(define (module-source-file module)
  (module-filename (resolve-module (module-name module))))

;;;
;;; Invariants.
;;;

(define-record-type* <invariant> invariant
  make-invariant invariant?
  (name      invariant-name)
  (procedure invariant-procedure))

(define-syntax define-invariant
  (lambda (stx)
    "Bind VARIABLE to an @code{<invariant>} named after it, with BODY as its
procedure."
    (syntax-case stx ()
      ((_ variable body)
       #'(define variable
           (invariant
            (name 'variable)
            (procedure body)))))))

;;;
;;; Registry.
;;;

(define-record-type* <storage-registry> storage-registry
  make-storage-registry storage-registry?
  (path                 storage-registry-path)
  (storages             storage-registry-storages)
  ;; vhash from record type descriptor to storage.
  (table                storage-registry-table)
  (invariants           storage-registry-invariants)
  ;; ((MODULE-NAME SELECTOR ...) ...), see 'layout-sandbox-bindings'.
  (constructor-bindings storage-registry-constructor-bindings))

(define (storage-modules path)
  (all-modules (map (lambda (root)
                      (cons root %partisan-storage-path-pattern))
                    (delete-duplicates path))
               #:warn
               (lambda (file exception)
                 (format (current-error-port)
                         "(partisan storage) failed to load ~a: ~s~%"
                         file exception))))

(define (exported-values predicate modules)
  (reverse
   (fold-module-public-variables
    (lambda (value result)
      (if (predicate value)
          (cons value result)
          result))
    '()
    modules)))

(define (dispatch-table storages)
  (fold (lambda (entry table)
          (vhash-consq (schema-record-type (storage-schema entry))
                       entry table))
        vlist-null
        storages))

(define (constructor-bindings modules)
  (define (claim module rest bindings seen)
    (define storages
      (remove (lambda (entry) (vhash-assq entry seen))
              (exported-values storage? (list module))))
    (loop rest
          (match storages
            (() bindings)
            (_ (cons (cons (module-name module)
                           (map storage-selector storages))
                     bindings)))
          (fold (lambda (entry seen) (vhash-consq entry #t seen))
                seen
                storages)))
  (define (loop modules bindings seen)
    (match modules
      (() (reverse bindings))
      ((module . rest) (claim module rest bindings seen))))
  (loop modules '() vlist-null))

(define (discover-storages path)
  "Return a registry of the storages, invariants and constructors exported
by the modules under PATH, a list of directories each holding a
@code{partisan/types} tree.  Directories listed twice are walked once."
  (define modules (storage-modules path))
  (define storages (exported-values storage? modules))
  (storage-registry
   (path path)
   (storages storages)
   (table (dispatch-table storages))
   (invariants (exported-values invariant? modules))
   (constructor-bindings (constructor-bindings modules))))

(define %storage-registry
  (make-parameter #f))

(define (current-storage-registry)
  "Return the registry bound to @code{%storage-registry} when it was built
from the current @code{%partisan-storage-path}, otherwise a new registry
discovered from that path."
  (define path (%partisan-storage-path))
  (match (%storage-registry)
    ((? (lambda (registry)
          (and (storage-registry? registry)
               (equal? (storage-registry-path registry) path)))
        registry)
     registry)
    (_ (discover-storages path))))

(define (fold-storages procedure seed)
  "Call (PROCEDURE STORAGE RESULT) for each available storage, using SEED as
the initial value of RESULT."
  (fold procedure seed
        (storage-registry-storages (current-storage-registry))))

(define (fold-invariants procedure init)
  "Call (PROCEDURE INVARIANT RESULT) for each @code{<invariant>} exported by
the modules in @code{%partisan-storage-path}, starting from INIT."
  (fold procedure init
        (storage-registry-invariants (current-storage-registry))))

(define (storage-constructor-bindings)
  "Return one @code{(MODULE-NAME SELECTOR ...)} import spec per module in
@code{%partisan-storage-path} that exports a storage, listing the selector
of each storage it exports."
  (storage-registry-constructor-bindings (current-storage-registry)))

(define (find-storage-for-record record)
  "Return the storage for RECORD's type, or raise
@code{&unknown-storage-type}."
  (define descriptor (record-type-descriptor record))
  (match (vhash-assq descriptor
                     (storage-registry-table (current-storage-registry)))
    ((_ . strategy) strategy)
    (#f
     (raise-exception
      (unknown-storage-type-error (record-type-name descriptor))))))
