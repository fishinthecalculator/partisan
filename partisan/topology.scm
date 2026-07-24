;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan topology)
  #:use-module (partisan discovery)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan topology errors)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 vlist)
  #:use-module (srfi srfi-1)
  #:export (layout
            layout?
            layout-schema
            layout-version
            layout-disks
            layout-source-location

            record-selector
            fold-layout
            collect-nodes
            topo-sort
            walk

            invariant
            invariant?
            invariant-name
            invariant-procedure

            define-invariant

            fold-invariants

            validate-layout))

(define %layout-node
  ;; A field type accepting any struct value.
  (letrec ((self
            (field-type
             (name 'layout-node)
             (sanitiser
              (lambda* (value source)
                (if (struct? value)
                    value
                    (raise-field-type-violation
                     self value source)))))))
    self))

(define (record-selector record)
  (define descriptor (record-type-descriptor record))
  (define name (symbol->string (record-type-name descriptor)))
  (define length (string-length name))
  (cond
   ;; <record> to record
   ((and (> length 2)
         (eqv? (string-ref name 0) #\<)
         (eqv? (string-ref name (- length 1)) #\>))
    (string->symbol (substring name 1 (- length 1))))
   (else
    (string->symbol name))))

(define-schema <layout> layout
  make-layout layout?
  layout-schema

  (version layout-version %integer
           "DSL version this layout was written against."
           (default 0))
  (disks layout-disks (list-of %layout-node)
         "List of disk-selector records (one per physical or virtual disk in
the layout)."
         (default '())))

;;;
;;; Layout traversal.
;;;

(define (try-find-storages-by-name name)
  (with-exception-handler
      (lambda (exn) #f)
    (lambda () (find-storages-by-name name))
    #:unwind? #t))

(define (storage-selected? value)
  (and (struct? value)
       (and (try-find-storages-by-name (record-selector value)) #t)))

(define (node-children node)
  (cond
   ((layout? node)
    (layout-disks node))
   (else
    (let ((strategy (try-find-storages-by-name (record-selector node))))
      (if (not strategy)
          '()
          (let ((fields (schema-fields (storage-schema strategy))))
            (append-map
             (lambda (field)
               (let* ((accessor
                       (record-accessor (record-type-descriptor node)
                                        (schema-field-name field)))
                      (value (accessor node)))
                 (cond
                  ((storage-selected? value)
                   (list value))
                  ((list? value)
                   (filter storage-selected? value))
                  (else '()))))
             fields)))))))

(define (fold-layout procedure init layout)
  "Apply @code{(PROCEDURE node accumulator)} to every node of LAYOUT
in depth-first pre-order, starting from INIT."
  (let visit ((node layout)
              (accumulator (procedure layout init)))
    (fold (lambda (child acc)
            (visit child (procedure child acc)))
          accumulator
          (node-children node))))

(define (collect-nodes layout)
  "Return every node of LAYOUT in depth-first pre-order, including the
toplevel @code{<layout>}."
  (reverse
   (fold-layout
    (lambda (node accumulator)
      ;; Skip the toplevel.
      (if (layout? node)
          accumulator
          (cons node accumulator)))
    '()
    layout)))

;;;
;;; Topological sort.
;;;

(define node-selector record-selector)

(define (node-name node)
  (let ((strategy (try-find-storages-by-name (node-selector node))))
    (and strategy
         (let ((descriptor (record-type-descriptor node))
               (fields (schema-fields (storage-schema strategy))))
           (and (find (lambda (f) (eq? (schema-field-name f) 'name))
                      fields)
                ((record-accessor descriptor 'name) node))))))

(define (node-key node)
  (cons (node-selector node) (node-name node)))

(define (topo-sort nodes)
  "Return NODES in dependency order.  Raise @code{&topology-cycle} on the first
cycle."
  (define index
    (fold (lambda (node table)
            (vhash-cons (node-key node) node table))
          vlist-null
          nodes))

  (define (resolve-edges node)
    ;; Return the subset of NODE's declared dependency edges that
    ;; resolve to nodes actually present in the input.  Other edges
    ;; are dropped.
    (let ((strategy (try-find-storages-by-name (node-selector node))))
      (if (not strategy)
          '()
          (filter-map (lambda (edge)
                        (and=> (vhash-assoc edge index) cdr))
                      ((storage-deps strategy) node)))))

  (define (visit node accumulator)
    (match accumulator
      ((state . order)
       (match (or (and=> (vhash-assq node state) cdr) 'white)
         ('black accumulator)
         ('grey
          (raise-exception
           (make-exception
            (make-topology-cycle (list node))
            (make-exception-with-message
             (format #f "topology cycle reached through ~s"
                     (node-key node)))
            (make-exception-with-origin 'partisan))))
         ('white
          (let* ((state (vhash-consq node 'grey state))
                 (edges (resolve-edges node)))
            (match (fold visit (cons state order) edges)
              ((state . order)
               (cons (vhash-consq node 'black state)
                     (cons node order))))))))))

  (match (fold visit (cons vlist-null '()) nodes)
    ((_state . order) (reverse order))))

;;;
;;; The walker.
;;;

(define (mode->action mode)
  (match mode
    ((or 'create 'mount 'unmount)
     (lambda (strategy)
       (storage-actions-ref strategy mode (const *unspecified*))))
    (_
     (raise-exception
      (make-exception
       (make-unknown-walk-mode mode)
       (make-exception-with-message
        (format #f "mode ~s is not one of 'create, 'mount, 'unmount"
                mode))
       (make-exception-with-origin 'partisan))))))

(define (walk layout runtime mode)
  "Execute LAYOUT's side effects through RUNTIME.  MODE is one
of @code{'create}, @code{'mount}, @code{'unmount}.  Nodes are visited in
dependency order (reversed when MODE is @code{'unmount}).

Returns the value of the last node action call."
  (let* ((action (mode->action mode))
         (nodes (topo-sort (collect-nodes layout)))
         (ordered (if (eq? mode 'unmount) (reverse nodes) nodes)))
    (let loop ((remaining ordered) (last #t))
      (match remaining
        (() last)
        ((node . rest)
         (let* ((strategy  (find-storages-by-name (node-selector node)))
                (procedure (action strategy)))
           (loop rest (procedure node runtime))))))))

;;;
;;; Cross-tree invariants.
;;;

(define-record-type* <invariant> invariant
  make-invariant invariant?
  (name      invariant-name)
  (procedure invariant-procedure))

(define-syntax define-invariant
  (lambda (stx)
    "Syntax sugar to define @code{<invariant>} records.  Bind VARIABLE to an
invariant record named @code{'VARIABLE}, whose procedure field is bound to
BODY."
    (syntax-case stx ()
      ((_ variable body)
       #'(define variable
           (invariant
            (name 'variable)
            (procedure body)))))))

(define (storage-type-modules)
  (all-modules
   (map (lambda (root) (cons root %partisan-storage-path-pattern))
        (%partisan-storage-path))
   #:warn
   (lambda (file exception)
     (format (current-error-port)
             "partisan: failed to load ~a: ~s~%"
             file exception))))

(define (fold-invariants procedure init)
  "Apply @code{(PROCEDURE invariant RESULT)} for every
@code{<invariant>} value exported by any module reachable
through @code{%partisan-storage-path}, starting from INIT."
  (fold-module-public-variables
   (lambda (value result)
     (if (invariant? value)
         (procedure value result)
         result))
   init
   (storage-type-modules)))

;;;
;;; Layout validation.
;;;

(define (collect-per-node-errors layout)
  (fold (lambda (node accumulator)
          (let ((strategy (try-find-storages-by-name (node-selector node))))
            (cond
             ((not strategy)
              ;; A node whose selector does not resolve is itself
              ;; a validation failure.
              (cons
               (make-exception
                (make-unknown-storage-type (node-selector node))
                (make-exception-with-message
                 (format #f "no <storage> strategy registered for ~s"
                         (node-selector node)))
                (make-exception-with-origin 'partisan))
               accumulator))
             (else
              (guard (exception ((partisan-error? exception)
                                 (cons exception accumulator)))
                ((storage-validate strategy) node)
                accumulator)))))
        '()
        (collect-nodes layout)))

(define (collect-invariant-errors layout)
  (fold-invariants
   (lambda (invariant accumulator)
     (guard (exception ((partisan-error? exception)
                        (cons exception accumulator)))
       ((invariant-procedure invariant) layout)
       accumulator))
   '()))

(define (validate-layout layout)
  "Validate LAYOUT by walking its childrens and running their
@code{storage-validate} and every discovered @code{<invariant>}.  Raise
@code{&topology-validation-failed} upon error.  Return @code{#t} upon success."
  (let* ((per-node (collect-per-node-errors layout))
         (cross-tree (collect-invariant-errors layout))
         (errors (append (reverse per-node) (reverse cross-tree))))
    (cond
     ((null? errors) #t)
     (else
      (raise-exception
       (make-exception
        (make-topology-validation-failed errors)
        (make-exception-with-message
         (format #f "~a layout validation error~:p"
                 (length errors)))
        (make-exception-with-origin 'partisan)))))))
