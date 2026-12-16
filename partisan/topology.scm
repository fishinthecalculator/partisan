;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan topology)
  #:use-module (partisan discovery)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan runtime)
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

(define-schema <layout> layout
  make-layout layout?
  layout-schema

  (version layout-version %integer
           "DSL version this layout was written against."
           (default 0))
  (disks layout-disks (list-of %layout)
         "List of disk-selector records (one per physical or virtual disk in
the layout)."
         (default '())))

;;;
;;; Layout traversal.
;;;

(define (try-find-storage-for-record record)
  (with-exception-handler
      (lambda (exn) #f)
    (lambda () (find-storage-for-record record))
    #:unwind? #t))

(define (storage-selected? value)
  (and (struct? value)
       (and (try-find-storage-for-record value) #t)))

(define (node-children node)
  (cond
   ((layout? node)
    (layout-disks node))
   (else
    (let ((strategy (try-find-storage-for-record node)))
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

(define (node-name node)
  (define strategy (try-find-storage-for-record node))
  (and strategy
       (let ((descriptor (record-type-descriptor node))
             (fields (schema-fields (storage-schema strategy))))
         (and (find (lambda (f) (eq? (schema-field-name f) 'name))
                    fields)
              ((record-accessor descriptor 'name) node)))))

(define (node-key node)
  (define strategy (try-find-storage-for-record node))
  (cons (and strategy (storage-name strategy))
        (node-name node)))

(define (topology-cycle-error node)
  (make-exception
   (make-topology-cycle (list node))
   (make-exception-with-message
    (format #f "topology cycle reached through ~s" (node-key node)))
   (make-exception-with-origin 'partisan)))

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
    (define strategy (try-find-storage-for-record node))
    (if (not strategy)
        '()
        (filter-map (lambda (edge)
                      (and=> (vhash-assoc edge index) cdr))
                    ((storage-deps strategy) node))))

  (define (visit node accumulator)
    (match accumulator
      ((state . order)
       (match (or (and=> (vhash-assq node state) cdr) 'white)
         ('black accumulator)
         ('grey
          (raise-exception (topology-cycle-error node)))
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

(define (unknown-walk-mode-error mode)
  (make-exception
   (make-unknown-walk-mode mode)
   (make-exception-with-message
    (format #f "mode ~s is not one of 'create, 'mount, 'unmount" mode))
   (make-exception-with-origin 'partisan)))

(define (mode->action mode)
  (match mode
    ((or 'create 'mount 'unmount)
     (lambda (strategy)
       (storage-actions-ref strategy mode (const *unspecified*))))
    (_
     (raise-exception (unknown-walk-mode-error mode)))))

;; The sorting requirement is the one Guix' installer meets with
;; sort-partitions (gnu/installer/parted.scm): partitions are
;; mounted "so that the more nested mount-point comes last", and
;; unmounted in the reverse order.  Here the key is the component count
;; of the path each node's <storage> declares through mount-path, and
;; the sort is stable, so nodes attaching at no path and nodes with
;; equally deep targets keep their dependency order.
(define (mount-path-depth node)
  "Return the nesting depth of the path NODE's mount action attaches
at: 0 when it attaches at no path, 1 for @code{\"/\"}, one more for
each further path component."
  (define strategy (try-find-storage-for-record node))
  (define path (and strategy ((storage-mount-path strategy) node)))
  (if (string? path)
      (+ 1 (length (remove string-null? (string-split path #\/))))
      0))

(define (sort-nodes-for-mount nodes)
  "Return NODES stable-sorted so shallower mount targets come first."
  (stable-sort nodes
               (lambda (left right)
                 (< (mount-path-depth left) (mount-path-depth right)))))

(define (walk layout runtime mode)
  "Execute LAYOUT's side effects through RUNTIME.  MODE is one
of @code{'create}, @code{'mount}, @code{'unmount}.  Nodes are visited in
dependency order; for @code{'mount} they are additionally stable-sorted
so shallower mount targets attach first, and @code{'unmount} runs the
same order reversed.

Returns the value of the last node action call."
  (let* ((action (mode->action mode))
         (nodes (topo-sort (collect-nodes layout)))
         (attach-ordered (if (memq mode '(mount unmount))
                             (sort-nodes-for-mount nodes)
                             nodes))
         (ordered (if (eq? mode 'unmount)
                      (reverse attach-ordered)
                      attach-ordered)))
    (let loop ((remaining ordered) (last #t))
      (match remaining
        (() last)
        ((node . rest)
         (let* ((strategy  (find-storage-for-record node))
                (procedure (action strategy))
                (rt (if (runtime-dry-run? runtime)
                        runtime
                        (tool-checking-runtime-wrapper
                         runtime (storage-tools-ref strategy mode)))))
           (loop rest (procedure node rt))))))))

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
          (define strategy (try-find-storage-for-record node))
          (cond
           ((not strategy)
            ;; A node whose record type has no registered strategy
            ;; is itself a validation failure.
            (cons
             (unknown-storage-type-error
              (record-type-name (record-type-descriptor node)))
             accumulator))
           (else
            (guard (exception ((partisan-error? exception)
                               (cons exception accumulator)))
              ((storage-validate strategy) node)
              accumulator))))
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

(define (topology-validation-error errors)
  (make-exception
   (make-topology-validation-failed errors)
   (make-exception-with-message
    (format #f "~a layout validation error~:p" (length errors)))
   (make-exception-with-origin 'partisan)))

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
      (raise-exception (topology-validation-error errors))))))
