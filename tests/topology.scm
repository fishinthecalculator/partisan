;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests topology)
  #:use-module (partisan errors)
  #:use-module (partisan runtime)
  #:use-module (partisan storage)
  #:use-module (partisan topology)
  #:use-module (partisan topology errors)
  #:use-module (partisan types test-disk)
  #:use-module (partisan types test-partition)
  #:use-module (ice-9 exceptions)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))


(%partisan-storage-path
 (list (string-append (or (getenv "abs_top_srcdir") ".") "/tests/fixtures")))

(define (chain-of names)
  (let loop ((remaining names) (prior #f) (acc '()))
    (if (null? remaining)
        (reverse acc)
        (let* ((current (car remaining))
               (record (test-partition
                        (name current)
                        (requirement (if prior (list prior) '())))))
          (loop (cdr remaining) current (cons record acc))))))

(test-begin "topology")

(test-group "fold-layout"
  (test-equal "visits the toplevel <layout> exactly once"
    1
    (let ((layout (layout)))
      (fold-layout (lambda (node acc)
                     (if (layout? node) (+ acc 1) acc))
                   0
                   layout)))

  (test-equal "visits every disk in document order"
    '("first" "second" "third")
    (let ((layout (layout
                   (disks (list (test-disk (name "first"))
                                (test-disk (name "second"))
                                (test-disk (name "third")))))))
      (reverse
       (fold-layout (lambda (node acc)
                      (if (test-disk? node)
                          (cons (test-disk-name node) acc)
                          acc))
                    '()
                    layout))))

  (test-equal "enters recursively child fields with lists"
    '("partizione1" "partizione2")
    (let ((layout (layout
                   (disks (list (test-disk
                                 (name "discouno")
                                 (partitions
                                  (list (test-partition (name "partizione1"))
                                        (test-partition (name "partizione2"))))))))))
      (reverse
       (fold-layout (lambda (node acc)
                      (if (test-partition? node)
                          (cons (test-partition-name node) acc)
                          acc))
                    '()
                    layout)))))

(test-group "topo-sort"
  (test-equal "returns the empty list for the empty input"
    '()
    (topo-sort '()))

  (test-equal "orders a linear dependency chain so dependencies come first"
    '("a" "b" "c")
    (let* ((chain (chain-of '("a" "b" "c")))
           (layout (layout
                    (disks (list (test-disk (name "d")
                                            (partitions chain)))))))
      (filter-map (lambda (node)
                    (and (test-partition? node) (test-partition-name node)))
                  (topo-sort (collect-nodes layout)))))

  (test-assert "orders a shared dependency so it precedes both children"
    (let* ((base (test-partition (name "base")))
           (left (test-partition (name "left")  (requirement '("base"))))
           (right (test-partition (name "right") (requirement '("base"))))
           (top (test-partition (name "top")
                                (requirement '("left" "right"))))
           (layout (layout
                    (disks (list (test-disk
                                  (name "il_disco")
                                  (partitions
                                   (list top left base right))))))))
      (let ((order (filter-map (lambda (node)
                                 (and (test-partition? node)
                                      (test-partition-name node)))
                               (topo-sort (collect-nodes layout)))))
        (define (position name)
          (list-index (lambda (n) (string=? n name)) order))
        (and (= (position "base") 0)
             (= (position "top") 3)
             (< (position "left") (position "top"))
             (< (position "right") (position "top"))))))

  (test-assert "raises &topology-cycle when the graph contains a cycle"
    (let* ((a (test-partition (name "a") (requirement '("b"))))
           (b (test-partition (name "b") (requirement '("a"))))
           (layout (layout
                    (disks (list (test-disk (name "d")
                                            (partitions (list a b))))))))
      (guard (exception ((topology-cycle? exception) #t))
        (topo-sort (collect-nodes layout))
        #f))))

(test-group "collect-nodes"
  (test-equal "returns every node in document order"
    '("disco" "partizione1" "partizione2")
    (let ((layout (layout
                   (disks (list (test-disk
                                 (name "disco")
                                 (partitions
                                  (list (test-partition (name "partizione1"))
                                        (test-partition (name "partizione2"))))))))))
      (map (lambda (node)
             (cond ((test-disk? node) (test-disk-name node))
                   ((test-partition? node) (test-partition-name node))
                   (else 'unknown)))
           (collect-nodes layout))))

  (test-assert "<layout> is excluded"
    (let ((layout (layout)))
      (not (any layout? (collect-nodes layout))))))

(test-group "walk"
  (test-equal "'mount visits every node in dependency order"
    '(("mount" "d") ("mount" "a") ("mount" "b") ("mount" "c"))
    (let* ((chain (chain-of '("a" "b" "c")))
           (layout (layout
                    (disks (list (test-disk (name "d") (partitions chain))))))
           (state  (mock-state)))
      (walk layout (mock-runtime state) 'mount)
      (mock-state-replay state)))

  (test-equal "'unmount visits every node in reverse dependency order"
    '(("unmount" "c") ("unmount" "b") ("unmount" "a") ("unmount" "d"))
    (let* ((chain (chain-of '("a" "b" "c")))
           (layout (layout
                    (disks (list (test-disk (name "d") (partitions chain))))))
           (state (mock-state)))
      (walk layout (mock-runtime state) 'unmount)
      (mock-state-replay state)))

  (test-assert "raises &unknown-walk-mode for an unsupported mode symbol"
    (let ((layout (layout))
          (state (mock-state)))
      (guard (exception ((unknown-walk-mode? exception)
                         (eq? 'export
                              (unknown-walk-mode-mode exception))))
        (walk layout (mock-runtime state) 'export)
        #f))))

(test-group "validate-layout"
  (test-equal "returns #t when no per-node and no cross-tree errors fire"
    #t
    (validate-layout
     (layout
      (disks (list (test-disk (name "innocent")))))))

  (test-assert "raises &topology-validation-failed listing every triggered invariant"
    (let ((layout (layout
                   (disks (list (test-disk (name "arnaldo"))
                                (test-disk (name "celeste")))))))
      (guard (exception
              ((topology-validation-failed? exception)
               (let ((errors (topology-validation-failed-errors exception)))
                 (and (= 1 (length errors))
                      (partisan-error? (first errors))))))
        (validate-layout layout)
        #f))))

(test-end "topology")
