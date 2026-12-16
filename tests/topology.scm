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
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))


(define %fixture-storage-path
  (list (string-append (or (getenv "abs_top_srcdir") ".") "/tests/fixtures")))

(define (chain-of names)
  (match names
    (() '())
    (_
     (map (lambda (current prior)
            (test-partition
             (name current)
             (requirement (if prior (list prior) '()))))
          names
          (cons #f (drop-right names 1))))))

(define (chain-layout names)
  (layout
   (disks (list (test-disk (name "d") (partitions (chain-of names)))))))

(define (partition-names nodes)
  (filter-map (lambda (node)
                (and (test-partition? node) (test-partition-name node)))
              nodes))

(define (node-label node)
  (match node
    ((? test-disk?) (test-disk-name node))
    ((? test-partition?) (test-partition-name node))
    (_ 'unknown)))

(define (shared-dependency-ordered?)
  (define base (test-partition (name "base")))
  (define left (test-partition (name "left") (requirement '("base"))))
  (define right (test-partition (name "right") (requirement '("base"))))
  (define top (test-partition (name "top")
                              (requirement '("left" "right"))))
  (define order
    (partition-names
     (topo-sort
      (collect-nodes
       (layout
        (disks (list (test-disk
                      (name "il_disco")
                      (partitions
                       (list top left base right))))))))))
  (define (position name)
    (list-index (lambda (n) (string=? n name)) order))
  (and (= (position "base") 0)
       (= (position "top") 3)
       (< (position "left") (position "top"))
       (< (position "right") (position "top"))))

(define (cycle-layout)
  (define a (test-partition (name "a") (requirement '("b"))))
  (define b (test-partition (name "b") (requirement '("a"))))
  (layout
   (disks (list (test-disk (name "d")
                           (partitions (list a b)))))))

(define %fruit-chain
  '("苹果"                              ; Chinese, apple (pingguo)
    "яблоко"                            ; Russian, apple (yabloko)
    "تفاح"))                            ; Arabic, apple (tuffah)

;; Lay out %FRUIT-CHAIN so that each fruit requires the next one: the
;; document order is the reverse of the dependency order.
(define (fruit-chain-layout)
  (define partitions
    (map (lambda (label dependency)
           (test-partition (name label) (requirement dependency)))
         %fruit-chain
         (append (map list (cdr %fruit-chain)) '(()))))
  (layout (disks (list (test-disk (name "d") (partitions partitions))))))

(define (fruit-cycle-message)
  (define a (test-partition (name "ვაშლი")     ; Georgian, apple (vashli)
                            (requirement '("マンゴー"))))
  (define b (test-partition (name "マンゴー")  ; Japanese, mango (mangoo)
                            (requirement '("ვაშლი"))))
  (guard (exception ((topology-cycle? exception)
                     (exception-message exception)))
    (topo-sort
     (collect-nodes
      (layout (disks (list (test-disk (name "d") (partitions (list a b))))))))
    #f))

;; Lay out two partitions where the second requires the first, the
;; reference typed decomposed (NFD) and the name precomposed (NFC).
(define (decomposed-reference-layout)
  (define peach                         ; French, peach, precomposed ê (NFC)
    (test-partition (name "p\u00eache")))
  (define grape                         ; Japanese, grape (budou)
    (test-partition (name "\u3076\u3069\u3046")
                    (requirement '("pe\u0302che")))) ; French, peach,
                                                     ; decomposed ê (NFD)
  (layout (disks (list (test-disk (name "d")
                                  (partitions (list grape peach)))))))

(define (walk-trace layout mode)
  (define state (mock-state))
  (walk layout (mock-runtime state) mode)
  (mock-state-replay state))

(define (single-partisan-error? errors)
  (and (= 1 (length errors))
       (partisan-error? (first errors))))

(test-begin "topology")

(parameterize ((%partisan-storage-path %fixture-storage-path))
  (test-group "fold-layout"
    (test-equal "visits the toplevel <layout> exactly once"
      1
      (fold-layout (lambda (node acc)
                     (if (layout? node) (+ acc 1) acc))
                   0
                   (layout)))

    (test-equal "visits every disk in document order"
      '("first" "second" "third")
      (reverse
       (fold-layout (lambda (node acc)
                      (if (test-disk? node)
                          (cons (test-disk-name node) acc)
                          acc))
                    '()
                    (layout
                     (disks (list (test-disk (name "first"))
                                  (test-disk (name "second"))
                                  (test-disk (name "third"))))))))

    (test-equal "enters recursively child fields with lists"
      '("partizione1" "partizione2")
      (reverse
       (fold-layout (lambda (node acc)
                      (if (test-partition? node)
                          (cons (test-partition-name node) acc)
                          acc))
                    '()
                    (layout
                     (disks (list (test-disk
                                   (name "discouno")
                                   (partitions
                                    (list (test-partition (name "partizione1"))
                                          (test-partition (name "partizione2"))))))))))))

  (test-group "topo-sort"
    (test-equal "returns the empty list for the empty input"
      '()
      (topo-sort '()))

    (test-equal "orders a linear dependency chain so dependencies come first"
      '("a" "b" "c")
      (partition-names
       (topo-sort (collect-nodes (chain-layout '("a" "b" "c"))))))

    (test-assert "orders a shared dependency so it precedes both children"
      (shared-dependency-ordered?))

    (test-equal "resolves dependency edges between non-Latin names"
      (reverse %fruit-chain)
      (partition-names (topo-sort (collect-nodes (fruit-chain-layout)))))

    (test-equal "resolves a decomposed reference to a precomposed name"
      '("p\u00eache" "\u3076\u3069\u3046")
      (partition-names
       (topo-sort (collect-nodes (decomposed-reference-layout)))))

    (test-assert "the cycle error names the non-Latin node it reached"
      (string-contains (fruit-cycle-message) "ვაშლი"))

    (test-assert "raises &topology-cycle when the graph contains a cycle"
      (guard (exception ((topology-cycle? exception) #t))
        (topo-sort (collect-nodes (cycle-layout)))
        #f)))

  (test-group "collect-nodes"
    (test-equal "returns every node in document order"
      '("disco" "partizione1" "partizione2")
      (map node-label
           (collect-nodes
            (layout
             (disks (list (test-disk
                           (name "disco")
                           (partitions
                            (list (test-partition (name "partizione1"))
                                  (test-partition (name "partizione2")))))))))))

    (test-assert "<layout> is excluded"
      (not (any layout? (collect-nodes (layout))))))

  (test-group "walk"
    (test-equal "'mount visits every node in dependency order"
      '(("mount" "d") ("mount" "a") ("mount" "b") ("mount" "c"))
      (walk-trace (chain-layout '("a" "b" "c")) 'mount))

    (test-equal "'unmount visits every node in reverse dependency order"
      '(("unmount" "c") ("unmount" "b") ("unmount" "a") ("unmount" "d"))
      (walk-trace (chain-layout '("a" "b" "c")) 'unmount))

    (test-assert "raises &unknown-walk-mode for an unsupported mode symbol"
      (guard (exception ((unknown-walk-mode? exception)
                         (eq? 'export
                              (unknown-walk-mode-mode exception))))
        (walk (layout) (mock-runtime (mock-state)) 'export)
        #f)))

  (test-group "validate-layout"
    (test-equal "returns #t when no per-node and no cross-tree errors fire"
      #t
      (validate-layout
       (layout
        (disks (list (test-disk (name "innocent")))))))

    (test-assert "raises &topology-validation-failed listing every triggered invariant"
      (guard (exception
              ((topology-validation-failed? exception)
               (single-partisan-error?
                (topology-validation-failed-errors exception))))
        (validate-layout
         (layout
          (disks (list (test-disk (name "arnaldo"))
                       (test-disk (name "celeste"))))))
        #f))))

(test-end "topology")
