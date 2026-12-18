;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests storage)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types test-disk)
  #:use-module (partisan types test-renamed)
  #:use-module ((tests helpers files)
                #:select (%fixture-storage-path))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

(test-begin "types")

(test-group "fold-storages"
  (test-assert "every storage reachable through the search path can be folded
over"
    (parameterize ((%partisan-storage-path %fixture-storage-path))
      (define names (fold-storages
                     (lambda (s acc) (cons (storage-selector s) acc))
                     '()))
      (and (memq 'test-disk names)
           (memq 'test-partition names)
           #t)))

  (test-eq "storage-selector is the constructor of the storage's schema"
    'test-renamed-node
    (storage-selector test-renamed-storage))

  (test-equal "an empty search path folds to the seed value"
    'seed
    (parameterize ((%partisan-storage-path '()))
      (fold-storages (lambda (s acc)
                       (raise-exception
                        (make-exception-with-message "must not run")))
                     'seed))))

;; Return the selectors of the storages discovered under PATH.
(define (fold-storages-in path)
  (parameterize ((%partisan-storage-path path))
    (fold-storages (lambda (entry result)
                     (cons (storage-selector entry) result))
                   '())))

;; Call PROCEDURE with the registry discovered from the fixtures, bound as the
;; current one.
(define (call-with-fixture-registry procedure)
  (parameterize ((%partisan-storage-path %fixture-storage-path))
    (define registry (discover-storages %fixture-storage-path))
    (parameterize ((%storage-registry registry))
      (procedure registry))))

(define (fixture-disk)
  (test-disk (name "d")))

(test-group "storage registry"
  (test-assert "the bound registry is used"
    (call-with-fixture-registry
     (lambda (registry)
       (eq? registry (current-storage-registry)))))

  (test-eq "find-storage-for-record finds a storage through the registry"
    test-disk-storage
    (call-with-fixture-registry
     (lambda (registry)
       (find-storage-for-record (fixture-disk)))))

  (test-assert "a registry built from another path is ignored"
    (call-with-fixture-registry
     (lambda (registry)
       (parameterize ((%partisan-storage-path '()))
         (guard (exception ((unknown-storage-type? exception) #t))
           (find-storage-for-record (fixture-disk))
           #f)))))

  (test-assert "invariants come from the registry"
    (call-with-fixture-registry
     (lambda (registry)
       (memq refuse-arnaldo (fold-invariants cons '())))))

  (test-assert "constructor bindings list each storage under its module"
    (call-with-fixture-registry
     (lambda (registry)
       (match (assoc '(partisan types test-disk)
                     (storage-constructor-bindings))
         ((_ . selectors) (equal? selectors '(test-disk)))
         (#f #f)))))

  (test-equal "a directory listed twice is deduplicated"
    (fold-storages-in %fixture-storage-path)
    (fold-storages-in (append %fixture-storage-path %fixture-storage-path))))

(test-end "types")
