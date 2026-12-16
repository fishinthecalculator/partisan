;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests storage)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types test-renamed)
  #:use-module ((tests helpers files)
                #:select (%fixture-storage-path))
  #:use-module (ice-9 exceptions)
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

(test-end "types")
