;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests storage)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (ice-9 exceptions)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

;; The fixture storages in tests/fixtures.  The test environment puts
;; that directory on GUILE_LOAD_PATH, so their modules resolve.
(define %fixture-storage-path
  (list (string-append (or (getenv "abs_top_srcdir") ".") "/tests/fixtures")))

(test-begin "types")

(test-group "fold-storages"
  (test-assert "every storage reachable through the search path can be folded
over"
    (parameterize ((%partisan-storage-path %fixture-storage-path))
      (define names (fold-storages
                     (lambda (s acc) (cons (storage-name s) acc))
                     '()))
      (and (memq 'test-disk names)
           (memq 'test-partition names)
           #t)))

  (test-equal "an empty search path folds to the seed value"
    'seed
    (parameterize ((%partisan-storage-path '()))
      (fold-storages (lambda (s acc)
                       (raise-exception
                        (make-exception-with-message "must not run")))
                     'seed))))

(test-end "types")
