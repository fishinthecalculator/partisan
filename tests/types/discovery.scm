;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types discovery)
  #:use-module (partisan storage)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

;;; This test relies on the partisan source root being on the Guile
;;; %load-path, which '%partisan-storage-path' searches by default.

(define (selectors-on-path)
  (sort
   (fold (lambda (name acc)
           (if (memq name acc) acc (cons name acc)))
         '()
         (fold-storages
          (lambda (storage acc) (cons (storage-selector storage) acc))
          '()))
   (lambda (a b)
     (string<? (symbol->string a) (symbol->string b)))))

(test-begin "types/discovery")

(test-group "fold-storages"
  (test-assert "every shipped selector is reachable"
    (receive (names) (selectors-on-path)
      (and (memq 'disk        names)
           (memq 'partition   names)
           (memq 'gpt         names)
           (memq 'filesystem  names)
           (memq 'swap        names)
           #t))))

(test-end "types/discovery")
