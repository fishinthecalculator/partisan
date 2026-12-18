;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Return the system tests exported by every (partisan tests ...) module
;;; on the load path.  Adapted from sops-guix's sops/tests.scm.

(define-module (partisan tests)
  #:use-module (guix discovery)
  #:use-module ((guix ui) #:select (warn-about-load-error))
  #:use-module ((gnu tests) #:select (system-test?))
  #:export (all-system-tests))

;; Return the list of modules that define system tests.
(define (test-modules)
  (scheme-modules
   (dirname (dirname (search-path %load-path "partisan/parted.scm")))
   "partisan/tests"
   #:warn warn-about-load-error))

;; Invoke PROCEDURE on each system test, threading the result.
(define (fold-system-tests procedure init)
  (fold-module-public-variables
   (lambda (value result)
     (if (system-test? value)
         (procedure value result)
         result))
   init
   (test-modules)))

(define (all-system-tests)
  "Return the list of @code{<system-test>} values reachable through
the load path."
  (reverse (fold-system-tests cons '())))
