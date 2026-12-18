;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers quickcheck)
  #:use-module (quickcheck)
  #:use-module (quickcheck result)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 receive)
  #:export (%property-seed
            property-holds?))

;;;
;;; Run guile-quickcheck properties from SRFI-64 tests.  The patched
;;; guile-quickcheck in .guix/patches shrinks failures, so the log shows a
;;; small counterexample together with the seed that reproduces it:
;;;
;;;   PARTISAN_SEED=1234 make check TESTS=tests/simulation.scm
;;;
;;; PARTISAN_TESTS sets how many cases each property tries, 30 by default.
;;;

;; Return the integer environment variable NAME holds, or DEFAULT.
(define (environment-integer name default)
  (match (and=> (getenv name) string->number)
    ((? exact-integer? value) value)
    (_ default)))

;; The seed of every property in this process: fixed by PARTISAN_SEED, or
;; drawn once from the platform's entropy.
(define %property-seed
  (environment-integer "PARTISAN_SEED"
                       (random (expt 2 32) (random-state-from-platform))))

(define (print-counterexample name arguments explain)
  (format #t "~%property ~s failed with PARTISAN_SEED=~a~%" name %property-seed)
  (for-each (match-lambda
              ((argument . value)
               (format #t "~a =~%" argument)
               (pretty-print value #:per-line-prefix "  ")))
            arguments)
  (when explain
    (explain arguments)))

(define* (property-holds? name property
                          #:key
                          (tests (environment-integer "PARTISAN_TESTS" 30))
                          (explain #f))
  "Return @code{#t} when PROPERTY holds for TESTS generated cases.
Otherwise print NAME, the seed and the shrunk counterexample on the
current output port, then call EXPLAIN, when true, with the
counterexample as an alist of argument names and values, and return
@code{#f}."
  (define (enough? successes discards)
    (>= successes tests))
  (with-quickcheck-configuration ((seed %property-seed)
                                  (stop? enough?))
    (receive (successes stamps outcome)
        (quickcheck-results property)
      (match outcome
        (#t #t)
        (#f
         (format #t "~%property ~s gave up after ~a cases with \
PARTISAN_SEED=~a~%"
                 name successes %property-seed)
         #f)
        ((? result? result)
         (print-counterexample name (result-args result) explain)
         #f)))))
