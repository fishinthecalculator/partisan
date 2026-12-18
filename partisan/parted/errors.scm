;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan parted errors)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:export (&parted-error
            make-parted-error
            parted-error?

            &partition-order-violation
            make-partition-order-violation
            partition-order-violation?
            partition-order-violation-prior
            partition-order-violation-current))

(define-exception-type &parted-error &partisan-error
  make-parted-error parted-error?)

(define-exception-type &partition-order-violation &parted-error
  make-partition-order-violation partition-order-violation?
  (prior partition-order-violation-prior)
  (current partition-order-violation-current))
