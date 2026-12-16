;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan parted errors)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:export (&parted-error
            make-parted-error
            parted-error?

            &parted-mklabel-failed
            make-parted-mklabel-failed
            parted-mklabel-failed?
            parted-mklabel-failed-device

            &destructive-operation-refused
            make-destructive-operation-refused
            destructive-operation-refused?
            destructive-operation-refused-device

            &partition-order-violation
            make-partition-order-violation
            partition-order-violation?
            partition-order-violation-prior
            partition-order-violation-current))

(define-exception-type &parted-error &partisan-error
  make-parted-error parted-error?)

(define-exception-type &parted-mklabel-failed &parted-error
  make-parted-mklabel-failed parted-mklabel-failed?
  (device parted-mklabel-failed-device))

(define-exception-type &destructive-operation-refused &parted-error
  make-destructive-operation-refused destructive-operation-refused?
  (device destructive-operation-refused-device))

(define-exception-type &partition-order-violation &parted-error
  make-partition-order-violation partition-order-violation?
  (prior partition-order-violation-prior)
  (current partition-order-violation-current))
