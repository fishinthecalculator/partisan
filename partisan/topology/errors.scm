;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan topology errors)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:export (&topology-cycle
            make-topology-cycle
            topology-cycle?
            topology-cycle-path

            &unknown-walk-mode
            make-unknown-walk-mode
            unknown-walk-mode?
            unknown-walk-mode-mode

            &topology-validation-failed
            make-topology-validation-failed
            topology-validation-failed?
            topology-validation-failed-errors))

(define-exception-type &topology-cycle &partisan-error
  make-topology-cycle topology-cycle?
  (path topology-cycle-path))

(define-exception-type &unknown-walk-mode &partisan-error
  make-unknown-walk-mode unknown-walk-mode?
  (mode unknown-walk-mode-mode))

(define-exception-type &topology-validation-failed &partisan-error
  make-topology-validation-failed topology-validation-failed?
  (errors topology-validation-failed-errors))
