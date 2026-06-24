;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:export (&partisan-error
            make-partisan-error
            partisan-error?))

(define-exception-type &partisan-error &error
  make-partisan-error partisan-error?)
