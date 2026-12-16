;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Fixture for (tests discovery): raises when loaded.

(define-module (discovery types broken) #:export (anything))
(define anything (this-symbol-is-not-defined-anywhere))
