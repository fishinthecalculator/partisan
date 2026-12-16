;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Fixture for (tests discovery): exports a value that
;;; (discovery types leland-palmer) re-exports.

(define-module (discovery types mike) #:export (shared-record))
(define shared-record '(shared))
