;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Fixture for (tests discovery): re-exports shared-record.

(define-module (discovery types leland-palmer)
  #:use-module (discovery types mike)
  #:re-export (shared-record))
