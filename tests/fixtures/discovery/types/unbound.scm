;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Fixture for (tests discovery): exports a name it never defines.

(define-module (discovery types unbound) #:export (defined-export undefined-export))
(define defined-export '(defined))
