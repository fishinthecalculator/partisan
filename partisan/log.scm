;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan log)
  #:use-module (ice-9 format)
  #:replace (warn))

(define (warn format-string . arguments)
  "Emit a @code{partisan:}-prefixed diagnostic built from FORMAT-STRING
and ARGUMENTS to @code{current-warning-port}, followed by a newline."
  (format (current-warning-port) "partisan: ~a~%"
          (apply format #f format-string arguments)))
