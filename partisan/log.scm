;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan log)
  #:use-module (ice-9 format)
  #:replace (warn))

;;;
;;; The one-procedure diagnostics module the design's §18.2 defers
;;; until a second consumer appears.  That consumer is the idempotent
;;; @code{apply}: the per-type create channels must announce, in plain
;;; words, that a destructive operation is being skipped because the
;;; device already matches the layout.  Keeping the writer here rather
;;; than on @code{<runtime>} honours the §18.2 rule that the runtime
;;; record carries only what a content type proves it needs.
;;;
;;; @code{warn} writes to Guile's own @code{current-warning-port}
;;; parameter — which defaults to the standard error port — rather than
;;; a partisan-specific one, so no core binding is shadowed and callers
;;; already know how to rebind it.  The CLI @code{apply} runner
;;; parameterises it to the error port it was handed so skip notices
;;; land on the same stream as its diagnostics; tests parameterise it to
;;; a string port to assert the notice was emitted.  @code{warn} is
;;; declared with @code{#:replace} because it deliberately shadows the
;;; core @code{warn} with a partisan-prefixed, format-string writer.
;;;

(define (warn format-string . arguments)
  "Emit a @code{partisan:}-prefixed diagnostic built from FORMAT-STRING
and ARGUMENTS to @code{current-warning-port}, followed by a newline."
  (format (current-warning-port) "partisan: ~a~%"
          (apply format #f format-string arguments)))
