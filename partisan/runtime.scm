;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan runtime)
  #:use-module (guix-lib guix records)
  #:use-module (srfi srfi-1)
  #:export (runtime
            runtime?
            runtime-exec
            runtime-capture
            runtime-dry-run?
            runtime-destroy?

            mock-runtime

            mock-state
            mock-state?
            mock-state-calls
            mock-state-replay))

;;; Runtime record type

(define-record-type* <runtime> runtime
  make-runtime runtime?

  ;; Procedure to run commands with side effects.
  ;;   Signature: (cmd arg ...) -> exit-code
  ;;
  ;; Fork-execs CMD with the given ARGs. Returns the integer exit code
  ;; or #f if the child was killed by a signal.
  (exec runtime-exec)

  ;; Procedure that runs a command and returns standard output and standard
  ;; error.
  ;;   Signature: (cmd arg ...) -> (values exit stdout stderr)
  ;;
  ;; Used when type specific code needs to read a tool's output
  ;; (like 'blkid' for a UUID, 'lsblk' for geometry).
  (capture runtime-capture)

  ;; Whether the current run prints the execution instead of executing or not.
  ;; When #t the EXEC and CAPTURE runners are typically swapped for logging
  ;; noops (like dry-run-runtime). Filesystem type specific procedures must
  ;; additionally consult this flag.
  (dry-run? runtime-dry-run?
            (default #f))

  ;; Whether the current run is authorized to perform destructive operations.
  ;; The frontend sets this to #t only after explicit consent by the user
  ;; (or the user supplied --yes for unattended runs). Filesystem type specific
  ;; procedures must consult it before issuing destructive commands.
  (destroy? runtime-destroy?
            (default #f)))

;;; Mock runtime: records every command executed into a lists. For tests.

(define-record-type* <mock-state> mock-state
  make-mock-state mock-state?
  (calls mock-state-calls
         (default '())))

(define (mock-state-calls-cons command state)
  "Insert COMMAND at the top of the calls list of STATE."
  (mock-state
   (inherit state)
   (calls (cons command (mock-state-calls state)))))

(define (mock-state-replay state)
  "Return the calls recorded into STATE in invocation order."
  (reverse (mock-state-calls state)))

(define* (mock-runtime state
                       #:key (exec-returns (const 0))
                       (capture-returns (lambda _ (values 0 "" ""))))
  "Return a runtime record that records executed and captured commands into
STATE.

EXEC-RETURNS is a procedure that produces the exit code of each @code{exec}
as an integer. It is called with a command represented as a list of strings as
its first argument.  CAPTURE-RETURNS is a procedure called for each
@code{capture} call, with the same argument as EXEC-RETURNS, and returns three
values: @code{EXIT}, @code{STDOUT} and @code{STDERR}. Both default to: noop and
return @code{0}."
  (runtime
   (exec
    (lambda command
      (mock-state-calls-cons command state)
      (exec-returns command)))
   (capture
    (lambda command
      (mock-state-calls-cons command state)
      (capture-returns command)))))
