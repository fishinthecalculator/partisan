;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan runtime)
  #:use-module (guix-lib guix records)
  #:export (runtime
            runtime?
            runtime-exec
            runtime-capture
            runtime-dry-run?
            runtime-destroy?))

;;; Abstract the side effects of partisan operations.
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
