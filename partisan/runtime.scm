;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan runtime)
  #:use-module (partisan errors)
  #:use-module (partisan utils)
  #:use-module (guix-lib guix records)
  #:use-module (fibers)
  #:use-module (fibers channels)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (runtime
            runtime?
            runtime-exec
            runtime-capture
            runtime-root-mount
            runtime-dry-run?
            runtime-destroy?
            runtime-force?

            local-runtime
            mock-runtime
            dry-run-runtime

            missing-commands

            &missing-tools
            make-missing-tools
            missing-tools?
            missing-tools-tools
            missing-tools-error

            tool-checking-runtime-wrapper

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

  ;; String containing the absolute file name under which the layout's "/" is
  ;; mounted.  Filesystem types prepend this prefix to their declared
  ;; mountpoint when computing the actual mount target on the current run.
  (root-mount runtime-root-mount
              (default "/mnt"))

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
            (default #f))

  ;; Whether the current run must re-apply destructive operations even when
  ;; the device already matches the layout.
  (force? runtime-force?
          (default #f)))

;; Local runtime: run commands in the current system

;; Run COMMAND on the local host via 'system*'.  Return the exit code,
;; or #f if the child was killed by a signal.
(define (local-exec . command)
  (status:exit-val (apply system* command)))

;; Run COMMAND on the local host, capture standard output, and return
;; three values: EXIT, STDOUT, STDERR.
(define (local-capture . command)
  ;; Drain buffered Scheme output before spawning so the child does not inherit
  ;; and replay it onto the captured pipes.
  (force-output (current-output-port))
  (force-output (current-error-port))

  (define stdout-pipe (pipe))
  (define stderr-pipe (pipe))

  (define stdout-input-port (car stdout-pipe))
  (define stdout-output-port (cdr stdout-pipe))

  (define stderr-input-port (car stderr-pipe))
  (define stderr-output-port (cdr stderr-pipe))

  (define pid
    (spawn (first command) command
           #:output stdout-output-port
           #:error stderr-output-port))
  ;; Close the write ends in this process and release them.
  (close-port stdout-output-port)
  (close-port stderr-output-port)

  ;; Suspendable ports return EAGAIN only if the file descriptor is non
  ;; blocking, otherwise they block the whole OS thread.
  (set-port-nonblocking! stdout-input-port)
  (set-port-nonblocking! stderr-input-port)

  ;; Decode child output as UTF-8, not with the locale's encoding.
  (set-port-encoding! stdout-input-port "UTF-8")
  (set-port-encoding! stderr-input-port "UTF-8")

  (match (run-fibers
          (lambda ()
            (define out-ch (make-channel))
            (define err-ch (make-channel))
            (spawn-fiber
             (lambda ()
               (put-message out-ch
                            (get-string-all (car stdout-pipe)))))
            (spawn-fiber
             (lambda ()
               (put-message err-ch
                            (get-string-all (car stderr-pipe)))))
            (cons (get-message out-ch)
                  (get-message err-ch)))
          #:drain? #t
          #:install-suspendable-ports? #t)
    ((stdout . stderr)
     (close-port stdout-input-port)
     (close-port stderr-input-port)
     (values (status:exit-val (cdr (waitpid pid)))
             stdout
             stderr))))

(define* (local-runtime #:key (root-mount "/mnt")
                              dry-run?
                              destroy?
                              force?)
  "Return a runtime record that runs commands directly on this machine."
  (runtime
   (exec local-exec)
   (capture local-capture)
   (root-mount root-mount)
   (dry-run? dry-run?)
   (destroy? destroy?)
   (force? force?)))

;;; Mock runtime: records every command executed into a list. For tests.

(define-record-type* <mock-state> mock-state
  make-mock-state mock-state?

  ;; A mutable variable cell wrapping the recorded calls list.
  (box mock-state-box
       (default (make-variable '()))))

(define (mock-state-calls state)
  "Return the calls recorded into STATE so far, most recent first."
  (variable-ref (mock-state-box state)))

;; Prepend COMMAND to STATE's calls list.
(define (mock-state-calls-cons! command state)
  (define box (mock-state-box state))
  (variable-set! box (cons command (variable-ref box)))
  state)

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
      (mock-state-calls-cons! command state)
      (exec-returns command)))
   (capture
    (lambda command
      (mock-state-calls-cons! command state)
      (capture-returns command)))))

(define* (dry-run-runtime state #:key (root-mount "/mnt"))
  "Return a mock-runtime that records into STATE, has the authority to run
destructive operations, and runs in dry-run mode."
  (runtime
   (inherit (mock-runtime state))
   (root-mount root-mount)
   (destroy? #t)
   (dry-run? #t)))

;;;
;;; Missing-tools.
;;;

(define (missing-commands commands)
  "Return the subset of COMMANDS not found on @code{$PATH}."
  (filter
   (lambda (tool)
     (not (zero?
           (status:exit-val
            (system* "sh" "-c"
                     (string-append "command -v " tool " >/dev/null 2>&1"))))))
   commands))

(define-exception-type &missing-tools &partisan-error
  make-missing-tools missing-tools?
  (tools missing-tools-tools))

(define (missing-tools-error tools)
  "Return a compound exception for a run whose layout needs commands not
found on @code{PATH}, or for an action that invoked an undeclared tool."
  (make-exception
   (make-missing-tools tools)
   (make-exception-with-message
    (format #f "required command~p not found on PATH: ~a"
            (length tools) (string-join tools ", ")))
   (make-exception-with-origin 'partisan)))

(define (tool-checking-runtime-wrapper base tools)
  "Return a runtime that delegates to BASE but raises @code{&missing-tools}
the moment an @code{exec} or @code{capture} invokes a command whose name
is not in TOOLS."
  (define (checked runner)
    (lambda command
      (define tool (and (pair? command) (car command)))
      (unless (and tool (member tool tools))
        (raise-exception (missing-tools-error (list tool))))
      (apply runner command)))
  (runtime
   (inherit base)
   (exec (checked (runtime-exec base)))
   (capture (checked (runtime-capture base)))))
