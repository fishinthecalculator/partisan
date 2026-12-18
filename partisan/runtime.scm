;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan runtime)
  #:use-module (partisan errors)
  #:use-module ((partisan parted)
                #:select (commit-partition-table!
                          read-partition-table
                          table-edits->command
                          table-observation))
  #:use-module (partisan utils)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (system foreign)
  #:use-module (system foreign-library)
  #:export (runtime
            runtime?
            runtime-exec
            runtime-capture
            runtime-root-mount
            runtime-dry-run?
            runtime-read-file
            runtime-read-partition-table
            runtime-commit-partition-table
            runtime-resolve-path
            runtime-readable?
            runtime-isolate

            local-runtime
            mock-runtime
            dry-run-runtime

            missing-commands

            &missing-tools
            make-missing-tools
            missing-tools?
            missing-tools-tools
            missing-tools-error

            &isolation-failed
            make-isolation-failed
            isolation-failed?
            isolation-failed-reason
            isolation-error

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

  ;; Procedure reading a file of the machine the runtime acts on, such as
  ;; /proc/mounts.
  ;;   Signature: (path) -> string-or-#f
  ;;
  ;; Returns #f when PATH can't be read.  Probes go through it instead of
  ;; the host's file system, so tests and simulations stay hermetic.
  (read-file runtime-read-file
             (default read-file))

  ;; Procedure reading the partition table of a disk.
  ;;   Signature: (device) -> table-observation
  (read-partition-table runtime-read-partition-table
                        (default read-partition-table))

  ;; Procedure writing table edits to a disk in one commit.
  ;;   Signature: (device edits) -> unspecified
  ;;
  ;; EDITS is a list of the table edits documented in (partisan parted).
  (commit-partition-table runtime-commit-partition-table
                          (default local-commit-partition-table))

  ;; Procedure following the symbolic links of a file name of the machine
  ;; the runtime acts on.
  ;;   Signature: (path) -> path
  ;;
  ;; Layouts name devices by stable links such as /dev/disk/by-id/..., while
  ;; /proc/mounts and /proc/swaps list kernel names such as /dev/sda1.
  ;; Returns PATH itself when it can't be resolved.
  (resolve-path runtime-resolve-path
                (default resolve-path))

  ;; Procedure telling whether the process may read a device of the
  ;; machine the runtime acts on.
  ;;   Signature: (path) -> boolean
  ;;
  ;; The local runtime asks access(2).  The default says yes, so mock and
  ;; simulated devices, which exist nowhere, read.
  (readable? runtime-readable?
             (default (const #t)))

  ;; Procedure calling a thunk where the mounts it makes stay invisible to
  ;; the rest of the machine.
  ;;   Signature: (thunk) -> value
  ;;
  ;; Returns what THUNK returns.  The local runtime calls THUNK in a child
  ;; process with a private mount namespace, so THUNK's value must be
  ;; readable data such as a symbol.  The default calls THUNK directly.
  (isolate runtime-isolate
           (default (lambda (thunk) (thunk)))))

;; Local runtime: run commands in the current system

;; Run COMMAND on the local host via 'system*'.  Return the exit code,
;; or #f if the child was killed by a signal.
(define (local-exec . command)
  (status:exit-val (apply system* command)))

;; Run COMMAND on the local host, capture standard output, and return
;; three values: EXIT, STDOUT, STDERR.
(define (local-capture . command)
  ;; Drain buffered Scheme output before spawning so the child does not inherit
  ;; and replay it onto the captured streams.
  (force-output (current-output-port))
  (force-output (current-error-port))

  (define stdout-pipe (pipe))
  (define stdout-input-port (car stdout-pipe))
  (define stdout-output-port (cdr stdout-pipe))

  (define stderr-port
    (mkstemp (string-append (or (getenv "TMPDIR") "/tmp")
                            "/partisan-stderr-XXXXXX")))
  ;; The open port keeps the file alive; nothing is left behind on exit.
  (delete-file (port-filename stderr-port))

  (define pid
    (spawn (first command) command
           #:output stdout-output-port
           #:error stderr-port))
  ;; Close the write end in this process, so the read sees end of file
  ;; when the child exits.
  (close-port stdout-output-port)

  ;; Decode child output as UTF-8, not with the locale's encoding.
  (set-port-encoding! stdout-input-port "UTF-8")
  (set-port-encoding! stderr-port "UTF-8")

  (define stdout (get-string-all stdout-input-port))
  (close-port stdout-input-port)
  (define status (cdr (waitpid pid)))

  ;; The child shared the file offset of STDERR-PORT; read from the start.
  (seek stderr-port 0 SEEK_SET)
  (define stderr (get-string-all stderr-port))
  (close-port stderr-port)

  (values (status:exit-val status) stdout stderr))

;; Number of times 'local-reread-partition-table' asks the kernel to
;; reread a partition table before giving up: the kernel refuses while
;; udev still holds the device open after the commit.
(define %reread-attempts 16)

(define (local-reread-partition-table device)
  (define (poll remaining)
    (or (<= remaining 0)
        (eqv? 0 (local-exec "blockdev" "--rereadpt" device))
        (poll (- remaining 1))))
  (unless (string-prefix? "/dev/loop" device)
    (poll %reread-attempts))
  (local-exec "udevadm" "settle"))

(define (local-commit-partition-table device edits)
  (commit-partition-table! device edits local-reread-partition-table))

;; Linux constants from <sched.h> and <sys/mount.h>, documented in
;; unshare(2) and mount(2):
;;   <https://man7.org/linux/man-pages/man2/unshare.2.html>
;;   <https://man7.org/linux/man-pages/man2/mount.2.html>
(define %clone-newns #x00020000)
(define %ms-rec #x4000)
(define %ms-private #x40000)

(define unshare
  (foreign-library-function #f "unshare"
                            #:return-type int
                            #:arg-types (list int)
                            #:return-errno? #t))

(define mount-system-call
  (foreign-library-function #f "mount"
                            #:return-type int
                            #:arg-types (list '* '* '* unsigned-long '*)
                            #:return-errno? #t))

;; Raise &isolation-failed unless STATUS, returned by the system call
;; NAME along with ERRNO, is zero.
(define (check-system-call name status errno)
  (unless (zero? status)
    (raise-exception
     (isolation-error (format #f "~a: ~a" name (strerror errno))))))

;; Give the calling process its own mount namespace, then make every mount
;; in it private, so that mounts made from now on don't propagate back to
;; the namespace it came from.  This is what 'unshare --mount' does by
;; default, see unshare(1) from util-linux 2.42.2.
(define (unshare-mount-namespace)
  (receive (status errno) (unshare %clone-newns)
    (check-system-call "unshare" status errno))
  (receive (status errno)
      (mount-system-call %null-pointer (string->pointer "/") %null-pointer
                         (logior %ms-rec %ms-private) %null-pointer)
    (check-system-call "mount" status errno)))

(define (exception->text exception)
  (match exception
    ((? isolation-failed?) (isolation-failed-reason exception))
    ((? exception-with-message?)
     (string-join
      (cons (exception-message exception)
            (if (exception-with-irritants? exception)
                (map (lambda (irritant) (format #f "~s" irritant))
                     (exception-irritants exception))
                '()))
      " "))
    (_ (format #f "~s" exception))))

;; In the child forked by 'local-isolate': call THUNK in a private mount
;; namespace, write its value or the error to PORT, and exit without
;; running anything of the parent's dynamic extent.
(define (run-isolated-child thunk port)
  (with-exception-handler
      (lambda (exception) (primitive-_exit 1))
    (lambda ()
      (define reply
        (with-exception-handler
            (lambda (exception) (list 'error (exception->text exception)))
          (lambda ()
            (unshare-mount-namespace)
            (list 'value (thunk)))
          #:unwind? #t))
      (set-port-encoding! port "UTF-8")
      (write reply port)
      (force-output port)
      (primitive-_exit 0))
    #:unwind? #t))

;; In the parent: read the reply of the child PID from PORT, reap the
;; child, and return the value it sent or raise its error.
(define (collect-isolated-reply pid port)
  (set-port-encoding! port "UTF-8")
  (define reply (read port))
  (close-port port)
  (define status (cdr (waitpid pid)))
  (match reply
    (('value value) value)
    (('error text) (raise-exception (isolation-error text)))
    (_ (raise-exception
        (isolation-error
         (format #f "the isolated process ended with status ~a \
without a reply" (or (status:exit-val status)
                     (status:term-sig status))))))))

;; Call THUNK in a child process with a private mount namespace, as
;; systemd-repart does with FORK_NEW_MOUNTNS|FORK_MOUNTNS_SLAVE before
;; mounting the file systems it populates (src/partition/repart.c, systemd
;; v257).  unshare(2) can't give a thread of a multithreaded process its
;; own mount namespace, hence the fork.
(define (local-isolate thunk)
  ;; Drain buffered output so the child doesn't print it a second time.
  (force-output (current-output-port))
  (force-output (current-error-port))
  (define channel (pipe))
  (define input (car channel))
  (define output (cdr channel))
  (match (primitive-fork)
    (0 (close-port input)
       (run-isolated-child thunk output))
    (pid (close-port output)
         (collect-isolated-reply pid input))))

(define* (local-runtime #:key (root-mount "/mnt")
                              dry-run?)
  "Return a runtime record that runs commands directly on this machine."
  (runtime
   (exec local-exec)
   (capture local-capture)
   (isolate local-isolate)
   (readable? (lambda (path) (access? path R_OK)))
   (root-mount root-mount)
   (dry-run? dry-run?)))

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
                       (capture-returns (lambda _ (values 0 "" "")))
                       (read-file-returns (const #f))
                       (read-table-returns
                        (lambda (device)
                          (table-observation (device device))))
                       (commit-table-returns (const *unspecified*))
                       (resolve-path-returns identity))
  "Return a runtime record that records executed and captured commands into
STATE.

EXEC-RETURNS is a procedure that produces the exit code of each @code{exec}
as an integer. It is called with a command represented as a list of strings as
its first argument.  CAPTURE-RETURNS is a procedure called for each
@code{capture} call, with the same argument as EXEC-RETURNS, and returns three
values: @code{EXIT}, @code{STDOUT} and @code{STDERR}. Both default to: noop and
return @code{0}.  READ-FILE-RETURNS is called with a file name and returns
its contents or @code{#f}; by default no file is readable, so nothing looks
mounted or active.

Reading a partition table records @code{(\"libparted\" \"read\" DEVICE)}
and returns what READ-TABLE-RETURNS returns when called with DEVICE: by
default a disk with no partition table.  Committing table edits records
the command @code{table-edits->command} returns for them and calls
COMMIT-TABLE-RETURNS with the device and the edits.  Resolving a file name
returns what RESOLVE-PATH-RETURNS returns for it: by default the name
itself, as if no file were a symbolic link."
  (runtime
   (exec
    (lambda command
      (mock-state-calls-cons! command state)
      (exec-returns command)))
   (capture
    (lambda command
      (mock-state-calls-cons! command state)
      (capture-returns command)))
   (read-file read-file-returns)
   (read-partition-table
    (lambda (device)
      (mock-state-calls-cons! (list "libparted" "read" device) state)
      (read-table-returns device)))
   (commit-partition-table
    (lambda (device edits)
      (mock-state-calls-cons! (table-edits->command device edits) state)
      (commit-table-returns device edits)))
   (resolve-path resolve-path-returns)))

(define* (dry-run-runtime state #:key (root-mount "/mnt"))
  "Return a mock-runtime that records into STATE and runs in dry-run mode."
  (runtime
   (inherit (mock-runtime state))
   (root-mount root-mount)
   (dry-run? #t)))

;;;
;;; Missing-tools.
;;;

(define (command-on-path? command)
  (any (lambda (directory)
         (define file (string-append directory "/" command))
         (and (access? file X_OK)
              (eq? 'regular (stat:type (stat file)))))
       (parse-path (or (getenv "PATH") ""))))

(define (missing-commands commands)
  "Return the subset of COMMANDS not found on @code{$PATH}."
  (remove command-on-path? commands))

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

(define-exception-type &isolation-failed &partisan-error
  make-isolation-failed isolation-failed?
  (reason isolation-failed-reason))

(define (isolation-error reason)
  "Return the exception for a call in a private mount namespace that
failed for REASON, a text."
  (make-exception
   (make-isolation-failed reason)
   (make-exception-with-message
    (format #f "isolated observation failed: ~a" reason))
   (make-exception-with-origin 'partisan)))

(define (tool-checking-runtime-wrapper base tools)
  "Return a runtime that delegates to BASE but raises @code{&missing-tools}
when a command not in TOOLS runs."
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
