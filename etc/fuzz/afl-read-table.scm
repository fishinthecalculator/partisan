#!/bin/sh
# -*- mode: scheme; -*-
exec guile --no-auto-compile -s "$0" "$@"
!#
;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Fuzz how partisan reads partition tables, through libparted, with AFL++
;;; in QEMU mode.  Crashes and aborts of etc/fuzz/read-table.scm land in
;;; OUTPUT/findings/default/crashes.
;;; A second run with the same OUTPUT resumes the campaign, keeping its
;;; progress. The crashes found before move to crashes.DATE and still count.
;;;
;;;   guix shell -m manifest.scm -D -f guix.scm aflplusplus -- etc/fuzz/afl-read-table.scm OUTPUT [SECONDS]
;;;
;;; SECONDS defaults to 3600.  The variables are documented in
;;; docs/env_variables.md of AFL++ 5.02c:
;;;   <https://github.com/AFLplusplus/AFLplusplus/blob/stable/docs/env_variables.md>
;;;   - AFL_QEMU_INST_RANGES instruments libparted's code only. When
;;;     AFL_INST_LIBS is set, it overrides AFL_QEMU_INST_RANGES and instrument
;;;     Guile too;
;;;   - AFL_SKIP_CPUFREQ and AFL_I_DONT_CARE_ABOUT_MISSING_CRASHES let it
;;;     run without changing the host's CPU governor or core pattern;
;;;   - AFL_AUTORESUME resumes the campaign already in OUTPUT, if any exist
;;;   - AFL_NO_UI prints a log instead of the status screen when the output
;;;     is not a terminal, as under make.
;;;
;;; Child processes are started with 'spawn', see "Processes" in the
;;; Guile 3.0.11 manual:
;;;   <https://www.gnu.org/software/guile/manual/html_node/Processes.html>

(use-modules (ice-9 binary-ports)
             (ice-9 format)
             (ice-9 ftw)
             (ice-9 match)
             (ice-9 regex)
             (rnrs bytevectors)
             (srfi srfi-1)
             (srfi srfi-26))

(define %default-seconds "3600")

;; The program run by afl-qemu-trace: it prints the executable mapping of
;; libparted in the emulated process, which /proc/self/maps shows with
;; guest addresses under QEMU.  libparted is loaded late, by dlopen, so
;; AFL_QEMU_INST_RANGES can't name its file. Its address is the same from
;; run to run, since QEMU maps deterministically.
(define %libparted-range-program
  '((use-modules (partisan parted) (ice-9 match) (ice-9 rdelim))
    (false-if-exception (read-partition-table (cadr (command-line))))
    (call-with-input-file "/proc/self/maps"
      (lambda (port)
        (define (scan)
          (match (read-line port)
            ((? eof-object?) #f)
            (line
             (match (string-split line #\space)
               ((addresses "r-xp" . _)
                (if (string-contains line "/libparted.so")
                    (format #t "0x~a~%"
                            (string-join (string-split addresses #\-) "-0x"))
                    (scan)))
               (_ (scan))))))
        (scan))
      #:encoding "UTF-8")))

(define (program->string forms)
  (string-join (map (cut format #f "~s" <>) forms) "\n"))

(define (fail program status message . arguments)
  (format (current-error-port) "~a: ~?~%" program message arguments)
  (exit status))

;; The executable file NAME in PATH, like 'command -v', or #f.
(define (find-program name)
  (find (lambda (file)
          (and (access? file X_OK)
               (not (file-is-directory? file))))
        (map (cut string-append <> "/" name)
             (parse-path (getenv "PATH")))))

(define (mkdir-p directory)
  (unless (file-exists? directory)
    (mkdir-p (dirname directory))
    (mkdir directory)))

;; The exit code of STATUS, as a shell reports it.
(define (exit-code status)
  (or (status:exit-val status)
      (+ 128 (status:term-sig status))))

;; Wait for PID; when it fails, exit with its code, as 'set -e' does.
(define (wait-for pid)
  (match (exit-code (cdr (waitpid pid)))
    (0 #t)
    (code (exit code))))

(define (call-with-null-port proc)
  (call-with-output-file "/dev/null" proc #:binary #t))

;; Run COMMAND with its standard error discarded.
(define (run-quietly . command)
  (wait-for
   (call-with-null-port
    (lambda (null)
      (spawn (first command) command #:error null)))))

;; Run COMMAND with its standard error discarded, and return its standard
;; output without the trailing newlines, like '$(COMMAND 2>/dev/null)'.
(define (capture-quietly . command)
  (define ports (pipe))
  (define pid
    (call-with-null-port
     (lambda (null)
       (spawn (first command) command
              #:output (cdr ports)
              #:error null))))
  (close-port (cdr ports))
  (define output (get-bytevector-all (car ports)))
  (close-port (car ports))
  (wait-for pid)
  (string-trim-right (if (eof-object? output) "" (utf8->string output))
                     #\newline))

(define (environment-with settings)
  (define (overridden? entry)
    (any (match-lambda
           ((name . _) (string-prefix? (string-append name "=") entry)))
         settings))
  (append (map (match-lambda
                 ((name . value) (string-append name "=" value)))
               settings)
          (remove overridden? (environ))))

;; The number of crashing inputs under DIRECTORY.  A resumed campaign
;; renames the crashes of the former one to crashes.DATE, so count them
;; all.
(define (count-crashes directory)
  (define (keep file stat count) count)
  (file-system-fold (const #t)
                    (lambda (file stat count)
                      (if (and (eq? 'regular (stat:type stat))
                               (string-match "/crashes.*/id:" file))
                          (+ count 1)
                          count))
                    keep
                    keep
                    keep
                    (lambda (file stat errno count) count)
                    0
                    directory))

(define (fuzz program output seconds)
  (unless (find-program "afl-fuzz")
    (fail program 1 "afl-fuzz not found; add aflplusplus to the environment"))
  (define source-directory
    (canonicalize-path (string-append (dirname program) "/../..")))
  (define harness (string-append source-directory "/etc/fuzz/read-table.scm"))
  (define guile (canonicalize-path (find-program "guile")))
  (define seeds (string-append output "/seeds"))
  (define findings (string-append output "/findings"))

  (mkdir-p seeds)
  (run-quietly "guile" "--no-auto-compile" "-L" source-directory harness
               "--seeds" seeds)

  (define range
    (capture-quietly "afl-qemu-trace" guile "--no-auto-compile"
                     "-L" source-directory
                     "-c" (program->string %libparted-range-program)
                     (string-append seeds "/empty.img")))
  (when (string-null? range)
    (fail program 1 "libparted is not mapped by the harness"))

  ;; AFL++ only checks whether AFL_NO_UI is set, so leave it unset on a
  ;; terminal.
  (define settings
    `(("AFL_QEMU_INST_RANGES" . ,range)
      ("AFL_SKIP_CPUFREQ" . "1")
      ("AFL_I_DONT_CARE_ABOUT_MISSING_CRASHES" . "1")
      ("AFL_AUTORESUME" . "1")
      ,@(if (isatty? (current-output-port))
            '()
            '(("AFL_NO_UI" . "1")))))
  (wait-for
   (spawn "afl-fuzz"
          (list "afl-fuzz" "-Q" "-t" "20000" "-V" seconds
                "-i" seeds "-o" findings
                "--" guile "--no-auto-compile" "-L" source-directory
                harness "@@")
          #:environment (environment-with settings)))

  (define crashes (count-crashes (string-append findings "/default")))
  (unless (zero? crashes)
    (fail program 1 "~a crashing inputs in ~a/default/crashes*"
          crashes findings)))

(define (main arguments)
  (match arguments
    ((program output . rest)
     (fuzz program output
           (match rest
             ((or () ("" . _)) %default-seconds)
             ((seconds . _) seconds))))
    ((program . _)
     (format (current-error-port) "usage: ~a OUTPUT [SECONDS]~%" program)
     (exit 2))))

(main (command-line))
