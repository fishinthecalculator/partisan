;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan cli)
  #:use-module (arguments)
  #:use-module (partisan errors)
  #:use-module (partisan cli explain)
  #:use-module (partisan load)
  #:use-module (partisan runtime)
  #:use-module ((partisan schema fields) #:select (%unset))
  #:use-module (partisan topology)
  #:use-module (partisan topology errors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (main
            run
            run-explain))

;;;
;;; The 'partisan' CLI.  Exceptions propagate unchanged to the process
;;; boundary.
;;;

;;;
;;; Parsers.
;;;

(define explain-parser
  (argument-parser
   #:program "parti explain"
   #:description "Pretty-print LAYOUT: every node, schema docstrings, \
resolved values, declared dependencies.  Useful before destructive \
runs and in code review."
   (positional (name 'layout) (metavar "LAYOUT")
               (help "Path to a layout.scm file."))
   (flag (name 'show-unset)
         (help "Include fields whose resolved value is unset."))))

(define top-parser
  (argument-parser
   #:program "parti"
   #:description "Declarative layout DSL for Guile."
   (subcommand (name 'explain) (parser explain-parser)
               (help "Pretty-print LAYOUT with schema docstrings."))))

;;;
;;; Subcommand body.
;;;

;;;
;;; The 'explain' subcommand.  Validate first so unresolvable selectors
;;; fail before pretty-printing.
;;;

(define* (run-explain layout-file
                      #:key (show-unset? #f)
                            (output (current-output-port))
                            (error-port (current-error-port)))
  "Load and validate LAYOUT-FILE, then describe it on OUTPUT with
@code{explain-layout}.  Return @code{0}."
  (define layout (load-layout layout-file))
  (validate-layout layout)
  (explain-layout layout output #:show-unset? show-unset?)
  0)

;;;
;;; Argument-error rendering.  guile-arguments puts the message in an
;;; '&exception-with-message' composed with '&argument-error'.
;;;

(define (print-error exception port)
  (render-error exception port))

(define (print-errors exception port)
  (define errors (if (topology-validation-failed? exception)
                     (topology-validation-failed-errors exception)
                     (list exception)))
  (for-each (lambda (error) (render-error error port)) errors)
  (define count (length errors))
  (format port "~a ~a.~%" count (if (= count 1) "error" "errors")))

;;;
;;; Argv dispatch.  'run' returns an exit code.
;;;

(define* (run args
              #:key (handle-help? #t)
                    (runtime #f)
                    (writable? #f)
                    (command-available? #f)
                    (input (current-input-port))
                    (output (current-output-port))
                    (error-port (current-error-port)))
  "Run the subcommand selected by ARGS, the full command line.  Return
@code{0} on success, @code{1} on @code{&partisan-error} and @code{2} on
@code{&argument-error}."
  (with-exception-handler
      (lambda (exception)
        (match exception
          ((? argument-error?)
           (print-error exception error-port)
           2)
          ((? partisan-error?)
           (print-errors exception error-port)
           1)
          (_
           (raise-exception exception))))
    (lambda ()
      (define argv (if (pair? args) (cdr args) '()))
      (define parsed (parse-arguments top-parser argv
                                      #:handle-help? handle-help?))
      ;; The first subcommand, in this order, whose arguments were parsed.
      (define subcommand
        (find (lambda (name) (arguments-ref parsed name))
              '(apply mount unmount plan validate explain image introspect)))
      (define (option name)
        (arguments-ref (arguments-ref parsed subcommand) name))
      (match subcommand
        ('explain
         (run-explain (option 'layout)
                      #:show-unset? (option 'show-unset)
                      #:output output
                      #:error-port error-port))
        (#f 0)))
    #:unwind? #t))

;;;
;;; Script entry point.
;;;

(define (main args)
  "Process entry point.  Calls @code{run} with the default keyword
arguments so @code{--help} prints help and exits."
  (exit (run args)))
