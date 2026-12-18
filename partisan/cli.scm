;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan cli)
  #:use-module (arguments)
  #:use-module (partisan errors)
  #:use-module (partisan cli explain)
  #:use-module (partisan load)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module ((partisan storage)
                #:select (%partisan-storage-path
                          %storage-registry
                          discover-storages))
  #:use-module ((partisan schema fields) #:select (%unset))
  #:use-module (partisan topology)
  #:use-module (partisan topology errors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:export (main
            run
            run-explain
            run-plan
            run-validate))

;;;
;;; The 'partisan' CLI.  Exceptions propagate unchanged to the process
;;; boundary.
;;;

;;;
;;; Parsers.
;;;

(define* (variant-choices registry #:optional (extra '()))
  (define names
    (map (cut format #f "~s" <>)
         (map symbol->string
              (append extra (map explain-variant-name registry)))))
  (match names
    ((name) name)
    (_ (string-append (string-join (drop-right names 1) ", ")
                      " or " (last names)))))

(define* (variant-name registry #:optional (extra '()))
  (define names (append extra (map explain-variant-name registry)))
  (lambda (value)
    (define name (string->symbol value))
    (if (memq name names)
        name
        (argument-error "invalid value ~s; expected one of: ~a" value
                        (string-join (map symbol->string names) ", ")))))

(define explain-parser
  (argument-parser
   #:program "parti explain"
   #:description "Show the storage tree LAYOUT describes."
   (positional (name 'layout) (metavar "LAYOUT")
               (help "layout file to show"))
   (flag (name 'all)
         (help "also show fields left at their default value"))
   (flag (name 'docs)
         (help "describe each field shown"))
   (option (name 'units) (metavar "STYLE") (default 'parted)
           (type (variant-name %unit-styles))
           (help (format #f "print sizes in STYLE: ~a"
                         (variant-choices %unit-styles))))
   (option (name 'format) (metavar "FORMAT") (default 'text)
           (type (variant-name %explain-formats))
           (help (format #f "write output in FORMAT: ~a"
                         (variant-choices %explain-formats))))
   (option (name 'charset) (metavar "CHARSET") (default 'auto)
           (type (variant-name %charsets '(auto)))
           (help (format #f "draw the tree with CHARSET: ~a"
                         (variant-choices %charsets '(auto)))))
   (flag (name 'no-color)
         (help "do not colorize output"))))

(define layout-positional
  (positional (name 'layout) (metavar "LAYOUT")
              (help "layout file")))

(define (root-option default)
  (option (name 'root) (metavar "DIRECTORY") (default default)
          (help "directory the layout's / lives under")))

(define plan-parser
  (argument-parser
   #:program "parti plan"
   #:description "Observe the devices of LAYOUT and print the steps \
'apply' would run to make them match it."
   layout-positional
   (root-option "/mnt")))

(define validate-parser
  (argument-parser
   #:program "parti validate"
   #:description "Load LAYOUT and check its nodes and invariants."
   layout-positional))

(define top-parser
  (argument-parser
   #:program "parti"
   #:description "Declarative layout DSL for Guile."
   (subcommand (name 'plan) (parser plan-parser)
               (help "print the commands apply would run"))
   (subcommand (name 'validate) (parser validate-parser)
               (help "check LAYOUT without touching any device"))
   (subcommand (name 'explain) (parser explain-parser)
               (help "show the storage tree LAYOUT describes"))))

;;;
;;; Subcommand body.
;;;

;;;
;;; The 'explain' subcommand.  Validate first so unresolvable selectors
;;; fail before pretty-printing.  The terminal heuristics below follow
;;; https://clig.dev/#output and https://no-color.org/.
;;;

(define (non-empty-environment-variable name)
  (match (getenv name)
    ((or #f "") #f)
    (value value)))

(define (color-output? port no-color?)
  (and (not no-color?)
       (not (non-empty-environment-variable "NO_COLOR"))
       (not (equal? (getenv "TERM") "dumb"))
       (isatty? port)))

;; Return the caller's locale: the one scripts/parti saved before forcing
;; C.UTF-8, otherwise the first set locale variable, as setlocale(3) reads
;; them.
(define (caller-locale)
  (or (getenv "PARTISAN_CALLER_LOCALE")
      (and=> (find non-empty-environment-variable
                   '("LC_ALL" "LC_CTYPE" "LANG"))
             getenv)
      ""))

(define (locale-charset)
  (define locale (caller-locale))
  (if (or (string-contains-ci locale "utf-8")
          (string-contains-ci locale "utf8"))
      'utf8
      'ascii))

(define (resolve-charset name)
  (match name
    ('auto (locale-charset))
    (_ name)))

;; Text width: COLUMNS when set, capped at 120 columns.
(define (output-width)
  (define columns (and=> (non-empty-environment-variable "COLUMNS")
                         string->number))
  (min 120 (if (and columns (exact-integer? columns) (positive? columns))
               columns
               80)))

(define* (run-explain layout-file
                      #:key (all? #f)
                            (docs? #f)
                            (units 'parted)
                            (output-format 'text)
                            (charset 'auto)
                            (no-color? #f)
                            (output (current-output-port))
                            (error-port (current-error-port)))
  "Load and validate LAYOUT-FILE, then describe it on OUTPUT with
@code{explain-layout}.  UNITS, OUTPUT-FORMAT and CHARSET name variants;
CHARSET may also be @code{auto}, which follows the caller's locale.
Color only when OUTPUT is a terminal, NO-COLOR? is false, @env{NO_COLOR} is
unset and @env{TERM} is not @code{dumb}.  Return @code{0}."
  (define layout (load-layout layout-file))
  (validate-layout layout)
  (explain-layout layout output
                  #:all? all?
                  #:docs? docs?
                  #:units units
                  #:output-format output-format
                  #:charset (resolve-charset charset)
                  #:color? (color-output? output no-color?)
                  #:width (output-width))
  0)

;;;
;;; The 'validate' subcommand.
;;;

(define* (run-validate layout-file
                       #:key (output (current-output-port)))
  "Load and validate LAYOUT-FILE, then print @samp{LAYOUT-FILE: OK} on
OUTPUT.  Return @code{0}."
  (validate-layout (load-layout layout-file))
  (format output "~a: OK~%" layout-file)
  0)

(define* (run-plan layout-file
                   #:key (root "/mnt")
                         (runtime #f)
                         (output (current-output-port)))
  "Load and validate LAYOUT-FILE, observe its devices through RUNTIME, by
default this machine, and print on OUTPUT the steps 'apply' would run to
make them match it.  Return @code{0}."
  (define layout (load-layout layout-file))
  (validate-layout layout)
  (display-plan (plan-layout layout
                             (or runtime (local-runtime #:root-mount root)))
                output)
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
              '(plan validate explain)))
      (define (option name)
        (arguments-ref (arguments-ref parsed subcommand) name))
      ;; Discover the storage types once for the whole subcommand.
      (parameterize ((%storage-registry
                      (discover-storages (%partisan-storage-path))))
        (match subcommand
          ('plan
           (run-plan (option 'layout)
                     #:root (option 'root)
                     #:runtime runtime
                     #:output output))
          ('validate
           (run-validate (option 'layout) #:output output))
          ('explain
           (run-explain (option 'layout)
                        #:all? (option 'all)
                        #:docs? (option 'docs)
                        #:units (option 'units)
                        #:output-format (option 'format)
                        #:charset (option 'charset)
                        #:no-color? (option 'no-color)
                        #:output output
                        #:error-port error-port))
          (#f 0))))
    #:unwind? #t))

;;;
;;; Script entry point.
;;;

(define (main args)
  "Process entry point.  Calls @code{run} with the default keyword
arguments so @code{--help} prints help and exits."
  (exit (run args)))
