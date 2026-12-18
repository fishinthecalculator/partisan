;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Run partisan in the guest of a system test.  The marionette's own REPL
;;; has no access to partisan's modules, so these procedures start a new
;;; guile process of the guest with the system profile on its load path.
;;;
;;; The tests import this module into their gexps with
;;; 'with-imported-modules', as gnu/tests/containers.scm does with
;;; (gnu build oci-containers), so it has no dependency on Guix.

(define-module (partisan tests marionette)
  #:use-module (gnu build marionette)
  #:export (%guest-profile
            guest-guile
            make-guest-check))

;; The profile of the guest that holds partisan and its Guile libraries.
(define %guest-profile "/run/current-system/profile")

(define* (guest-guile marionette expression #:key (load-path '()))
  "Return #t when EXPRESSION, run by a new guile process of the guest of
MARIONETTE, exits with status 0.  The load path of that process is the
Guile directory of %GUEST-PROFILE followed by the directories of
LOAD-PATH."
  (define guile-load-path
    (string-join (cons (string-append %guest-profile "/share/guile/site/3.0")
                       load-path)
                 ":"))
  (marionette-eval
   `(let ((profile ,%guest-profile))
      ;; #f when the guest guile was killed by a signal.
      (eqv?
       0
       (status:exit-val
        (system* "env"
                 (string-append "PATH=" profile "/bin:" profile "/sbin")
                 ,(string-append "GUILE_LOAD_PATH=" guile-load-path)
                 (string-append "GUILE_LOAD_COMPILED_PATH="
                                profile "/lib/guile/3.0/site-ccache")
                 (string-append profile "/bin/guile")
                 "--no-auto-compile" "-c"
                 ,(format #f "~s" expression)))))
   marionette))

(define* (make-guest-check marionette prelude
                           #:key (load-path '()) (show-log? #f))
  "Return a procedure that returns #t when each of its arguments, an
expression, returns true when run in order after PRELUDE by a new guile
process of the guest of MARIONETTE, as 'guest-guile' runs it with
LOAD-PATH.  Each expression is logged with its value, or the exception it
raised, to /tmp/guest-check.log, which the procedure displays when one
fails, or always when SHOW-LOG? is true."
  (lambda body
    (define ok?
      (guest-guile
       marionette
       `(begin
          (use-modules (ice-9 match) (ice-9 popen) (ice-9 pretty-print))
          ,@prelude
          (define (check expression thunk)
            (define value
              (with-exception-handler
                  (lambda (exception) (list 'raised exception))
                thunk
                #:unwind? #t))
            (define port (open-file "/tmp/guest-check.log" "a"))
            (set-port-encoding! port "UTF-8")
            (pretty-print (list expression '=> value) port)
            (close-port port)
            (match value
              (('raised _) #f)
              (_ value)))
          (exit (if (and ,@(map (lambda (expression)
                                  `(check ',expression
                                          (lambda () ,expression)))
                                body))
                    0 1)))
       #:load-path load-path))
    (when (or show-log? (not ok?))
      (display
       (marionette-eval
        '(begin
           (use-modules (ice-9 textual-ports))
           (if (file-exists? "/tmp/guest-check.log")
               (call-with-input-file "/tmp/guest-check.log"
                 get-string-all #:encoding "UTF-8")
               "the guest guile logged nothing\n"))
        marionette)))
    (marionette-eval '(when (file-exists? "/tmp/guest-check.log")
                        (delete-file "/tmp/guest-check.log"))
                     marionette)
    ok?))
