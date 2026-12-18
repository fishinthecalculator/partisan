;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests load)
  #:use-module (partisan errors)
  #:use-module (partisan load)
  #:use-module (partisan topology)
  #:use-module (partisan types disk)
  #:use-module ((tests helpers files)
                #:select (write-temp-file))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-64))

;;; Tests for the (partisan load) sandbox: layout files need no
;;; 'use-modules' and reach only the DSL constructors and pure Scheme.

(test-begin "load")

(test-group "load-layout — no use-modules preamble needed"
  (define good-file
    (write-temp-file
     "(layout
  (version 0)
  (disks
   (list
    (disk
     (name \"main\")
     (device \"/dev/sda\")
     (content (gpt (name \"gpt\") (device \"/dev/sda\")))))))
"
     "good"))

  (test-assert "a preamble-free layout file loads to a <layout> value"
    (layout? (load-layout good-file)))

  (test-eq "call-with-layout returns the thunk's value on success"
    'success
    (call-with-layout good-file (lambda () 'success)))

  (delete-file good-file))

(test-group "load-layout — field-type-violation carries source and field"
  (define bad-file
    ;; 'version' is %integer; a string is rejected by the per-field
    ;; sanitiser, which attaches the source location and the field name.
    (write-temp-file "(layout (version \"not-an-integer\"))\n" "bad"))

  (define rendered
    (call-with-output-string
      (lambda (port)
        (call-with-layout bad-file
                          (lambda () #f)
                          #:error-port port))))

  (test-assert "handler renders a non-empty error message"
    (and (string? rendered)
         (> (string-length rendered) 0)))

  (test-assert "error message names the offending field"
    (string-contains rendered "field 'version'"))

  (test-assert "error message references the layout file"
    (string-contains rendered bad-file))

  (delete-file bad-file))

(test-group "load-layout — non-Latin file names and values"
  (define fruit-file
    (write-temp-file
     "(layout
  (disks
   (list
    (disk
     (name \"苹果\")                    ; Chinese, apple (pingguo)
     (device \"/dev/sda\")
     (content (gpt (name \"яблоко\")    ; Russian, apple (yabloko)
                   (device \"/dev/sda\")))))))
"
     "تفاح"))                           ; Arabic, apple (tuffah)

  (define bad-fruit-file
    (write-temp-file "(layout (version \"ვაშლი\"))\n" ; Georgian, apple (vashli)
                     "マンゴー-bad"))                 ; Japanese, mango (mangoo)

  (define rendered
    (call-with-output-string
      (lambda (port)
        (call-with-layout bad-fruit-file
                          (lambda () #f)
                          #:error-port port))))

  (test-equal "non-Latin names survive loading"
    '("苹果")
    (map disk-name (layout-disks (load-layout fruit-file))))

  (test-assert "the error message references a non-Latin layout file"
    (string-contains rendered bad-fruit-file))

  (delete-file fruit-file)
  (delete-file bad-fruit-file))

(test-group "load-layout — the sandbox rejects impure access"
  (define escaping-file
    ;; 'use-modules' is not among the injected bindings, so the sandbox
    ;; cannot import (ice-9 popen) to shell out.  The load fails and
    ;; call-with-layout returns #f.
    (write-temp-file
     "(use-modules (ice-9 popen))
(open-pipe* OPEN_READ \"/bin/sh\" \"-c\" \"echo pwned\")
"
     "escape"))

  (test-eq "a file that tries to (use-modules …) fails to load"
    #f
    (call-with-layout escaping-file
                      (lambda () 'unexpected-success)
                      #:error-port (open-output-string)))

  (delete-file escaping-file))

;;; Found by tests/properties.scm: these files crashed 'parti' with a
;;; backtrace instead of an error message.
(define (load-exception source suffix)
  (define file (write-temp-file source suffix))
  (define exception
    (guard (exception (#t exception))
      (load-layout file)
      #f))
  (delete-file file)
  exception)

(test-group "load-layout, evaluation failures are partisan errors"
  (test-assert "a misspelled constructor raises &layout-evaluation-failed"
    (layout-evaluation-failed?
     (load-exception "(lay0ut (disks (list)))\n" "misspelled-layout")))

  (test-assert "a misspelled field raises &layout-evaluation-failed"
    (layout-evaluation-failed?
     (load-exception "(layout (diskz (list)))\n" "misspelled-field")))

  (test-assert "a file evaluating to a number raises &not-a-layout"
    (not-a-layout? (load-exception "42\n" "number")))

  (test-assert "a missing file raises &layout-evaluation-failed"
    (layout-evaluation-failed?
     (guard (exception (#t exception))
       (load-layout "/nonexistent/partisan-layout.scm")
       #f))))

(test-end "load")
