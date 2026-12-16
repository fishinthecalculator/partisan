;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers files)
  #:use-module (ice-9 format)
  #:export (%data-dir
            %fixture-storage-path
            write-temp-file
            write-layout-file
            with-temp-layout))

;; 'abs_top_srcdir' comes from AM_TESTS_ENVIRONMENT, so this also works
;; under 'make distcheck'.
(define %source-dir
  (or (getenv "abs_top_srcdir") "."))

(define %data-dir
  (string-append %source-dir "/tests/data"))

(define %fixture-storage-path
  (list (string-append %source-dir "/tests/fixtures")))

;; The process ID keeps test files run in parallel from sharing a name.
(define (temp-file-name suffix)
  (string-append (or (getenv "TMPDIR") "/tmp")
                 "/partisan-test-" (number->string (getpid)) "-" suffix ".scm"))

(define (write-temp-file contents suffix)
  "Write the string CONTENTS to a temporary file whose name ends in SUFFIX
and return its name."
  (define path (temp-file-name suffix))
  (call-with-output-file path
    (lambda (port) (format port "~a" contents))
    #:encoding "UTF-8")
  path)

(define (write-layout-file body suffix)
  "Write the datum BODY to a temporary file whose name ends in SUFFIX and
return its name."
  (write-temp-file (format #f "~s~%" body) suffix))

(define (with-temp-layout body suffix proc)
  "Call PROC with the name of a temporary file holding BODY, deleting the
file afterwards."
  (define path (write-layout-file body suffix))
  (dynamic-wind
    (const #t)
    (lambda () (proc path))
    (lambda () (when (file-exists? path) (delete-file path)))))
