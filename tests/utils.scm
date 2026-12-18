;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests utils)
  #:use-module (partisan utils)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-64))

;;; 'remove-file*' treats a missing file as success, like 'rm -f'.

(define %dir (or (getenv "TMPDIR") "/tmp"))

(define (temp-name suffix)
  (string-append %dir "/partisan-utils-test-" suffix))

(define (call-with-temp-file content suffix proc)
  (define path (temp-name suffix))
  (call-with-output-file path
    (lambda (port) (format port "~a" content))
    #:encoding "UTF-8")
  (dynamic-wind
    (const #t)
    (lambda () (proc path))
    (lambda () (when (file-exists? path) (delete-file path)))))

(define* (existing-file-removed? #:optional (suffix "remove"))
  (define path (temp-name suffix))
  (call-with-output-file path
    (lambda (port) (format port "x"))
    #:encoding "UTF-8")
  (remove-file* path)
  (not (file-exists? path)))

(test-begin "utils")

(test-group "read-file"
  (test-equal "returns the whole contents of an existing file"
    "line one\nline two\n"
    (call-with-temp-file "line one\nline two\n" "read"
      (lambda (path) (read-file path))))

  (test-equal "an empty file reads as the empty string"
    ""
    (call-with-temp-file "" "empty"
      (lambda (path) (read-file path))))

  (test-equal "non-Latin contents and file name read back unchanged"
    "яблоко\nマンゴー\n"           ; Russian, apple (yabloko); Japanese, mango (mangoo)
    (call-with-temp-file "яблоко\nマンゴー\n"
                         "苹果"     ; Chinese, apple (pingguo)
      (lambda (path) (read-file path))))

  (test-assert "a missing file reads as #f"
    (not (read-file (temp-name "does-not-exist")))))

(test-group "remove-file*"
  (test-assert "removes an existing file"
    (existing-file-removed?))

  (test-assert "removes a file with a non-Latin name"
    (existing-file-removed? "ვაშლი"))          ; Georgian, apple (vashli)

  (test-assert "a missing file is not an error"
    (begin
      (remove-file* (temp-name "already-gone"))
      #t)))

(test-end "utils")
