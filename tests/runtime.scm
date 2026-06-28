;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests runtime)
  #:use-module (partisan runtime)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

(test-begin "runtime")

(test-group "local-capture"
  (define local-capture (@@ (partisan runtime) local-capture))
  ;; Pipe capacity is 65 536 B, on a system with 4 KiB pages (see pipe(7)).
  ;; This is 1 MiB so neither stream can be fully held in the kernel buffer.
  (define %payload "🐒") ;4 bytes
  (define %payload-bytes (* 1024 1024))
  (define %payload-repetitions (/ %payload-bytes (string-utf8-length %payload)))

  ;; Process that emits %payload-bytes of '🐒' on stdout and
  ;; %payload-bytes of '🐒' on stderr concurrently.
  (define chatty-cmd
    (list "guile" "-c" (format #f "
  (define (display-char-times char count)
    \"Display COUNT copies of CHAR on stdout and stderr.\"
    (let loop ((i 0))
       (when (< i count)
         (display char (current-output-port))
         (display char (current-error-port))
         (loop (+ i 1)))))
(display-char-times \"~a\" ~a)"
                               %payload %payload-repetitions)))

  (define (utf8-char-times utf8-character count)
    "Return a string containing COUNT copies of UTF8-CHARACTER."
    (let loop ((i 0)
               (acc '()))
      (if (< i count)
          (loop (+ i 1) (cons utf8-character acc))
          (apply string-append acc))))

  (test-equal "short output"
    '(0 "OUT" "ERR")
    (call-with-values
        (lambda ()
          (local-capture "guile" "-c" "
(display \"OUT\" (current-output-port))
(display \"ERR\" (current-error-port))"))
      list))

  (test-equal "non zero exit code is propagated"
    7
    (first
     (call-with-values
         (lambda ()
           (local-capture "guile" "-c" "(exit 7)"))
       list)))

  (test-assert "1 MiB on each stream"
    (call-with-values
        (lambda () (apply local-capture chatty-cmd))
      (lambda (exit stdout stderr)
        (and (zero? exit)
             (= (string-utf8-length stdout) %payload-bytes)
             (= (string-utf8-length stderr) %payload-bytes)
             (string=? stdout (utf8-char-times %payload %payload-repetitions))
             (string=? stderr (utf8-char-times %payload %payload-repetitions)))))))

(test-group "mock-runtime"
  (test-equal "records every command issued through exec, in invocation order"
    '(("mkfs.ext4" "/dev/sda1") ("mount" "/dev/sda1" "/mnt"))
    (let ((state (mock-state)))
      ((runtime-exec (mock-runtime state))
       "mkfs.ext4" "/dev/sda1")
      ((runtime-exec (mock-runtime state))
       "mount" "/dev/sda1" "/mnt")
      (mock-state-replay state)))

  (test-equal "records every command issued through capture, in invocation order"
    '(("blkid" "-o" "value" "-s" "UUID"))
    (let ((state (mock-state)))
      ((runtime-capture (mock-runtime state))
       "blkid" "-o" "value" "-s" "UUID")
      (mock-state-replay state)))

  (test-equal "exec-returns produces the exit code "
    1312
    ((runtime-exec
      (mock-runtime (mock-state)
                    #:exec-returns (lambda (command) 1312)))
     "anything"))

  (test-equal "capture-returns produces (exit stdout stderr)"
    '(1312 "OUT" "ERR")
    (call-with-values
        (lambda ()
          ((runtime-capture
            (mock-runtime (mock-state)
                          #:capture-returns
                          (lambda (command) (values 1312 "OUT" "ERR"))))
           "anything"))
      list))

  (test-assert "two mock-states are mutually isolated"
    (let ((state-a (mock-state))
          (state-b (mock-state)))
      ((runtime-exec (mock-runtime state-a)) "a")
      ((runtime-exec (mock-runtime state-b)) "b")
      (and (equal? '(("a")) (mock-state-replay state-a))
           (equal? '(("b")) (mock-state-replay state-b))))))

(test-end "runtime")
