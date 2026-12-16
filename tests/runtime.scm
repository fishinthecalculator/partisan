;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests runtime)
  #:use-module (partisan runtime)
  #:use-module ((tests helpers runtime)
                #:select (call-with-mock-state))
  #:use-module (ice-9 format)
  #:use-module (ice-9 receive)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

(define (mock-states-isolated?)
  (define state-a (mock-state))
  (define state-b (mock-state))
  ((runtime-exec (mock-runtime state-a)) "a")
  ((runtime-exec (mock-runtime state-b)) "b")
  (and (equal? '(("a")) (mock-state-replay state-a))
       (equal? '(("b")) (mock-state-replay state-b))))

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
(use-modules (ice-9 format))
(define (display-char-times char count)
  (when (positive? count)
    (format (current-output-port) \"~~a\" char)
    (format (current-error-port) \"~~a\" char)
    (display-char-times char (- count 1))))
(display-char-times \"~a\" ~a)"
                               %payload %payload-repetitions)))

  ;; Return a string containing COUNT copies of UTF8-CHARACTER.
  (define (utf8-char-times utf8-character count)
    (string-concatenate (make-list count utf8-character)))

  (test-equal "short output"
    '(0 "OUT" "ERR")
    (receive result
        (local-capture "guile" "-c" "
(format (current-output-port) \"OUT\")
(format (current-error-port) \"ERR\")")
      result))

  (test-equal "non zero exit code is propagated"
    7
    (first
     (receive result
         (local-capture "guile" "-c" "(exit 7)")
       result)))

  (test-assert "1 MiB on each stream"
    (receive (exit stdout stderr)
        (apply local-capture chatty-cmd)
      (and (zero? exit)
           (= (string-utf8-length stdout) %payload-bytes)
           (= (string-utf8-length stderr) %payload-bytes)
           (string=? stdout (utf8-char-times %payload %payload-repetitions))
           (string=? stderr (utf8-char-times %payload %payload-repetitions)))))

  ;; Russian, apple (yabloko).
  (define %fruit "яблоко")

  ;; Process that writes the raw UTF-8 bytes of %fruit on stdout and
  ;; stderr.  The program text is ASCII, so it does not depend on how
  ;; command line arguments are encoded.
  (define raw-fruit-cmd
    (list "guile" "-c" (format #f "
(use-modules (ice-9 binary-ports) (rnrs bytevectors))
(put-bytevector (current-output-port) (u8-list->bytevector '~s))
(put-bytevector (current-error-port) (u8-list->bytevector '~s))"
                               (bytevector->u8-list (string->utf8 %fruit))
                               (bytevector->u8-list (string->utf8 %fruit)))))

  (test-equal "output is decoded as UTF-8 whatever the default port encoding"
    (list 0 %fruit %fruit)
    (with-fluids ((%default-port-encoding "ISO-8859-1"))
      (receive result
          (apply local-capture raw-fruit-cmd)
        result))))

(test-group "mock-runtime"
  (test-equal "records every command issued through exec, in invocation order"
    '(("mkfs.ext4" "/dev/sda1") ("mount" "/dev/sda1" "/mnt"))
    (call-with-mock-state
      (lambda (state)
        ((runtime-exec (mock-runtime state))
         "mkfs.ext4" "/dev/sda1")
        ((runtime-exec (mock-runtime state))
         "mount" "/dev/sda1" "/mnt")
        (mock-state-replay state))))

  (test-equal "records every command issued through capture, in invocation order"
    '(("blkid" "-o" "value" "-s" "UUID"))
    (call-with-mock-state
      (lambda (state)
        ((runtime-capture (mock-runtime state))
         "blkid" "-o" "value" "-s" "UUID")
        (mock-state-replay state))))

  (test-equal "exec-returns produces the exit code "
    1312
    ((runtime-exec
      (mock-runtime (mock-state)
                    #:exec-returns (lambda (command) 1312)))
     "anything"))

  (test-equal "capture-returns produces (exit stdout stderr)"
    '(1312 "OUT" "ERR")
    (receive result
        ((runtime-capture
          (mock-runtime (mock-state)
                        #:capture-returns
                        (lambda (command) (values 1312 "OUT" "ERR"))))
         "anything")
      result))

  (test-assert "two mock-states are mutually isolated"
    (mock-states-isolated?)))

(test-end "runtime")
