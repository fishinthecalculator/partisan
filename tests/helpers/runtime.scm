;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers runtime)
  #:use-module (partisan runtime)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (call-with-mock-state
            capture-yields
            destroy-mock
            blkid-of
            called?
            any-call-prefixed?
            mount-targets))

(define (call-with-mock-state proc)
  "Call PROC with a fresh mock state."
  (proc (mock-state)))

(define (capture-yields stdout)
  "Return a capture procedure that exits zero and prints STDOUT."
  (lambda (_) (values 0 stdout "")))

(define* (destroy-mock state #:key (capture-returns (capture-yields ""))
                       (force? #f) (root-mount "/mnt"))
  "Return a mock runtime recording into STATE that allows destructive
operations."
  (runtime
   (inherit (mock-runtime state #:capture-returns capture-returns))
   (root-mount root-mount)
   (destroy? #t)
   (force? force?)))

(define (blkid-of device)
  "Return the blkid command that probes DEVICE."
  (list "blkid" "-o" "export" device))

(define (called? state command)
  "Return #t when COMMAND appears among STATE's recorded calls."
  (and (member command (mock-state-replay state)) #t))

(define (any-call-prefixed? state head)
  "Return #t when any recorded call in STATE starts with the string HEAD."
  (and (find (lambda (call) (and (pair? call) (string=? (car call) head)))
             (mock-state-replay state))
       #t))

(define (mount-targets replay)
  "Return the targets of the mount and umount calls in REPLAY, in order."
  (filter-map (lambda (call)
                (match call
                  (((or "mount" "umount") arguments ...)
                   (last arguments))
                  (_ #f)))
              replay))
