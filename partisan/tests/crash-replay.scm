;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Boot a marionette VM, apply a layout to a blank disk through the
;;; dm-log-writes target, which logs every write once it reached stable
;;; storage, then rebuild the disk as a power loss could have left it at
;;; each flush and at points in between, and check that planning against
;;; it destroys nothing and that applying converges.
;;;
;;; This is the counterpart of the simulation property "after a crash anywhere,
;;; the next plan destroys nothing and converges" in tests/simulation.scm,
;;; like CrashMonkey (OSDI '18):
;;;   <https://www.usenix.org/conference/osdi18/presentation/mohan>
;;;
;;; Partitions can't be made on a device-mapper device, so the layout goes
;;; on a loop device backed by the dm-log-writes device, itself on a loop
;;; device backed by a blank file.
;;;
;;;   TESTS=crash-replay guix build -L . -L .guix/modules -m etc/manifests/system-tests.scm

(define-module (partisan tests crash-replay)
  #:use-module (gnu packages disk)
  #:use-module (gnu packages linux)
  #:use-module (gnu services)
  #:use-module (gnu system)
  #:use-module (gnu system vm)
  #:use-module (gnu tests)
  #:use-module (guix gexp)
  #:use-module (guix-partisan)
  #:export (%crash-replay-os
            %test-crash-replay))

;; partisan/tests/log-writes.scm, which the guest guile loads from
;; /etc/partisan-log-writes.  It is not part of the partisan package.
(define %log-writes-module
  (file-union "partisan-log-writes"
              `(("share/guile/site/3.0/partisan/tests/log-writes.scm"
                 ,(local-file "log-writes.scm")))))

(define %crash-replay-os
  (operating-system
    (inherit
     (simple-operating-system
      (simple-service 'partisan-log-writes etc-service-type
                      `(("partisan-log-writes" ,%log-writes-module)))))
    (packages (cons* partisan.git dosfstools lvm2 %base-packages))))

(define (run-crash-replay-test)
  (define os
    (marionette-operating-system
     %crash-replay-os
     #:imported-modules '((gnu services herd))))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 1024)
     (disk-image-size (* 1024 (expt 2 20)))))

  (define test
    (with-imported-modules '((gnu build marionette)
                             (partisan tests marionette))
      #~(begin
          (use-modules (srfi srfi-64)
                       (gnu build marionette)
                       (partisan tests marionette))

          (define marionette
            (make-marionette (list #$vm)))

          (define %path
            (string-append %guest-profile "/bin:" %guest-profile "/sbin"))

          ;; The definitions every guest expression starts with.
          (define prelude
            '((use-modules (ice-9 match)
                           (ice-9 popen)
                           (ice-9 pretty-print)
                           (ice-9 textual-ports)
                           ((srfi srfi-1) #:select (any delete-duplicates filter-map))
                           (partisan plan)
                           (partisan runtime)
                           (partisan topology)
                           (partisan types disk)
                           (partisan types gpt)
                           (partisan types partition)
                           (partisan types filesystem)
                           (partisan types swap)
                           (partisan tests log-writes))
              ;; 256 MiB, in 512-byte sectors.
              (define %disk-sectors 524288)
              (define (command-output . command)
                (define port (apply open-pipe* OPEN_READ command))
                (set-port-encoding! port "UTF-8")
                (define text (string-trim-right (get-string-all port)))
                (close-pipe port)
                text)
              (define (attach file)
                (define loop (command-output "losetup" "-P" "-f" "--show"
                                             file))
                (system* "udevadm" "settle")
                loop)
              (define (detach loop)
                (system* "udevadm" "settle")
                (system* "losetup" "-d" loop))

              ;; The layout on the disk LOOP: an ESP, an ext4 root and
              ;; swap.
              (define (crash-layout loop)
                (define (part n) (string-append loop "p" (number->string n)))
                (layout
                 (disks
                  (list
                   (disk
                    (name "crash")
                    (device loop)
                    (content
                     (gpt
                      (name "crash-gpt")
                      (device loop)
                      (partitions
                       (list
                        (partition
                         (name "esp") (number 1)
                         (start-sector 2048) (end-sector 22527)
                         (filesystem-type-name "fat32")
                         (flags '(esp boot))
                         (content
                          (filesystem (name "esp-fs") (device (part 1))
                                      (format 'vfat))))
                        (partition
                         (name "root") (number 2)
                         (start-sector 22528) (end-sector 479231)
                         (filesystem-type-name "ext4")
                         (content
                          (filesystem (name "root-fs") (device (part 2))
                                      (format 'ext4))))
                        (partition
                         (name "swap") (number 3)
                         (start-sector 479232) (end-sector 520191)
                         (filesystem-type-name "linux-swap(v1)")
                         (content
                          (swap (name "swap-area")
                                (device (part 3))))))))))))))

              (define (crash-state-failure sector-size entries count)
                (define image "/tmp/crash-state.img")
                (call-with-output-file image (const #t))
                (truncate-file image (* 512 %disk-sectors))
                (replay-log-writes "/tmp/crash-log.img" sector-size
                                   (list-head entries count) image)
                (define loop (attach image))
                (define the-layout (crash-layout loop))
                (define failure
                  (with-exception-handler
                      (lambda (exception)
                        (list count 'raised
                              (call-with-output-string
                                (lambda (port)
                                  (print-exception
                                   port #f (exception-kind exception)
                                   (exception-args exception))))))
                    (lambda ()
                      (define steps
                        (plan-layout the-layout (local-runtime)))
                      (match (destructive-steps steps)
                        (()
                         (apply-plan steps (local-runtime))
                         (match (plan-layout the-layout (local-runtime))
                           (() #f)
                           (again (list count 'diverges
                                        (map step-summary again)))))
                        (destructive
                         (list count 'destroys
                               (map step-summary destructive)))))
                    #:unwind? #t))
                (detach loop)
                (delete-file image)
                failure)
              ;; Keep at most LIMIT of POINTS, evenly spread, with the
              ;; first and the last.
              (define (thin points limit)
                (define total (length points))
                (if (<= total limit)
                    points
                    (delete-duplicates
                     (map (lambda (k)
                            (list-ref points
                                      (quotient (* k (- total 1))
                                                (- limit 1))))
                          (iota limit)))))))

          (define guest-check
            (make-guest-check marionette prelude
                              #:load-path
                              '("/etc/partisan-log-writes/share/guile/site/3.0")
                              #:show-log? #t))

          (test-runner-current (system-test-runner #$output))
          (test-begin "crash-replay")

          (test-assert "the dm-log-writes device stacks on two loop devices"
            (marionette-eval
             `(begin
                (use-modules (ice-9 popen) (ice-9 textual-ports))
                (setenv "PATH" ,%path)
                (setenv "LINUX_MODULE_DIRECTORY"
                        "/run/booted-system/kernel/lib/modules")
                (define (output . command)
                  (define port (apply open-pipe* OPEN_READ command))
                  (define text (string-trim-right (get-string-all port)))
                  (close-pipe port)
                  text)
                (system* "modprobe" "dm-log-writes")
                (system* "truncate" "-s" "256M" "/tmp/crash-base.img")
                (system* "truncate" "-s" "1G" "/tmp/crash-log.img")
                (define base (output "losetup" "-f" "--show"
                                     "/tmp/crash-base.img"))
                (define log (output "losetup" "-f" "--show"
                                    "/tmp/crash-log.img"))
                (call-with-output-file "/tmp/crash-loops"
                  (lambda (port) (write (list base log) port)))
                ;; The system has no udev rules for device-mapper, so
                ;; dmsetup must not wait for udev, and the device is used
                ;; through its kernel name, which devtmpfs creates.
                (and (zero? (system* "dmsetup" "--noudevsync" "create"
                                     "partisan-log" "--table"
                                     (string-append "0 524288 log-writes "
                                                    base " " log)))
                     (let ((device
                            (string-append
                             "/dev/"
                             (output "dmsetup" "info" "-c" "--noheadings"
                                     "-o" "blkdevname" "partisan-log"))))
                       (call-with-output-file "/tmp/crash-device"
                         (lambda (port) (write device port)))
                       (file-exists? device))))
             marionette))

          (test-assert "the layout applies through the logging device"
            (guest-check
             '(begin
                (define loop
                  (attach (call-with-input-file "/tmp/crash-device" read)))
                (define the-layout (crash-layout loop))
                (apply-plan (plan-layout the-layout (local-runtime))
                            (local-runtime))
                (define again (plan-layout the-layout (local-runtime)))
                (system* "sync")
                (detach loop)
                (null? again))))

          ;; Removing the target writes the final mark and the number of
          ;; entries to the super block of the log.
          (test-assert "the log is complete once the device is removed"
            (guest-check
             '(begin
                (define (remove attempts)
                  (or (zero? (system* "dmsetup" "--noudevsync" "remove"
                                       "partisan-log"))
                      (and (> attempts 0)
                           (begin (sleep 1) (remove (- attempts 1))))))
                (define loops
                  (call-with-input-file "/tmp/crash-loops" read))
                (define removed? (remove 10))
                (for-each detach loops)
                (and removed?
                     (call-with-values
                         (lambda () (read-log-writes "/tmp/crash-log.img"))
                       (lambda (sector-size entries)
                         (and (= 512 sector-size)
                              (equal? "dm-log-writes-end"
                                      (log-entry-mark
                                       (car (last-pair entries)))))))))))

          ;; The failures, written to /tmp/crash-failures, show in the
          ;; log of the check.
          (test-assert "no crash state leads to a destructive or diverging plan"
            (guest-check
             '(call-with-values
                  (lambda () (read-log-writes "/tmp/crash-log.img"))
                (lambda (sector-size entries)
                  (define points (thin (crash-points entries) 48))
                  (define failures
                    (filter-map (lambda (count)
                                  (crash-state-failure sector-size entries
                                                       count))
                                points))
                  (call-with-output-file "/tmp/crash-failures"
                    (lambda (port) (write failures port)))
                  (list (length entries) 'entries points 'points
                        failures)))
             '(null? (call-with-input-file "/tmp/crash-failures" read))))

          (test-end))))

  (gexp->derivation "crash-replay-test" test))

(define %test-crash-replay
  (system-test
   (name "crash-replay")
   (description "Apply a layout to a blank disk through dm-log-writes, then
rebuild the disk at every flush the log recorded and at points in between,
and check that planning against each state destroys nothing and that
applying converges.")
   (value (run-crash-replay-test))))
