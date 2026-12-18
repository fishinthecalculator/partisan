;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Boot a marionette VM and commit partition tables to a loopback device
;;; through the local runtime.  Adapted from sops-guix's
;;; tests.
;;;
;;;   TESTS=parted guix build -L . -L .guix/modules -m etc/manifests/system-tests.scm

(define-module (partisan tests parted)
  #:use-module (gnu system)
  #:use-module (gnu system vm)
  #:use-module (gnu tests)
  #:use-module (guix gexp)
  #:use-module (guix-partisan)
  #:export (%parted-os
            %test-parted))

(define %parted-os
  (operating-system
    (inherit (simple-operating-system))
    (packages (cons partisan.git %base-packages))))

(define (run-parted-test)
  (define os
    (marionette-operating-system
     %parted-os
     #:imported-modules '((gnu services herd))))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 512)
     (disk-image-size (* 256 (expt 2 20)))))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (srfi srfi-64)
                       (gnu build marionette)
                       (ice-9 format))

          (define marionette
            (make-marionette (list #$vm)))

          ;; Return #t when EXPRESSION, run by a new guile process of the
          ;; guest whose load paths point at the system profile, exits
          ;; with status 0.  The marionette's own REPL has no access to
          ;; partisan's modules.
          (define (guest-guile expression)
            (marionette-eval
             `(let ((profile "/run/current-system/profile"))
                ;; #f when the guest guile was killed by a signal.
                (eqv?
                 0
                 (status:exit-val
                  (system* "env"
                           (string-append "PATH=" profile "/bin:"
                                          profile "/sbin")
                           (string-append "GUILE_LOAD_PATH=" profile
                                          "/share/guile/site/3.0")
                           (string-append "GUILE_LOAD_COMPILED_PATH="
                                          profile "/lib/guile/3.0/site-ccache")
                           (string-append profile "/bin/guile")
                           "--no-auto-compile" "-c"
                           ,(format #f "~s" expression)))))
             marionette))

          (define prelude
            '((use-modules (ice-9 exceptions)
                           (ice-9 match)
                           (ice-9 textual-ports)
                           (partisan parted)
                           (partisan parted errors)
                           (partisan plan)
                           (partisan runtime)
                           (partisan topology)
                           (partisan types disk)
                           (partisan types gpt)
                           (partisan types partition))
              (define loop-path
                (call-with-input-file "/tmp/loop-path" get-string-all
                  #:encoding "UTF-8"))
              (define (part-path n)
                (string-append loop-path "p" (number->string n)))
              (define (commit edits)
                ((runtime-commit-partition-table (local-runtime))
                 loop-path edits)
                #t)
              (define (partition-names)
                (map observed-partition-name
                     (table-observation-partitions
                      (read-partition-table loop-path))))))

          ;; Return #t when every expression of BODY, run in order after
          ;; PRELUDE by a guest guile, returns true.  Each expression is
          ;; logged with its value, or the exception it raised, to
          ;; /tmp/guest-check.log, which is printed when one fails.
          (define (guest-check . body)
            (define ok?
              (guest-guile
               `(begin
                  (use-modules (ice-9 popen) (ice-9 pretty-print))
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
                            0 1)))))
            (unless ok?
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
            ok?)

          (test-runner-current (system-test-runner #$output))
          (test-begin "parted")

          (test-assert "loopback test device attaches"
            (marionette-eval
             '(begin
                (use-modules (ice-9 format)
                             (ice-9 popen)
                             (ice-9 textual-ports))
                (setenv "PATH"
                        (string-append
                         "/run/current-system/profile/bin:"
                         "/run/current-system/profile/sbin"))
                (system* "truncate" "-s" "64M" "/tmp/disk.img")
                (define port
                  (open-input-pipe "losetup -P -f --show /tmp/disk.img"))
                (set-port-encoding! port "UTF-8")
                (define path
                  (string-trim-right (get-string-all port)))
                (close-port port)
                (call-with-output-file "/tmp/loop-path"
                  (lambda (output) (format output "~a" path))
                  #:encoding "UTF-8")
                (and (string-prefix? "/dev/loop" path)
                     (file-exists? path)))
             marionette))

          (test-assert "one commit creates a two-partition GPT with pending names"
            (guest-check
             '(commit
               (list '(label)
                     `(add ,(partition-spec
                             (number 1)
                             (name "esp")
                             (start-sector 2048)
                             (end-sector 22527)
                             (filesystem-type-name "fat32")
                             (flags '(esp boot))))
                     `(add ,(partition-spec
                             (number 2)
                             (name "root")
                             (start-sector 22528)
                             (end-sector 65535)
                             (filesystem-type-name "ext4")))))
             '(equal? (list (pending-partition-name 1)
                            (pending-partition-name 2))
                      (partition-names))))

          (test-assert "the partition device nodes exist after the commit"
            (guest-check
             '(and (file-exists? (part-path 1))
                   (file-exists? (part-path 2)))))

          (test-assert "a second commit gives the declared names"
            (guest-check
             '(commit '((set-name 1 "esp") (set-name 2 "root")))
             '(equal? '("esp" "root") (partition-names))))

          (test-assert "deleting a partition removes its device node"
            (guest-check
             '(commit '((delete 2)))
             '(equal? '("esp") (partition-names))
             '(not (file-exists? (part-path 2)))))

          ;;
          ;; A disk with 4096-byte logical sectors.
          ;;
          (test-assert "a 4096-byte sector loopback device attaches"
            (marionette-eval
             '(begin
                (use-modules (ice-9 format)
                             (ice-9 popen)
                             (ice-9 textual-ports))
                (setenv "PATH"
                        (string-append
                         "/run/current-system/profile/bin:"
                         "/run/current-system/profile/sbin"))
                (system* "truncate" "-s" "64M" "/tmp/disk-4k.img")
                (define port
                  (open-input-pipe
                   "losetup --sector-size 4096 -P -f --show /tmp/disk-4k.img"))
                (set-port-encoding! port "UTF-8")
                (define path
                  (string-trim-right (get-string-all port)))
                (close-port port)
                (call-with-output-file "/tmp/loop-path"
                  (lambda (output) (format output "~a" path))
                  #:encoding "UTF-8")
                (string-prefix? "/dev/loop" path))
             marionette))

          (test-assert "a 4096-byte sector GPT reads back in 512-byte sectors"
            (guest-check
             '(commit
               (list '(label)
                     `(add ,(partition-spec
                             (number 1)
                             (name "root")
                             (start-sector 2048)
                             (end-sector 65535)
                             (filesystem-type-name "ext4")))))
             '(equal? '((1 2048 65535))
                      (map (lambda (partition)
                             (list (observed-partition-number partition)
                                   (observed-partition-start-sector partition)
                                   (observed-partition-end-sector partition)))
                           (table-observation-partitions
                            (read-partition-table loop-path))))))

          ;; /sys/class/block/DEVICE/start counts 512-byte sectors.
          (test-assert "the kernel places the partition at the declared offset"
            (guest-check
             '(equal? "2048"
                      (string-trim-both
                       (call-with-input-file
                           (string-append "/sys/class/block/"
                                          (basename (part-path 1)) "/start")
                         get-string-all #:encoding "UTF-8")))))

          (test-assert "geometry spanning off the device's sectors is refused"
            (guest-check
             '(guard (exception ((parted-error? exception) #t))
                (commit
                 (list `(add ,(partition-spec
                               (number 2)
                               (name "odd")
                               (start-sector 65537)
                               (end-sector 98303)
                               (filesystem-type-name "ext4")))))
                #f)))

          (test-assert "libparted reports the 4096-byte sectors"
            (guest-check
             '(= 4096 (table-observation-sector-size
                       (read-partition-table loop-path)))))

          ;; 64 MiB is 16384 sectors of 4096 bytes: the last usable one is
          ;; 16378, the end of 512-byte sector 131031, and 'remaining
          ;; rounds down to the mebibyte boundary before it.
          (test-assert "a 'remaining partition is placed on 4096-byte sectors"
            (guest-check
             '(commit '((label)))
             '(begin
                (apply-plan
                 (plan-layout
                  (layout
                   (disks
                    (list
                     (disk
                      (name "disk-4k")
                      (device loop-path)
                      (content
                       (gpt
                        (name "disk-4k-gpt")
                        (device loop-path)
                        (size (* 64 1024 1024))
                        (partitions
                         (list
                          (partition
                           (name "rest") (number 1) (size 'remaining)
                           (filesystem-type-name "ext4"))))))))))
                  (local-runtime))
                 (local-runtime))
                #t)
             '(equal? '((1 2048 129023))
                      (map (lambda (partition)
                             (list (observed-partition-number partition)
                                   (observed-partition-start-sector partition)
                                   (observed-partition-end-sector partition)))
                           (table-observation-partitions
                            (read-partition-table loop-path))))))

          (test-end))))

  (gexp->derivation "parted-test" test))

(define %test-parted
  (system-test
   (name "parted")
   (description "Commit GPT tables to a loopback device inside a fresh VM
through the local runtime, and check what libparted reads back and that the
partition device nodes follow each commit.")
   (value (run-parted-test))))
