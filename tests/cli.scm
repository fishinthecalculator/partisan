;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests cli)
  #:use-module (partisan runtime)
  #:use-module (partisan cli)
  #:use-module ((tests helpers files)
                #:select (%data-dir write-layout-file with-temp-layout))
  #:use-module ((tests helpers cli)
                #:select (%good-layout %vps-layout-path void-port
                          replace-string))
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:use-module (srfi srfi-64))

;;; Tests call 'run' directly so 'main' never calls 'exit'.  Layouts are
;;; quoted data serialised with 'write', so a paren mistake cannot make a
;;; test fail for the wrong reason.

(define %no-root-layout
  ;; Same shape as %good-layout but with the root mountpoint moved to
  ;; /home, so the exactly-one-root-mountpoint invariant fires.
  '(layout
    (disks
     (list
      (disk
       (name "main")
       (device "/dev/sda")
       (content
        (gpt
         (name "main-gpt")
         (device "/dev/sda")
         (partitions
          (list
           (partition
            (name "home") (number 1)
            (start-sector 2048) (end-sector 22527)
            (filesystem-type-name "ext4")
            (content
             (filesystem
              (name "home-fs") (device "/dev/sda1")
              (format 'ext4) (mountpoint "/home")))))))))))))

;; %GOOD-LAYOUT with a non-Latin name on the ESP partition.
(define %fruit-layout
  (replace-string %good-layout "esp" "バナナ"))  ; Japanese, banana (banana)

;; A runtime showing blank disks.
(define (blank-machine)
  (dry-run-runtime (mock-state)))

(test-begin "cli")

(test-group "plan"
  (test-equal "plan on a missing device returns 1, not a crash"
    1
    (with-temp-layout (replace-string %good-layout "/dev/sda"
                                      "/nonexistent/partisan-disk")
                      "missing-device"
      (lambda (path)
        (run (list "parti" "plan" path)
             #:output (void-port)
             #:error-port (void-port)))))

  (test-equal "plan on a valid layout returns 0"
    0
    (with-temp-layout %good-layout "good"
      (lambda (path)
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output (void-port)
             #:error-port (void-port)))))

  (test-assert "plan output contains the mkfs.ext4 trace"
    (with-temp-layout %good-layout "trace"
      (lambda (path)
        (define output (open-output-string))
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output output
             #:error-port (void-port))
        (string-contains (get-output-string output) "mkfs.ext4"))))

  (test-assert "plan output contains the mkswap trace"
    (with-temp-layout %good-layout "swap"
      (lambda (path)
        (define output (open-output-string))
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output output
             #:error-port (void-port))
        (string-contains (get-output-string output) "mkswap"))))

  (test-assert "plan output contains the libparted commit in topo order"
    (with-temp-layout %good-layout "parted"
      (lambda (path)
        (define output (open-output-string))
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output output
             #:error-port (void-port))
        (define rendered (get-output-string output))
        (define commit-position (string-contains rendered
                                                 "libparted commit"))
        (define mkfs-position (string-contains rendered "mkfs.ext4"))
        ;; The GPT table must be committed before any partition
        ;; gets formatted: that is the topo-sort contract.
        (and commit-position mkfs-position
             (< commit-position mkfs-position)))))

  (test-assert "plan reads a non-Latin file and traces a non-Latin name"
    (with-temp-layout %fruit-layout "تفاح"          ; Arabic, apple (tuffah)
      (lambda (path)
        (define output (open-output-string))
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output output
             #:error-port (void-port))
        (string-contains (get-output-string output) "バナナ"))))

  (test-equal "plan on a layout that violates the root invariant returns 1"
    1
    (with-temp-layout %no-root-layout "no-root"
      (lambda (path)
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output (void-port)
             #:error-port (void-port)))))

  (test-assert "plan on an invariant violation prints to error-port"
    (with-temp-layout %no-root-layout "no-root-msg"
      (lambda (path)
        (define errors (open-output-string))
        (run (list "parti" "plan" path)
             #:runtime (blank-machine)
             #:output (void-port)
             #:error-port errors)
        (positive? (string-length (get-output-string errors))))))

  (test-equal "plan on the typical VPS layout returns 0"
    0
    (run (list "parti" "plan" %vps-layout-path)
         #:runtime (blank-machine)
         #:output (void-port)
         #:error-port (void-port))))

(test-group "argument errors"
  (test-equal "missing LAYOUT positional returns 2"
    2
    (run (list "parti" "plan")
         #:output (void-port)
         #:error-port (void-port)
         #:handle-help? #f))

  (test-equal "unknown subcommand returns 2"
    2
    (run (list "parti" "frobnicate")
         #:output (void-port)
         #:error-port (void-port)
         #:handle-help? #f))

  (test-equal "missing subcommand returns 2"
    2
    (run (list "parti")
         #:output (void-port)
         #:error-port (void-port)
         #:handle-help? #f)))

(test-end "cli")
