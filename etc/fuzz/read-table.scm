;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; AFL++: read the partition table of IMAGE, a disk image file,
;;; the way plans and introspect do, through libparted.  Reading it can
;;; return an observation or raise a partisan error. Anything else aborts
;;; the process, which AFL++ records as a crash. The same goes for a crash
;;; inside libparted.
;;;
;;;   guile -L SOURCE-DIRECTORY etc/fuzz/read-table.scm IMAGE
;;;   guile -L SOURCE-DIRECTORY etc/fuzz/read-table.scm --seeds DIRECTORY
;;;
;;; The second form writes small images holding GPTs to DIRECTORY, as the
;;; first inputs of the fuzzer. Use etc/fuzz/afl-read-table.scm to run them.

(use-modules (partisan errors)
             (partisan parted)
             (ice-9 exceptions)
             (ice-9 format)
             (ice-9 match))

;; Seed images are 128 KiB: the protective MBR, both GPTs and room for a
;; few small partitions, under the 1 MiB AFL++ handles by default.
(define %seed-sectors 256)

(define (abort-with exception)
  (format (current-error-port) "non-partisan exception: ~s~%" exception)
  (force-output (current-error-port))
  (kill (getpid) SIGABRT))

;; Read IMAGE's table and every field of the observation, as the planner
;; would.
(define (observe image)
  (define observation (read-partition-table image))
  (list (table-observation-label observation)
        (table-observation-sector-size observation)
        (map (lambda (partition)
               (list (observed-partition-number partition)
                     (observed-partition-name partition)
                     (observed-partition-start-sector partition)
                     (observed-partition-end-sector partition)
                     (observed-partition-flags partition)))
             (table-observation-partitions observation))))

(define (spec number start end name flags)
  (partition-spec (number number) (name name)
                  (start-sector start) (end-sector end)
                  (filesystem-type-name "ext4") (flags flags)))

;; Write the seed images to DIRECTORY.
(define (write-seeds directory)
  (define (seed name edits)
    (define file (string-append directory "/" name ".img"))
    (call-with-output-file file (const #t))
    (truncate-file file (* 512 %seed-sectors))
    (commit-partition-table! file edits (const #t)))
  (seed "empty" '((label)))
  (seed "one" `((label) (add ,(spec 1 64 127 "root" '()))))
  (seed "three"
        `((label)
          (add ,(spec 1 40 63 "esp" '(esp boot)))
          ;; Greek, apple (mílo).
          (add ,(spec 2 64 159 "μήλο" '()))
          (add ,(spec 3 160 199 "swap" '()))
          (set-flag 2 legacy-boot))))

(match (command-line)
  ((_ "--seeds" directory)
   (write-seeds directory))
  ((_ image)
   (with-exception-handler
       (lambda (exception)
         (if (partisan-error? exception)
             (primitive-exit 0)
             (abort-with exception)))
     (lambda () (observe image))
     #:unwind? #t)
   (primitive-exit 0)))
