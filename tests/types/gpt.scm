;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types gpt)
  #:use-module (partisan parted)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module (partisan storage)
  #:use-module (partisan types filesystem)
  #:use-module (partisan types gpt)
  #:use-module (partisan types gpt errors)
  #:use-module (partisan types partition)
  #:use-module ((partisan schema fields) #:select (%unset field-type-violation?))
  #:use-module ((tests helpers types gpt) #:select (build-gpt))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module ((srfi srfi-1) #:select (append-map drop first second))
  #:use-module (srfi srfi-64))

;;; Regression tests for the lsblk JSON parsing behind the 'gpt-create'
;;; idempotency probe: a matching table must be recognized and the commit
;;; skipped.
;; Same disk but carrying a single partition: a count mismatch against
;; build-gpt's two, so the table does not match.
;; %matching-gpt-json with the esp label written decomposed (NFD) by
;; another tool: French, peach (pêche).
;; A destroy? runtime whose capture serves JSON for every command — the
;; lsblk probe gpt-create issues before deciding whether to commit.

(define %fruit-device "/dev/disk/by-id/バナナ")  ; Japanese, banana (banana)
;; %matching-gpt-json with non-Latin partition labels and device paths, as
;; lsblk --json prints them: raw UTF-8, not escaped.

(define (build-fruit-gpt)
  (build-gpt #:device %fruit-device
             #:name "яблоко"            ; Russian, apple (yabloko)
             #:esp-name "ვაშლი"         ; Georgian, apple (vashli)
             #:root-name "تفاح"))       ; Arabic, apple (tuffah)

(define* (observed-build-gpt #:key (device "/dev/sda") (esp-name "esp")
                             (root-name "root") (esp-flags '())
                             (root-end 480127) (extra '()))
  (table-observation
   (device device)
   (label "gpt")
   (partitions
    (append
     (list (observed-partition (number 1) (name esp-name)
                               (start-sector 2048) (end-sector 22527)
                               (flags esp-flags))
           (observed-partition (number 2) (name root-name)
                               (start-sector 22528) (end-sector root-end)))
     extra))))

(define* (disk-runtime state #:key table (blkid '(2 . "")) (lsblk "")
                       (zeroed? #t))
  (mock-runtime state
                #:read-table-returns
                (lambda (device)
                  (or table (table-observation (device device))))
                #:exec-returns
                (match-lambda
                  (("cmp" . _) (if zeroed? 0 1))
                  (_ 0))
                #:capture-returns
                (match-lambda
                  (("blkid" . _) (values (car blkid) (cdr blkid) ""))
                  (("lsblk" . _) (values 0 lsblk ""))
                  (_ (values 0 "" "")))))

(define* (plan-gpt self runtime #:optional (context (plan-context)))
  ((storage-specs-ref gpt-storage 'plan) self context runtime))

(define (steps-of self runtime)
  (receive (steps context) (plan-gpt self runtime) steps))

(define (kinds steps) (map step-kind steps))

(define (commands steps) (append-map step-commands steps))

(define %esp-partition (first (gpt-partitions (build-gpt))))
(define %root-partition (second (gpt-partitions (build-gpt))))

(define %gapped-partitions
  (list (partition (name "a") (number 1)
                   (start-sector 2048) (end-sector 4095)
                   (filesystem-type-name "ext4"))
        (partition (name "b") (number 3)
                   (start-sector 4096) (end-sector 8191)
                   (filesystem-type-name "ext4"))))

(define (esp-with-flag)
  (partition (inherit %esp-partition) (flags '(esp))))

(define (root-with-content)
  (define root-fs
    (filesystem (name "root-fs") (device "/dev/sda2") (format 'ext4)
                (mountpoint "/")))
  (partition (inherit %root-partition) (content root-fs)))

(define (with-partitions partitions)
  (gpt (inherit (build-gpt)) (partitions partitions)))

(define %new-table-command
  '("libparted" "commit" "/dev/sda"
    "mklabel gpt"
    "mkpart 1 \"partisan-pending-1\" \"fat32\" 2048 22527"
    "mkpart 2 \"partisan-pending-2\" \"ext4\" 22528 480127"))

(define %medium-bytes (* 100 1024 1024))

(define* (build-sized-gpt #:key (sector-size %unset))
  (gpt (name "sized-gpt") (device "/dev/sda")
       (size %medium-bytes)
       (sector-size sector-size)
       (partitions
        (list
         (partition (name "esp") (number 1) (size (* 10 1024 1024))
                    (filesystem-type-name "fat32"))
         (partition (name "root") (number 2) (size 'remaining)
                    (filesystem-type-name "ext4"))))))

(define (placed-geometry self sector-size)
  (map (lambda (spec)
         (cons (partition-spec-start-sector spec)
               (partition-spec-end-sector spec)))
       (gpt-partition-specs self sector-size)))

(define (build-unaligned-gpt)
  (gpt (name "unaligned-gpt") (device "/dev/sda")
       (partitions
        (list
         (partition (name "root") (number 1)
                    (start-sector 2048) (end-sector 4094)
                    (filesystem-type-name "ext4"))))))

(test-begin "types/gpt")

(test-group "a disk with no partition table"
  (test-equal "a blank disk gets a new table, created"
    `((create) ((,%new-table-command)))
    (receive (steps) (steps-of (build-gpt) (disk-runtime (mock-state)))
      (list (kinds steps) (map step-commands steps))))
      ;; Skip means no libparted commit — the probe is the only call.

  (test-equal "a disk holding a file system is destroyed"
    '(destroy)
    (kinds (steps-of (build-gpt)
                     (disk-runtime (mock-state)
                                   #:blkid '(0 . "TYPE=ext4\nUUID=x\n")))))

  (test-equal "a disk with no signature but data is destroyed"
    '(destroy)
    (kinds (steps-of (build-gpt)
                     (disk-runtime (mock-state) #:zeroed? #f))))
    ;; The device does not exist, so the commit raises; only check that the
    ;; skip warning did not fire.

  (test-equal "a disk with another table type is destroyed"
    '(destroy)
    (kinds (steps-of (build-gpt)
                     (disk-runtime (mock-state)
                                   #:table (table-observation
                                            (device "/dev/sda")
                                            (label "msdos"))))))

  (test-assert "partition numbers with a gap can't be planned"
    (guard (exception ((partition-slot-unreachable? exception)
                       (= 2 (partition-slot-unreachable-free-slot exception))))
      (steps-of (gpt (name "gap") (device "/dev/sda")
                     (partitions %gapped-partitions))
                (disk-runtime (mock-state)))
      #f)))
                                             ; (NFC)
      ;; Skip means no libparted commit — the probe is the only call.

(test-group "a disk with a GPT"
  (test-equal "a matching table plans nothing"
    '()
    (steps-of (build-gpt)
              (disk-runtime (mock-state) #:table (observed-build-gpt))))

  (test-equal "extra flags on the disk are kept"
    '()
    (steps-of (build-gpt)
              (disk-runtime (mock-state)
                            #:table (observed-build-gpt
                                     #:esp-flags '(boot esp)))))

  (test-equal "a different name is updated"
    '((update)
      ((("libparted" "commit" "/dev/sda" "name 2 \"root\""))))
    (receive (steps) (steps-of (build-gpt)
                               (disk-runtime (mock-state)
                                             #:table (observed-build-gpt
                                                      #:root-name "other")))
      (list (kinds steps) (map step-commands steps))))

  (test-equal "non-Latin names reach the commit"
    `((,%fruit-device "name 1 \"ვაშლი\"" "name 2 \"تفاح\""))
    (map (lambda (command) (drop command 2))
         (commands (steps-of (build-fruit-gpt)
                             (disk-runtime (mock-state)
                                           #:table (observed-build-gpt
                                                    #:device %fruit-device))))))

  (test-equal "a missing flag is set"
    '((update) ("set 1 esp on"))
    (receive (steps) (steps-of (with-partitions (list (esp-with-flag)
                                                      %root-partition))
                               (disk-runtime (mock-state)
                                             #:table (observed-build-gpt)))
      (list (kinds steps) (drop (first (commands steps)) 3))))

  (test-equal "a moved partition is destroyed and added again"
    '((destroy)
      ("rm 2" "mkpart 2 \"partisan-pending-2\" \"ext4\" 22528 480127"))
    (receive (steps) (steps-of (build-gpt)
                               (disk-runtime (mock-state)
                                             #:table (observed-build-gpt
                                                      #:root-end 300000)))
      (list (kinds steps) (drop (first (commands steps)) 3))))

  (test-equal "an undeclared partition is destroyed"
    '((destroy) ("rm 3"))
    (receive (steps) (steps-of
                      (build-gpt)
                      (disk-runtime
                       (mock-state)
                       #:table (observed-build-gpt
                                #:extra (list (observed-partition
                                               (number 3) (name "old")
                                               (start-sector 480128)
                                               (end-sector 500000))))))
      (list (kinds steps) (drop (first (commands steps)) 3))))

  (test-assert "a pending partition plans no table edit but fresh content"
    (receive (steps context)
        (plan-gpt (with-partitions (list %esp-partition (root-with-content)))
                  (disk-runtime (mock-state)
                                #:table (observed-build-gpt
                                         #:root-name
                                         (pending-partition-name 2))))
      (and (null? steps)
           (context-fresh? context "/dev/sda2"))))

  (test-assert "a disk in use refuses partitions to be removed"
    (guard (exception ((device-in-use-error? exception)
                       (string=? "/dev/sda"
                                 (device-in-use-device exception))))
      (steps-of (build-gpt)
                (disk-runtime
                 (mock-state)
                 #:table (observed-build-gpt #:root-end 300000)
                 #:lsblk "{\"blockdevices\":[{\"path\":\"/dev/sda\",\
\"mountpoints\":[null],\"children\":[{\"path\":\"/dev/sda2\",\
\"mountpoints\":[\"/\"]}]}]}"))
      #f))

  (test-equal "a disk in use may still be renamed"
    '(update)
    (kinds (steps-of (build-gpt)
                     (disk-runtime
                      (mock-state)
                      #:table (observed-build-gpt #:root-name "other")
                      #:lsblk "{\"blockdevices\":[{\"path\":\"/dev/sda\",\
\"mountpoints\":[null],\"children\":[{\"path\":\"/dev/sda2\",\
\"mountpoints\":[\"/\"]}]}]}")))))

(test-group "medium size"
  (define (empty-partition size . partitions)
    (guard (exception ((partition-empty? exception)
                       (list (partition-name
                              (partition-empty-partition exception))
                             (partition-empty-start-sector exception)
                             (partition-empty-end-sector exception))))
      (gpt-partition-specs
       (gpt (name "g") (device "/dev/sda") (size size)
            (partitions partitions)))
      #f))
  (define (root . fields)
    (apply (lambda* (#:key (size 'remaining) start end)
             (if start
                 (partition (name "root") (number 1) (start-sector start)
                            (end-sector end) (filesystem-type-name "ext4"))
                 (partition (name "root") (number 1) (size size)
                            (filesystem-type-name "ext4"))))
           fields))

  (test-equal "a 'remaining partition on a 2 MiB medium has no room"
    '("root" 2048 2047)
    (empty-partition (* 2 1024 1024) (root)))

  (test-equal "a 'remaining partition after a full medium has no room"
    '("rest" 202752 202751)
    (empty-partition %medium-bytes
                     (partition (name "data") (number 1)
                                (size (* 98 1024 1024))
                                (filesystem-type-name "ext4"))
                     (partition (name "rest") (number 2) (size 'remaining)
                                (filesystem-type-name "ext4"))))

  (test-equal "a zero size has no room"
    '("root" 2048 2047)
    (empty-partition %medium-bytes (root #:size 0)))

  (test-equal "an end before the start has no room"
    '("root" 4096 2047)
    (empty-partition %medium-bytes (root #:start 4096 #:end 2047)))

  (test-equal "a 16 EiB medium places 'remaining exactly"
    (list (cons 2048 (- (* 2048 (quotient (- (expt 2 55) 33) 2048)) 1)))
    (placed-geometry
     (gpt (name "g") (device "/dev/sda") (size (expt 2 64))
          (partitions (list (root))))
     512)))

(test-group "sector size"
  (test-equal "'remaining ends on a mebibyte boundary with 512-byte sectors"
    '((2048 . 22527) (22528 . 202751))
    (placed-geometry (build-sized-gpt) 512))

  (test-equal "'remaining ends at the same byte with 4096-byte sectors"
    '((2048 . 22527) (22528 . 202751))
    (placed-geometry (build-sized-gpt) 4096))

  (test-assert "a sector size other than 512 or 4096 is rejected"
    (guard (exception ((field-type-violation? exception) #t))
      (build-sized-gpt #:sector-size 1024)
      #f))

  (test-equal "a partition off the 4096-byte sectors is refused"
    '("root" 4096)
    (guard (exception ((partition-sector-misaligned? exception)
                       (list (partition-spec-name
                              (partition-sector-misaligned-partition
                               exception))
                             (partition-sector-misaligned-sector-size
                              exception))))
      (gpt-partition-specs (build-unaligned-gpt) 4096)))

  (test-equal "planning uses the sector size of the device"
    '(4096)
    (guard (exception ((partition-sector-misaligned? exception)
                       (list (partition-sector-misaligned-sector-size
                              exception))))
      (steps-of (build-unaligned-gpt)
                (disk-runtime (mock-state)
                              #:table (table-observation
                                       (device "/dev/sda")
                                       (sector-size 4096))))))

  (test-equal "planning refuses a device whose sector size differs"
    '("/dev/sda" 512 4096)
    (guard (exception ((sector-size-mismatch? exception)
                       (list (sector-size-mismatch-device exception)
                             (sector-size-mismatch-declared exception)
                             (sector-size-mismatch-observed exception))))
      (steps-of (build-sized-gpt #:sector-size 512)
                (disk-runtime (mock-state)
                              #:table (table-observation
                                       (device "/dev/sda")
                                       (sector-size 4096)))))))

(test-end "types/gpt")
