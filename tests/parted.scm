;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests parted)
  #:use-module (partisan errors)
  #:use-module (partisan parted)
  #:use-module (partisan parted errors)
  #:use-module (partisan parted operations)
  #:use-module (partisan runtime)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

(define (build-table . partitions)
  (gpt-table
   (device "/dev/sda")
   (partitions partitions)))

(define (build-spec number start end . extras)
  "Return a partition-spec record with a vfat filesystem and a name
matching 'root-part-N'. EXTRAS is the list of
flags or name overrides as keyword pairs."
  (let loop ((remaining extras)
             (name (string-append "root-part-" (number->string number 10)))
             (flags '())
             (filesystem-type "ext4"))
    (cond
     ((null? remaining)
      (partition-spec
       (number number)
       (name name)
       (start-sector start)
       (end-sector end)
       (filesystem-type-name filesystem-type)
       (flags flags)))
     ((eq? (car remaining) 'flags)
      (loop (cddr remaining) name (cadr remaining) filesystem-type))
     ((eq? (car remaining) 'name)
      (loop (cddr remaining) (cadr remaining) flags filesystem-type))
     ((eq? (car remaining) 'filesystem-type-name)
      (loop (cddr remaining) name flags (cadr remaining))))))

(test-begin "parted")

(test-group "compile-operations"
  (test-equal "empty partitions list yields mklabel, commit, sync"
    '(mklabel-op commit-op sync-op)
    (map (lambda (operation)
           (cond ((mklabel-op? operation) 'mklabel-op)
                 ((commit-op? operation) 'commit-op)
                 ((sync-op? operation) 'sync-op)
                 (else 'unknown)))
         (compile-operations (build-table))))

  (test-equal "when pmbr-boot? is true a set-pmbr-boot-op is inserted after mklabel"
    '(mklabel-op set-pmbr-boot-op commit-op sync-op)
    (map (lambda (operation)
           (cond ((mklabel-op? operation) 'mklabel-op)
                 ((set-pmbr-boot-op? operation) 'set-pmbr-boot-op)
                 ((commit-op? operation) 'commit-op)
                 ((sync-op? operation) 'sync-op)
                 (else 'unknown)))
         (compile-operations (gpt-table
                              (device "/dev/sda")
                              (pmbr-boot? #t)))))

  (test-equal "single partition with two flags: partition based operation order"
    '(mkpart-op set-name-op set-system-op set-flag-op set-flag-op)
    (let* ((spec (build-spec 1 2048 1050623
                             'flags '(esp boot)
                             'filesystem-type-name "fat32"))
           (operations (compile-operations (build-table spec)))
           ;; Drop the leading mklabel-op and trailing commit and sync.
           (partitions-operations (drop (drop-right operations 2) 1)))
      (map (lambda (operation)
             (cond ((mkpart-op? operation) 'mkpart-op)
                   ((set-name-op? operation) 'set-name-op)
                   ((set-system-op? operation) 'set-system-op)
                   ((set-flag-op? operation) 'set-flag-op)
                   (else 'unknown)))
           partitions-operations)))

  (test-equal "two partitions: operations appear in declaration order"
    '(1 2)
    (let* ((first  (build-spec 1 2048 1050623))
           (second (build-spec 2 1050624 2097151))
           (operations (compile-operations (build-table first second))))
      (filter-map (lambda (operation)
                    (and (mkpart-op? operation)
                         (mkpart-op-number operation)))
                  operations))))

(test-group "operations->commands"
  (test-equal "mklabel-op rendering"
    '("libparted" "mklabel" "/dev/sda" "gpt")
    (car (operations->commands
          (compile-operations (build-table)))))

  (test-equal "sync-op rendering"
    '("blockdev" "--rereadpt" "/dev/sda")
    (last (operations->commands
           (compile-operations (build-table)))))

  (test-equal "set-flag rendering"
    '("libparted" "set-flag" "/dev/sda" "1" "esp" "on")
    (let* ((spec (build-spec 1 2048 1050623 'flags '(esp)))
           (vectors (operations->commands
                     (compile-operations (build-table spec)))))
      (find (lambda (vector)
              (and (>= (length vector) 2)
                   (string=? (second vector) "set-flag")))
            vectors)))

  (test-equal "mkpart rendering"
    '("libparted" "mkpart" "/dev/sda" "1" "2048" "1050623" "ext4")
    (let* ((spec (build-spec 1 2048 1050623 'flags '(esp)))
           (vectors (operations->commands
                     (compile-operations (build-table spec)))))
      (find (lambda (vector)
              (and (>= (length vector) 2)
                   (string=? (second vector) "mkpart")))
            vectors)))

  (test-equal "set-name rendering"
    '("libparted" "set-name" "/dev/sda" "1" "root-part-1")
    (let* ((spec (build-spec 1 2048 1050623 'flags '(esp)))
           (vectors (operations->commands
                     (compile-operations (build-table spec)))))
      (find (lambda (vector)
              (and (>= (length vector) 2)
                   (string=? (second vector) "set-name")))
            vectors)))

  (test-equal "set-system rendering"
    '("libparted" "set-system" "/dev/sda" "1" "ext4")
    (let* ((spec (build-spec 1 2048 1050623 'flags '(esp)))
           (vectors (operations->commands
                     (compile-operations (build-table spec)))))
      (find (lambda (vector)
              (and (>= (length vector) 2)
                   (string=? (second vector) "set-system")))
            vectors)))

  (test-equal "commit rendering"
    '("libparted" "commit" "/dev/sda")
    (let* ((spec (build-spec 1 2048 1050623 'flags '(esp)))
           (vectors (operations->commands
                     (compile-operations (build-table spec)))))
      (find (lambda (vector)
              (and (>= (length vector) 2)
                   (string=? (second vector) "commit")))
            vectors))))

(test-group "field sanitisers"
  (test-error "overlapping partition list raises &partition-order-violation"
    #t
    (build-table
     (build-spec 1 2048 1050623)
     ;; Second partition starts before the first ends.
     (build-spec 2 524288 2097151)))

  (test-assert "&partition-order-violation carries the offending pair"
    (guard (exn ((partition-order-violation? exn)
                 (and (partition-spec? (partition-order-violation-prior exn))
                      (partition-spec? (partition-order-violation-current exn))
                      (= 1 (partition-spec-number
                            (partition-order-violation-prior exn)))
                      (= 2 (partition-spec-number
                            (partition-order-violation-current exn))))))
      (build-table
       (build-spec 1 2048 1050623)
       (build-spec 2 524288 2097151))
      #f)))

(test-group "commit-partitions!"
  (test-assert "non destroy? runtime is not authorized to perform destructive operations"
    (let ((state (mock-state)))
      (guard (exn ((destructive-operation-refused? exn)
                   (and (string=? "/dev/sda"
                                  (destructive-operation-refused-device exn))
                        (null? (mock-state-replay state)))))
        (commit-partitions! (build-table) (mock-runtime state))
        #f)))

  (test-equal "dry-run trace equals the rendered operation list"
    '(("libparted" "mklabel" "/dev/sda" "gpt")
      ("libparted" "mkpart" "/dev/sda" "1" "2048" "1050623" "ext4")
      ("libparted" "set-name" "/dev/sda" "1" "root-part-1")
      ("libparted" "set-system" "/dev/sda" "1" "ext4")
      ("libparted" "set-flag" "/dev/sda" "1" "esp" "on")
      ("libparted" "commit" "/dev/sda")
      ("blockdev" "--rereadpt" "/dev/sda"))
    (let ((state (mock-state)))
      (commit-partitions!
       (build-table (build-spec 1 2048 1050623 'flags '(esp)))
       (dry-run-runtime state))
      (mock-state-replay state)))

  (test-equal "dry-run trace of a 1 TB Guix system layout"
    '(("libparted" "mklabel" "/dev/nvme0n1" "gpt")
      ;; 512 MiB FAT32 EFI System Partition
      ("libparted" "mkpart" "/dev/nvme0n1" "1" "2048" "1050623" "fat32")
      ("libparted" "set-name" "/dev/nvme0n1" "1" "esp")
      ("libparted" "set-system" "/dev/nvme0n1" "1" "fat32")
      ("libparted" "set-flag" "/dev/nvme0n1" "1" "esp" "on")
      ("libparted" "set-flag" "/dev/nvme0n1" "1" "boot" "on")
      ;; 50 GiB ext4 /
      ("libparted" "mkpart" "/dev/nvme0n1" "2" "1050624" "105908223" "ext4")
      ("libparted" "set-name" "/dev/nvme0n1" "2" "system")
      ("libparted" "set-system" "/dev/nvme0n1" "2" "ext4")
      ;; 100 GiB ext4 /var
      ("libparted" "mkpart" "/dev/nvme0n1" "3" "105908224" "315623423" "ext4")
      ("libparted" "set-name" "/dev/nvme0n1" "3" "var")
      ("libparted" "set-system" "/dev/nvme0n1" "3" "ext4")
      ;; 16 GiB swap area
      ("libparted" "mkpart" "/dev/nvme0n1" "4" "315623424" "349177855"
       "linux-swap(v1)")
      ("libparted" "set-name" "/dev/nvme0n1" "4" "swap")
      ("libparted" "set-system" "/dev/nvme0n1" "4" "linux-swap(v1)")
      ;; The rest is ext4 /home
      ("libparted" "mkpart" "/dev/nvme0n1" "5" "349177856" "1953124966" "ext4")
      ("libparted" "set-name" "/dev/nvme0n1" "5" "home")
      ("libparted" "set-system" "/dev/nvme0n1" "5" "ext4")
      ("libparted" "commit" "/dev/nvme0n1")
      ("blockdev" "--rereadpt" "/dev/nvme0n1"))
    (let ((table
           (gpt-table
            (device "/dev/nvme0n1")
            (partitions
             (list
              (partition-spec (number 1) (name "esp")
                              (start-sector 2048) (end-sector 1050623)
                              (filesystem-type-name "fat32")
                              (flags '(esp boot)))
              (partition-spec (number 2) (name "system")
                              (start-sector 1050624) (end-sector 105908223)
                              (filesystem-type-name "ext4"))
              (partition-spec (number 3) (name "var")
                              (start-sector 105908224) (end-sector 315623423)
                              (filesystem-type-name "ext4"))
              (partition-spec (number 4) (name "swap")
                              (start-sector 315623424) (end-sector 349177855)
                              (filesystem-type-name "linux-swap(v1)"))
              (partition-spec (number 5) (name "home")
                              (start-sector 349177856) (end-sector 1953124966)
                              (filesystem-type-name "ext4"))))))
          (state (mock-state)))
      (commit-partitions! table (dry-run-runtime state))
      (mock-state-replay state))))

(test-end "parted")
