;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types swap)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types swap)
  #:use-module ((tests helpers runtime)
                #:select (capture-yields destroy-mock blkid-of))
  #:use-module ((tests helpers types swap)
                #:select (build-swap))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module ((srfi srfi-1) #:select (append-map last))
  #:use-module (srfi srfi-64))

(define (plan-swap self runtime)
  (receive (steps context)
      ((storage-specs-ref swap-storage 'plan) self (plan-context) runtime)
    steps))

(define (kinds steps) (map step-kind steps))

(test-begin "types/swap")

(test-group "schema"
  (test-assert "rejects a non-integer priority"
    (guard (exn ((field-type-violation? exn) #t))
      (build-swap #:priority 'high)
      #f))

  (test-assert "rejects an unknown discard policy"
    (guard (exn ((field-type-violation? exn) #t))
      (build-swap #:discard-policy 'sometimes)
      #f))

  (test-assert "accepts each of once / pages / both as discard policies"
    (and (build-swap #:discard-policy 'once)
         (build-swap #:discard-policy 'pages)
         (build-swap #:discard-policy 'both)))

  (test-equal "keeps a non-Latin name"
    "تمر"                               ; Arabic, date (tamr)
    (swap-name (build-swap #:name "تمر"))))

(test-group "swap-storage"
  (test-eq "name field is the selector symbol"
    'swap (storage-selector swap-storage)))

(test-group "plan"
  (test-equal "a blank device is wiped and gets a swap area"
    '((create) (("wipefs" "-a" "/dev/sda3") ("mkswap" "/dev/sda3")))
    (receive (steps) (plan-swap (build-swap) (mock-runtime (mock-state)))
      (list (kinds steps) (append-map step-commands steps))))

  (test-equal "uuid pins the swap signature with --uuid"
    '("mkswap" "--uuid" "12345678-1234-1234-1234-123456789abc" "/dev/sda3")
    (last (append-map step-commands
                      (plan-swap
                       (build-swap
                        #:uuid "12345678-1234-1234-1234-123456789abc")
                       (mock-runtime (mock-state))))))

  (test-assert "rejects a FAT volume identifier as a swap uuid"
    (guard (exn ((field-type-violation? exn) #t))
      (build-swap #:uuid "1234ABCD")
      #f))

  (test-equal "a non-Latin device reaches mkswap byte-exact"
    '("mkswap" "/dev/disk/by-partlabel/みかん") ; Japanese, mandarin
    (last (append-map step-commands
                      (plan-swap
                       (build-swap #:device "/dev/disk/by-partlabel/みかん")
                       (mock-runtime (mock-state))))))
                                                ; orange (mikan)

  (test-equal "a device already a swap area plans nothing"
    '()
    (plan-swap (build-swap)
               (mock-runtime (mock-state)
                             #:capture-returns
                             (capture-yields "TYPE=swap\nUUID=abc\n"))))

  (test-equal "a file system is destroyed to make a swap area"
    '(destroy)
    (kinds (plan-swap (build-swap)
                      (mock-runtime (mock-state)
                                    #:capture-returns
                                    (capture-yields "TYPE=ext4\n"))))))

(test-group "mount"
  (test-equal "bare swapon"
    '(("swapon" "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'mount)
       (build-swap) (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "priority emits --priority N before the device"
    '(("swapon" "--priority" "100" "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'mount)
       (build-swap #:priority 100)
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "discard policy emits --discard=POLICY"
    '(("swapon" "--discard=both" "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'mount)
       (build-swap #:discard-policy 'both)
       (destroy-mock state))
      (mock-state-replay state))))

(test-group "procfs-swap-active?"
  (define (with-swaps-file text proc)
    (define path (string-append (or (getenv "TMPDIR") "/tmp")
                                "/partisan-swaps-test"))
    (call-with-output-file path
      (lambda (port) (format port "~a" text))
      #:encoding "UTF-8")
    (dynamic-wind
      (const #t)
      (lambda () (proc path))
      (lambda () (when (file-exists? path) (delete-file path)))))

  (test-assert "reports a device listed in /proc/swaps"
    (with-swaps-file "Filename Type Size Used Priority\n\
/dev/sda3 partition 1024 0 -2\n"
      (lambda (path) (procfs-swap-active? "/dev/sda3" path))))

  (test-assert "reports #f for a device absent from /proc/swaps"
    (with-swaps-file "Filename Type Size Used Priority\n\
/dev/sda9 partition 1024 0 -2\n"
      (lambda (path) (not (procfs-swap-active? "/dev/sda3" path)))))

  (test-assert "reports a non-Latin device listed in /proc/swaps"
    (with-swaps-file "Filename Type Size Used Priority\n\
/dev/disk/by-partlabel/みかん partition 1024 0 -2\n" ; Japanese, mandarin
                                                    ; orange (mikan)
      (lambda (path)
        (procfs-swap-active? "/dev/disk/by-partlabel/みかん" path))))

  (test-assert "the heading line never counts as a match"
    (with-swaps-file "Filename Type Size Used Priority\n"
      (lambda (path) (not (procfs-swap-active? "Filename" path)))))

  (define %kernel-swaps
    "Filename\t\t\t\tType\t\tSize\t\tUsed\t\tPriority
/dev/sda3                               partition\t1048572\t\t0\t\t-2
/mnt/swap\\040file                       file\t\t1048572\t\t0\t\t-3
")

  (define (resolve-by-id path)
    (match path
      ("/dev/disk/by-id/ata-DISK-part3" "/dev/sda3")
      (_ path)))

  (test-assert "a device named by a link matches its kernel name"
    (procfs-swap-active? "/dev/disk/by-id/ata-DISK-part3" "/proc/swaps"
                         (const %kernel-swaps) resolve-by-id))

  (test-assert "a link to another device does not match"
    (not (procfs-swap-active? "/dev/disk/by-id/ata-DISK-part4" "/proc/swaps"
                              (const %kernel-swaps) resolve-by-id)))

  (test-assert "a swapfile whose name holds a space matches"
    (procfs-swap-active? "/mnt/swap file" "/proc/swaps"
                         (const %kernel-swaps))))

(test-group "unmount"
  (test-equal "emits swapoff on the device"
    '(("swapoff" "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'unmount)
       (build-swap) (mock-runtime state))
      (mock-state-replay state))))

(test-end "types/swap")
