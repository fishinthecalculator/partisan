;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types swap)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types swap)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-64))

(define (build-swap . extras)
  (apply
   (lambda* (#:key (name "swap")
                   (device "/dev/sda3")
                   (priority %unset)
                   (discard-policy %unset)
                   (uuid %unset))
     (swap (name name) (device device)
           (priority priority)
           (discard-policy discard-policy)
           (uuid uuid)))
   extras))

(define (capture-yields stdout)
  (lambda (_) (values 0 stdout "")))

(define* (destroy-mock state #:key (capture-returns (capture-yields "")))
  (runtime
   (inherit (mock-runtime state #:capture-returns capture-returns))
   (destroy? #t)))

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
    'swap (storage-name swap-storage)))

(define (blkid-of device)
  (list "blkid" "-o" "export" device))

(test-group "create"
  (test-equal "destroy? runtime emits mkswap on the device"
    `(,(blkid-of "/dev/sda3") ("mkswap" "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'create)
       (build-swap) (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "uuid pins the swap signature with --uuid"
    `(,(blkid-of "/dev/sda3")
      ("mkswap" "--uuid" "12345678-1234-1234-1234-123456789abc"
       "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'create)
       (build-swap #:uuid "12345678-1234-1234-1234-123456789abc")
       (destroy-mock state))
      (mock-state-replay state)))

  (test-assert "rejects a FAT volume identifier as a swap uuid"
    (guard (exn ((field-type-violation? exn) #t))
      (build-swap #:uuid "1234ABCD")
      #f))

  (test-equal "a non-Latin device reaches mkswap byte-exact"
    `(,(blkid-of "/dev/disk/by-partlabel/みかん")
      ("mkswap" "/dev/disk/by-partlabel/みかん")) ; Japanese, mandarin
                                                ; orange (mikan)
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'create)
       (build-swap #:device "/dev/disk/by-partlabel/みかん")
       (destroy-mock state))
      (mock-state-replay state)))

  (test-assert "non-destroy? runtime refuses create before probing"
    (receive (state) (mock-state)
      (guard (exn ((destructive-mkswap-refused? exn)
                   (and (string=? "/dev/sda3"
                                  (destructive-mkswap-refused-device exn))
                        (null? (mock-state-replay state)))))
        ((storage-actions-ref swap-storage 'create)
         (build-swap) (mock-runtime state))
        #f)))

  (test-equal "idempotent: a device already a swap area skips mkswap"
    `(,(blkid-of "/dev/sda3"))
    (receive (state) (mock-state)
      (parameterize ((current-warning-port (open-output-string)))
        ((storage-actions-ref swap-storage 'create)
         (build-swap)
         (destroy-mock state
                       #:capture-returns
                       (capture-yields "DEVNAME=/dev/sda3\nTYPE=swap\n"))))
      (mock-state-replay state)))

  (test-assert "the idempotent skip generates a warning"
    (receive (state) (mock-state)
      (define warning (open-output-string))
      (parameterize ((current-warning-port warning))
        ((storage-actions-ref swap-storage 'create)
         (build-swap)
         (destroy-mock state
                       #:capture-returns
                       (capture-yields "DEVNAME=/dev/sda3\nTYPE=swap\n"))))
      (string-contains (get-output-string warning) "skipping"))))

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
      (lambda (path) (not (procfs-swap-active? "Filename" path))))))

(test-group "unmount"
  (test-equal "emits swapoff on the device"
    '(("swapoff" "/dev/sda3"))
    (receive (state) (mock-state)
      ((storage-actions-ref swap-storage 'unmount)
       (build-swap) (mock-runtime state))
      (mock-state-replay state))))

(test-end "types/swap")
