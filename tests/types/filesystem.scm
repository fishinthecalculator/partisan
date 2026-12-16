;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types filesystem)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types filesystem)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-64))

(define (build-filesystem . extras)
  (apply
   (lambda* (#:key (name "root") (device "/dev/sda2")
                   (format 'ext4) (mountpoint "/mnt")
                   (mount-options '()) (needed-for-boot? #f)
                   (check? #t) (create-mount-point? #t)
                   (uuid %unset) (mkfs-options '()))
     (filesystem (name name) (device device) (format format)
                 (mountpoint mountpoint)
                 (mount-options mount-options)
                 (needed-for-boot? needed-for-boot?)
                 (check? check?)
                 (create-mount-point? create-mount-point?)
                 (uuid uuid)
                 (mkfs-options mkfs-options)))
   extras))

;; Return a CAPTURE-RETURNS callback that always reports STDOUT and
;; empty stderr at exit 0; matches the shape of @code{mock-runtime}'s
;; @code{#:capture-returns} contract.
(define (capture-yields stdout)
  (lambda (_) (values 0 stdout "")))

(define* (destroy-mock state #:key (capture-returns (capture-yields "")))
  (runtime
   (inherit (mock-runtime state #:capture-returns capture-returns))
   (root-mount "/")
   (destroy? #t)))

(test-begin "types/filesystem")

(test-group "schema"
  (test-assert "rejects an unknown format symbol"
    (guard (exn ((field-type-violation? exn) #t))
      (build-filesystem #:format 'reiserfs)
      #f))

  (test-assert "rejects a relative mountpoint"
    (guard (exn ((field-type-violation? exn) #t))
      (build-filesystem #:mountpoint "relative")
      #f))

  (test-assert "accepts ext4 / xfs / btrfs / vfat as format values"
    (and (build-filesystem #:format 'ext4)
         (build-filesystem #:format 'xfs)
         (build-filesystem #:format 'btrfs)
         (build-filesystem #:format 'vfat)))

  (test-assert "rejects a malformed uuid"
    (guard (exn ((field-type-violation? exn) #t))
      (build-filesystem #:uuid "not-a-uuid")
      #f))

  (test-assert "accepts an RFC-4122 uuid and a FAT volume identifier"
    (and (build-filesystem
          #:uuid "12345678-1234-1234-1234-123456789abc")
         (build-filesystem #:format 'vfat #:uuid "1234ABCD")))

  (test-equal "keeps a non-Latin name"
    "マンゴー"                          ; Japanese, mango (mangoo)
    (filesystem-name (build-filesystem #:name "マンゴー")))

  (test-equal "normalizes the name to NFC"
    "p\u00eache"                       ; French, peach, precomposed ê (NFC)
    (filesystem-name
     (build-filesystem #:name "pe\u0302che"))) ; French, peach, decomposed ê
                                               ; (NFD)

  (test-equal "keeps decomposed mount and mkfs options as written"
    '(("X-mount.mkdir=/srv/pe\u0302che") ; French, peach, decomposed ê (NFD)
      ("-d" "/srv/pe\u0302che"))
    (receive (filesystem)
        (build-filesystem
         #:mount-options '("X-mount.mkdir=/srv/pe\u0302che")
         #:mkfs-options '("-d" "/srv/pe\u0302che"))
      (list (filesystem-mount-options filesystem)
            (filesystem-mkfs-options filesystem)))))

(test-group "filesystem-storage"
  (test-eq "name field is the selector symbol"
    'filesystem (storage-name filesystem-storage)))

(define (blkid-of device)
  (list "blkid" "-o" "export" device))

(test-group "create"
  (test-equal "ext4 emits a mkfs.ext4 argv"
    `(,(blkid-of "/dev/sda2") ("mkfs.ext4" "-F" "/dev/sda2"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem #:format 'ext4)
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "vfat emits a mkfs.vfat -F 32 argv"
    `(,(blkid-of "/dev/sda1") ("mkfs.vfat" "-F" "32" "/dev/sda1"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem #:format 'vfat #:device "/dev/sda1")
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "uuid pins the ext4 identity with -U"
    `(,(blkid-of "/dev/sda2")
      ("mkfs.ext4" "-F" "-U" "12345678-1234-1234-1234-123456789abc"
       "/dev/sda2"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem
        #:uuid "12345678-1234-1234-1234-123456789abc")
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "uuid pins the vfat volume identifier with -i"
    `(,(blkid-of "/dev/sda1")
      ("mkfs.vfat" "-F" "32" "-i" "1234ABCD" "/dev/sda1"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem #:format 'vfat #:device "/dev/sda1"
                         #:uuid "1234ABCD")
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "mkfs-options are appended verbatim before the device"
    `(,(blkid-of "/dev/sda2")
      ("mkfs.ext4" "-F" "-E" "hash_seed=99999999-8888-7777-6666-555555555555"
       "/dev/sda2"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem
        #:mkfs-options
        '("-E" "hash_seed=99999999-8888-7777-6666-555555555555"))
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "a non-Latin device and label reach mkfs byte-exact"
    `(,(blkid-of "/dev/disk/by-partlabel/تفاح")
      ("mkfs.ext4" "-F" "-L" "ვაშლი"     ; Georgian, apple (vashli)
       "/dev/disk/by-partlabel/تفاح"))   ; Arabic, apple (tuffah)
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem #:device "/dev/disk/by-partlabel/تفاح"
                         #:mkfs-options '("-L" "ვაშლი"))
       (destroy-mock state))
      (mock-state-replay state)))

  (test-assert "non-destroy? runtime refuses create before probing"
    (receive (state) (mock-state)
      (guard (exn ((destructive-format-refused? exn)
                   (and (string=? "/dev/sda2"
                                  (destructive-format-refused-device exn))
                        (null? (mock-state-replay state)))))
        ((storage-actions-ref filesystem-storage 'create)
         (build-filesystem) (mock-runtime state))
        #f)))

  (test-equal "idempotent: a device already formatted as declared skips mkfs"
    `(,(blkid-of "/dev/sda2"))
    (receive (state) (mock-state)
      (parameterize ((current-warning-port (open-output-string)))
        ((storage-actions-ref filesystem-storage 'create)
         (build-filesystem #:format 'ext4)
         (destroy-mock state
                       #:capture-returns
                       (capture-yields "DEVNAME=/dev/sda2\nTYPE=ext4\n"))))
      (mock-state-replay state)))

  (test-assert "the idempotent skip warns the operator"
    (receive (state) (mock-state)
      (define warning (open-output-string))
      (parameterize ((current-warning-port warning))
        ((storage-actions-ref filesystem-storage 'create)
         (build-filesystem #:format 'ext4)
         (destroy-mock state
                       #:capture-returns
                       (capture-yields "DEVNAME=/dev/sda2\nTYPE=ext4\n"))))
      (string-contains (get-output-string warning) "skipping")))

  (test-equal "a pinned uuid that differs re-formats"
    `(,(blkid-of "/dev/sda2")
      ("mkfs.ext4" "-F" "-U" "12345678-1234-1234-1234-123456789abc"
       "/dev/sda2"))
    (receive (state) (mock-state)
      (parameterize ((current-warning-port (open-output-string)))
        ((storage-actions-ref filesystem-storage 'create)
         (build-filesystem #:uuid "12345678-1234-1234-1234-123456789abc")
         (destroy-mock
          state
          #:capture-returns
          (capture-yields
           "DEVNAME=/dev/sda2\nTYPE=ext4\n\
UUID=00000000-0000-0000-0000-000000000000\n"))))
      (mock-state-replay state)))

  (test-equal "force re-formats a device that already matches"
    '(("mkfs.ext4" "-F" "/dev/sda2"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'create)
       (build-filesystem #:format 'ext4)
       (runtime
        (inherit
         (destroy-mock state
                       #:capture-returns
                       (capture-yields "DEVNAME=/dev/sda2\nTYPE=ext4\n")))
        (force? #t)))
      (mock-state-replay state))))

(test-group "mount"
  (test-equal "first mount of an absent device: mkdir + mount"
    '(("mkdir" "-p" "/mnt")
      ("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem)
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "create-mount-point? #f omits the mkdir"
    '(("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:create-mount-point? #f)
       (destroy-mock state))
      (mock-state-replay state)))

  (test-equal "mount-options are joined with commas"
    '(("mkdir" "-p" "/mnt")
      ("mount" "-t" "ext4" "-o" "noatime,nodiratime" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:mount-options '("noatime" "nodiratime"))
       (destroy-mock state))
      (mock-state-replay state))))

(test-group "procfs-mounted-at?"
  (define (with-mounts-file text proc)
    (define path (string-append (or (getenv "TMPDIR") "/tmp")
                                "/partisan-mounts-test"))
    (call-with-output-file path
      (lambda (port) (format port "~a" text))
      #:encoding "UTF-8")
    (dynamic-wind
      (const #t)
      (lambda () (proc path))
      (lambda () (when (file-exists? path) (delete-file path)))))

  (test-assert "reports a mountpoint present in /proc/mounts"
    (with-mounts-file "/dev/sda2 /mnt ext4 rw 0 0\n"
      (lambda (path) (procfs-mounted-at? "/mnt" path))))

  (test-assert "reports #f for a mountpoint absent from /proc/mounts"
    (with-mounts-file "/dev/sda2 /mnt ext4 rw 0 0\n"
      (lambda (path) (not (procfs-mounted-at? "/other" path)))))

  (test-assert "reports a non-Latin mountpoint present in /proc/mounts"
    ;; The kernel escapes only whitespace and backslashes in
    ;; /proc/mounts, other UTF-8 bytes appear as they are.
    (with-mounts-file "/dev/sda2 /srv/苹果 ext4 rw 0 0\n" ; Chinese, apple
                                                          ; (pingguo)
      (lambda (path) (procfs-mounted-at? "/srv/苹果" path)))))

(test-group "unmount"
  (test-equal "emits a umount argv for the mountpoint"
    '(("umount" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'unmount)
       (build-filesystem) (destroy-mock state))
      (mock-state-replay state))))

(test-group "root-mount prepending"
  (define (rebasing-runtime state)
    (runtime (inherit (mock-runtime state))
             (root-mount "/target")
             (destroy? #t)))

  (test-equal "mount rebases the declared mountpoint under runtime-root-mount"
    '(("mkdir" "-p" "/target/boot")
      ("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2" "/target/boot"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:mountpoint "/boot")
       (rebasing-runtime state))
      (mock-state-replay state)))

  (test-equal "the layout root \"/\" mounts at runtime-root-mount itself"
    '(("mkdir" "-p" "/target")
      ("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2" "/target"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:mountpoint "/")
       (rebasing-runtime state))
      (mock-state-replay state)))

  (test-equal "a non-Latin mountpoint is rebased byte-exact"
    '(("mkdir" "-p" "/target/srv/яблоко")  ; Russian, apple (yabloko)
      ("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2"
       "/target/srv/яблоко"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:mountpoint "/srv/яблоко")
       (rebasing-runtime state))
      (mock-state-replay state)))

  (test-equal "unmount rebases the mountpoint the same way"
    '(("umount" "/target/boot"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'unmount)
       (build-filesystem #:mountpoint "/boot")
       (rebasing-runtime state))
      (mock-state-replay state))))

(test-end "types/filesystem")
