;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types filesystem)
  #:use-module ((partisan errors)
                #:select (unreadable-device? unreadable-device-device))
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types filesystem)
  #:use-module ((tests helpers runtime)
                #:select (capture-yields destroy-mock blkid-of))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module ((srfi srfi-1) #:select (append-map last remove))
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

(define* (plan-filesystem self runtime #:optional (context (plan-context)))
  (receive (steps context)
      ((storage-specs-ref filesystem-storage 'plan) self context runtime)
    steps))

(define (kinds steps) (map step-kind steps))

(define (lsblk? command) (string=? "lsblk" (car command)))

(define (commands-on-blank self)
  (append-map step-commands (plan-filesystem self (mock-runtime (mock-state)))))

(define (probed-runtime fields)
  (mock-runtime (mock-state) #:capture-returns (capture-yields fields)))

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
    'filesystem (storage-selector filesystem-storage)))

(test-group "plan"
  (test-equal "a blank device is wiped and formatted"
    '((create)
      ((("wipefs" "-a" "/dev/sda2") ("mkfs.ext4" "-F" "/dev/sda2")))
      (("blkid" "-p" "-o" "export" "/dev/sda2")
       ("cmp" "-s" "-n" "1048576" "/dev/sda2" "/dev/zero")))
    (receive (state) (mock-state)
      (define steps (plan-filesystem (build-filesystem) (mock-runtime state)))
      (list (kinds steps) (map step-commands steps)
            (remove lsblk? (mock-state-replay state)))))

  (test-equal "vfat is formatted with mkfs.vfat -F 32"
    '(("wipefs" "-a" "/dev/sda1") ("mkfs.vfat" "-F" "32" "/dev/sda1"))
    (commands-on-blank (build-filesystem #:format 'vfat
                                         #:device "/dev/sda1")))

  (test-equal "uuid pins the ext4 identity with -U"
    '("mkfs.ext4" "-F" "-U" "12345678-1234-1234-1234-123456789abc"
      "/dev/sda2")
    (last (commands-on-blank
           (build-filesystem
            #:uuid "12345678-1234-1234-1234-123456789abc"))))

  (test-equal "uuid pins the vfat volume identifier with -i"
    '("mkfs.vfat" "-F" "32" "-i" "1234ABCD" "/dev/sda1")
    (last (commands-on-blank
           (build-filesystem #:format 'vfat #:device "/dev/sda1"
                             #:uuid "1234ABCD"))))

  (test-equal "mkfs-options are appended verbatim before the device"
    '("mkfs.ext4" "-F" "-E" "hash_seed=99999999-8888-7777-6666-555555555555"
      "/dev/sda2")
    (last (commands-on-blank
           (build-filesystem
            #:mkfs-options
            '("-E" "hash_seed=99999999-8888-7777-6666-555555555555")))))

  (test-equal "a non-Latin device and label reach mkfs byte-exact"
    '("mkfs.ext4" "-F" "-L" "ვაშლი"     ; Georgian, apple (vashli)
      "/dev/disk/by-partlabel/تفاح")    ; Arabic, apple (tuffah)
    (last (commands-on-blank
           (build-filesystem #:device "/dev/disk/by-partlabel/تفاح"
                             #:mkfs-options '("-L" "ვაშლი")))))

  (test-equal "a device already formatted as declared plans nothing"
    '()
    (plan-filesystem (build-filesystem)
                     (probed-runtime "TYPE=ext4\nUUID=abc\n")))

  (test-equal "a FAT volume identifier matches whatever its notation"
    '()
    (plan-filesystem (build-filesystem #:format 'vfat #:uuid "1234ABCD")
                     (probed-runtime "TYPE=vfat\nUUID=1234-abcd\n")))

  (test-equal "a pinned uuid that differs is destroyed"
    '(destroy)
    (kinds (plan-filesystem
            (build-filesystem #:uuid "12345678-1234-1234-1234-123456789abc")
            (probed-runtime
             "TYPE=ext4\nUUID=00000000-0000-0000-0000-000000000000\n"))))

  (test-assert "another signature is destroyed, and the step says which"
    (match (plan-filesystem (build-filesystem)
                            (probed-runtime "TYPE=xfs\nUUID=abc\n"))
      ((step)
       (and (eq? 'destroy (step-kind step))
            (string-contains (step-summary step) "a xfs signature")))))

  (test-equal "data with no signature is destroyed"
    '(destroy)
    (kinds (plan-filesystem (build-filesystem)
                            (mock-runtime (mock-state)
                                          #:exec-returns (const 1)))))

  (test-equal "content the plan makes from scratch is not probed"
    '((create) ())
    (receive (state) (mock-state)
      (define steps
        (plan-filesystem (build-filesystem) (mock-runtime state)
                         (context-mark-fresh (plan-context) "/dev/sda2")))
      (list (kinds steps) (mock-state-replay state))))

  (test-equal "a partition is marked pending before it is formatted"
    '(("libparted" "commit" "/dev/sda" "name 2 \"partisan-pending-2\"")
      ("wipefs" "-a" "/dev/sda2")
      ("mkfs.ext4" "-F" "/dev/sda2"))
    (append-map step-commands
                (plan-filesystem (build-filesystem)
                                 (mock-runtime (mock-state))
                                 (context-add-partition (plan-context)
                                                        "/dev/sda2"
                                                        "/dev/sda" 2 "root"))))

  (test-assert "a mounted device is not formatted"
    (guard (exception ((device-in-use-error? exception)
                       (string=? "/dev/sda2"
                                 (device-in-use-device exception))))
      (plan-filesystem
       (build-filesystem)
       (mock-runtime (mock-state)
                     #:capture-returns
                     (match-lambda
                       (("lsblk" . _)
                        (values 0 "{\"blockdevices\":[{\"path\":\
\"/dev/sda2\",\"mountpoints\":[\"/\"]}]}" ""))
                       (_ (values 0 "TYPE=xfs\n" "")))))
      #f)))

(test-group "mount"
  (test-equal "first mount of an absent device: mkdir + mount"
    '(("mkdir" "-p" "/mnt")
      ("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem)
       (destroy-mock state #:root-mount "/"))
      (mock-state-replay state)))

  (test-equal "create-mount-point? #f omits the mkdir"
    '(("mount" "-t" "ext4" "-o" "defaults" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:create-mount-point? #f)
       (destroy-mock state #:root-mount "/"))
      (mock-state-replay state)))

  (test-equal "mount-options are joined with commas"
    '(("mkdir" "-p" "/mnt")
      ("mount" "-t" "ext4" "-o" "noatime,nodiratime" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'mount)
       (build-filesystem #:mount-options '("noatime" "nodiratime"))
       (destroy-mock state #:root-mount "/"))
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

(test-group "probe-signature"
  ;; blkid(8) exits 2 both when it finds nothing and when it can't read
  ;; the device but only the latter prints to standard error.
  (test-equal "blkid finding nothing reads as no signature"
    'none
    (probe-signature (mock-runtime (mock-state)
                                   #:capture-returns
                                   (lambda (command) (values 2 "" "")))
                     "/dev/sda1"))

  (test-assert "blkid failing to read raises &unreadable-device"
    (guard (exception ((unreadable-device? exception)
                       (string=? "/dev/sda1"
                                 (unreadable-device-device exception))))
      (probe-signature
       (mock-runtime (mock-state)
                     #:capture-returns
                     (lambda (command)
                       (values 2 ""
                               "blkid: error: /dev/sda1: Permission denied\n")))
       "/dev/sda1")
      #f)))

(test-group "unmount"
  (test-equal "emits a umount argv for the mountpoint"
    '(("umount" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref filesystem-storage 'unmount)
       (build-filesystem) (destroy-mock state #:root-mount "/"))
      (mock-state-replay state))))

(test-group "root-mount prepending"
  (define (rebasing-runtime state)
    (runtime (inherit (mock-runtime state))
             (root-mount "/target")))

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
