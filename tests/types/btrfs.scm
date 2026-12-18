;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types btrfs)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan topology)
  #:use-module (partisan types btrfs)
  #:use-module (partisan types btrfs errors)
  #:use-module (partisan types disk)
  #:use-module (partisan types filesystem)
  #:use-module (partisan types gpt)
  #:use-module (partisan types partition)
  #:use-module (partisan types swap)
  #:use-module ((tests helpers runtime)
                #:select (destroy-mock mount-targets))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (ice-9 match)
  #:use-module ((srfi srfi-1) #:hide (partition))
  #:use-module (srfi srfi-64))

(define (build-subvolume . extras)
  (apply
   (lambda* (#:key (name "home-subvolume")
                   (device "/dev/sda2")
                   (subvolume-path "@home")
                   (mountpoint "/home")
                   (mount-options '())
                   (create-mount-point? #t))
     (btrfs-subvolume (name name) (device device)
                      (subvolume-path subvolume-path)
                      (mountpoint mountpoint)
                      (mount-options mount-options)
                      (create-mount-point? create-mount-point?)))
   extras))

(define* (create-captures #:key (show-exit 1) (mktemp-exit 0))
  (lambda (command)
    (match command
      (("mktemp" "-d")
       (values mktemp-exit "/tmp/partisan-test-scratch\n" ""))
      (("btrfs" "subvolume" "show" _)
       (values show-exit "" ""))
      (_ (values 0 "" "")))))

(define (path-absent-execs command)
  (match command
    (("test" "-e" _) 1)
    (_ 0)))

(define (mountinfo-reader mountinfo)
  (match-lambda
    ("/proc/self/mountinfo" mountinfo)
    (_ #f)))

(define (isolated-observation mountinfo)
  (define isolated (make-variable #f))
  (receive (state) (mock-state)
    (plan-subvolume (build-subvolume)
                    (runtime
                     (inherit (mock-runtime state
                                            #:read-file-returns
                                            (mountinfo-reader mountinfo)
                                            #:capture-returns
                                            (create-captures #:show-exit 0)))
                     (isolate (lambda (thunk)
                                (variable-set! isolated #t)
                                (thunk)))))
    (list (variable-ref isolated) (mock-state-replay state))))

(define* (plan-subvolume self runtime #:optional (context (plan-context)))
  (receive (steps context)
      ((storage-specs-ref btrfs-subvolume-storage 'plan) self context runtime)
    steps))

(test-begin "types/btrfs")

(test-group "schema"
  (test-assert "rejects a relative mountpoint"
    (guard (exn ((field-type-violation? exn) #t))
      (build-subvolume #:mountpoint "home")
      #f))

  (test-assert "rejects a non-string subvolume path"
    (guard (exn ((field-type-violation? exn) #t))
      (build-subvolume #:subvolume-path 'home)
      #f))

  (test-assert "accepts a subvolume with no mountpoint"
    (btrfs-subvolume? (build-subvolume #:mountpoint %unset)))

  (test-equal "keeps a non-Latin name"
    "ბანანი"                            ; Georgian, banana (banani)
    (btrfs-subvolume-name (build-subvolume #:name "ბანანი")))

  (test-assert "rejects an absolute subvolume path"
    (guard (exn ((field-type-violation? exn) #t))
      (build-subvolume #:subvolume-path "/@home")
      #f))

  (test-equal "normalizes the name to NFC"
    "p\u00eache"                       ; French, peach, precomposed ê (NFC)
    (btrfs-subvolume-name
     (build-subvolume #:name "pe\u0302che"))) ; French, peach, decomposed ê
                                              ; (NFD)

  (test-equal "keeps a decomposed subvolume path and mount options as written"
    '("@pe\u0302che"                   ; French, peach, decomposed ê (NFD)
      ("subvol=@pe\u0302che"))
    (receive (subvolume)
        (build-subvolume #:subvolume-path "@pe\u0302che"
                         #:mount-options '("subvol=@pe\u0302che"))
      (list (btrfs-subvolume-path subvolume)
            (btrfs-subvolume-mount-options subvolume)))))

(test-group "plan"
  (test-equal "a missing subvolume is looked for read-only, then created"
    '(((create))
      (("mktemp" "-d")
       ("mount" "-t" "btrfs" "-o" "ro,nologreplay,subvolid=5"
        "/dev/sda2" "/tmp/partisan-test-scratch")
       ("btrfs" "subvolume" "show" "/tmp/partisan-test-scratch/@home")
       ("test" "-e" "/tmp/partisan-test-scratch/@home")
       ("umount" "/tmp/partisan-test-scratch")
       ("rmdir" "/tmp/partisan-test-scratch"))
      (("mount" "-t" "btrfs" "-o" "subvolid=5"
        "/dev/sda2" "/tmp/partisan-scratch")
       ("btrfs" "subvolume" "create" "/tmp/partisan-scratch/@home")
       ("umount" "/tmp/partisan-scratch")
       ("rmdir" "/tmp/partisan-scratch")))
    (receive (state) (mock-state)
      (define steps
        (plan-subvolume (build-subvolume)
                        (mock-runtime state
                                      #:exec-returns path-absent-execs
                                      #:capture-returns (create-captures))))
      (list (list (map step-kind steps))
            (mock-state-replay state)
            (append-map step-commands steps))))

  (test-equal "a non-Latin subvolume path and device reach btrfs byte-exact"
    '("btrfs" "subvolume" "create"
      "/tmp/partisan-scratch/@манго")      ; Russian, mango (mango)
    (find (lambda (command) (equal? "btrfs" (car command)))
          (append-map step-commands
                      (plan-subvolume
                       (build-subvolume
                        #:device "/dev/disk/by-label/苹果" ; Chinese, apple
                                                          ; (pingguo)
                        #:subvolume-path "@манго")
                       (mock-runtime (mock-state)
                                     #:exec-returns path-absent-execs
                                     #:capture-returns (create-captures))))))

  (test-equal "an existing subvolume plans nothing"
    '()
    (plan-subvolume (build-subvolume)
                    (mock-runtime (mock-state)
                                  #:capture-returns
                                  (create-captures #:show-exit 0))))

  (test-equal "a directory at the subvolume's path raises \
&subvolume-path-occupied"
    '("/dev/sda2" "@home")
    (guard (exception ((subvolume-path-occupied? exception)
                       (list (subvolume-path-occupied-device exception)
                             (subvolume-path-occupied-path exception))))
      (plan-subvolume (build-subvolume)
                      (mock-runtime (mock-state)
                                    #:capture-returns (create-captures)))))

  (test-equal "on a fresh filesystem the subvolume is created unobserved"
    '((create) ())
    (receive (state) (mock-state)
      (define steps
        (plan-subvolume (build-subvolume) (mock-runtime state)
                        (context-mark-fresh (plan-context) "/dev/sda2")))
      (list (map step-kind steps) (mock-state-replay state))))

  (test-assert "a failing mktemp raises &command-failed"
    (guard (exception ((command-failed? exception) #t))
      (plan-subvolume (build-subvolume)
                      (mock-runtime (mock-state)
                                    #:capture-returns
                                    (create-captures #:mktemp-exit 1)))
      #f))

  (test-equal "a failing observation mount raises &command-failed"
    '(("mount" "-t" "btrfs" "-o" "ro,nologreplay,subvolid=5"
       "/dev/sda2" "/tmp/partisan-test-scratch")
      32
      ("rmdir" "/tmp/partisan-test-scratch"))
    (receive (state) (mock-state)
      (guard (exception ((command-failed? exception)
                         (list (command-failed-command exception)
                               (command-failed-status exception)
                               (first (mock-state-calls state)))))
        (plan-subvolume (build-subvolume)
                        (mock-runtime state
                                      #:exec-returns
                                      (match-lambda
                                        (("mount" . _) 32)
                                        (command (path-absent-execs command)))
                                      #:capture-returns (create-captures))))))

  (test-equal "the top level mounted whole is observed where it is"
    '(("btrfs" "subvolume" "show" "/mnt/@home"))
    (receive (state) (mock-state)
      (plan-subvolume (build-subvolume)
                      (mock-runtime state
                                    #:read-file-returns
                                    (mountinfo-reader
                                     "36 1 8:2 / /mnt rw,relatime shared:1 \
- btrfs /dev/sda2 rw,space_cache=v2\n")
                                    #:capture-returns
                                    (create-captures #:show-exit 0)))
      (mock-state-replay state)))

  (test-equal "a subvolume mounted read-write leads to an isolated \
read-write mount of the top level"
    '(#t
      (("mktemp" "-d")
       ("mount" "-t" "btrfs" "-o" "subvolid=5"
        "/dev/sda2" "/tmp/partisan-test-scratch")
       ("btrfs" "subvolume" "show" "/tmp/partisan-test-scratch/@home")
       ("umount" "/tmp/partisan-test-scratch")
       ("rmdir" "/tmp/partisan-test-scratch")))
    (isolated-observation
     "36 1 8:2 /@root / rw,relatime shared:1 - btrfs /dev/sda2 rw\n"))

  (test-equal "a top level whose subvolume path is mounted over is \
observed in isolation"
    #t
    (car (isolated-observation
          "36 1 8:2 / /mnt rw shared:1 - btrfs /dev/sda2 rw
37 36 0:40 / /mnt/@home rw shared:2 - tmpfs none rw\n")))

  ;; After 'mount --move', a line can come before the mount it lies on.
  (test-equal "a mount listed before the top level still hides it"
    #t
    (car (isolated-observation
          "37 36 0:40 / /mnt/@home rw shared:2 - tmpfs none rw
36 1 8:2 / /mnt rw shared:1 - btrfs /dev/sda2 rw\n")))

  (test-equal "a mount whose parent is another mount does not hide the top level"
    #f
    (car (isolated-observation
          "36 1 8:2 / /mnt rw shared:1 - btrfs /dev/sda2 rw
37 36 0:40 / /mnt/@root rw shared:2 - tmpfs none rw
38 1 0:41 / /mnt/@home rw shared:3 - tmpfs none rw\n")))

  (test-equal "a read-only mounted file system gets a read-only mount"
    '(#f "ro,nologreplay,subvolid=5")
    (match (isolated-observation
            "36 1 8:2 /@root / ro shared:1 - btrfs /dev/sda2 ro\n")
      ((isolated? (_ ("mount" "-t" "btrfs" "-o" options . _) . _))
       (list isolated? options))))

  (test-equal "the device is matched through its resolved link"
    '(("btrfs" "subvolume" "show" "/mnt/@home"))
    (receive (state) (mock-state)
      (plan-subvolume (build-subvolume #:device "/dev/disk/by-id/ata-mango")
                      (mock-runtime state
                                    #:read-file-returns
                                    (mountinfo-reader
                                     "36 1 8:2 / /mnt rw shared:1 \
- btrfs /dev/sda2 rw\n")
                                    #:resolve-path-returns
                                    (match-lambda
                                      ("/dev/disk/by-id/ata-mango" "/dev/sda2")
                                      (path path))
                                    #:capture-returns
                                    (create-captures #:show-exit 0)))
      (mock-state-replay state))))

(test-group "mount"
  (test-equal "synthesizes subvol= and rebases under runtime-root-mount"
    '(("mkdir" "-p" "/mnt/home")
      ("mount" "-t" "btrfs" "-o" "subvol=@home"
       "/dev/sda2" "/mnt/home"))
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'mount)
       (build-subvolume) (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "declared options follow the subvol= option"
    '(("mkdir" "-p" "/mnt/home")
      ("mount" "-t" "btrfs" "-o" "subvol=@home,compress=zstd,noatime"
       "/dev/sda2" "/mnt/home"))
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'mount)
       (build-subvolume #:mount-options '("compress=zstd" "noatime"))
       (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "non-Latin subvolume path, options and mountpoint are kept"
    '(("mkdir" "-p" "/mnt/srv/تفاح")      ; Arabic, apple (tuffah)
      ("mount" "-t" "btrfs" "-o"
       "subvol=@манго,noatime"            ; Russian, mango (mango)
       "/dev/sda2" "/mnt/srv/تفاح"))
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'mount)
       (build-subvolume #:subvolume-path "@манго"
                        #:mountpoint "/srv/تفاح"
                        #:mount-options '("noatime"))
       (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "a mountpoint of \"/\" lands on the root-mount itself"
    '(("mkdir" "-p" "/mnt")
      ("mount" "-t" "btrfs" "-o" "subvol=@" "/dev/sda2" "/mnt"))
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'mount)
       (build-subvolume #:subvolume-path "@" #:mountpoint "/")
       (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "create-mount-point? #f skips the mkdir"
    '(("mount" "-t" "btrfs" "-o" "subvol=@home"
       "/dev/sda2" "/mnt/home"))
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'mount)
       (build-subvolume #:create-mount-point? #f)
       (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "a subvolume with no mountpoint emits nothing"
    '()
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'mount)
       (build-subvolume #:mountpoint %unset)
       (mock-runtime state))
      (mock-state-replay state))))

(test-group "unmount"
  (test-equal "unmounts the rebased mountpoint"
    '(("umount" "/mnt/home"))
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'unmount)
       (build-subvolume) (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "a subvolume with no mountpoint emits nothing"
    '()
    (receive (state) (mock-state)
      ((storage-actions-ref btrfs-subvolume-storage 'unmount)
       (build-subvolume #:mountpoint %unset)
       (mock-runtime state))
      (mock-state-replay state))))

(test-group "procfs-subvolume-path"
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

  (test-equal "a subvol= option reads back without its leading slash"
    "@home"
    (with-mounts-file "/dev/sda2 /home btrfs \
rw,noatime,compress=zstd:3,subvolid=257,subvol=/@home 0 0\n"
      (lambda (path) (procfs-subvolume-path "/home" path))))

  (test-equal "a subvol= option spelled without a slash reads back as is"
    "@home"
    (with-mounts-file "/dev/sda2 /home btrfs \
rw,subvol=@home 0 0\n"
      (lambda (path) (procfs-subvolume-path "/home" path))))

  (test-equal "a non-Latin subvol= option reads back as is"
    "@манго"                            ; Russian, mango (mango)
    (with-mounts-file "/dev/sda2 /srv/تفاح btrfs \
rw,subvol=/@манго 0 0\n"                 ; Arabic, apple (tuffah)
      (lambda (path) (procfs-subvolume-path "/srv/تفاح" path))))

  (test-assert "the top level (subvol=/) is not a subvolume mount"
    (with-mounts-file "/dev/sda2 /data btrfs \
rw,subvolid=5,subvol=/ 0 0\n"
      (lambda (path) (not (procfs-subvolume-path "/data" path)))))

  (test-assert "a mount without a subvol option is not a subvolume mount"
    (with-mounts-file "/dev/sda2 /home ext4 rw,relatime 0 0\n"
      (lambda (path) (not (procfs-subvolume-path "/home" path)))))

  (test-assert "an absent mountpoint is not a subvolume mount"
    (with-mounts-file "/dev/sda2 /home btrfs rw,subvol=/@home 0 0\n"
      (lambda (path) (not (procfs-subvolume-path "/srv" path))))))

;;; A subvolume-rooted layout: the ESP is deliberately declared before
;;; the btrfs system partition, and the btrfs filesystem declares no
;;; mountpoint of its own: "/" belongs to the @ subvolume.
(define (subvolume-rooted-layout)
  (layout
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
           (name "esp") (number 1)
           (start-sector 2048) (end-sector 526335)
           (filesystem-type-name "fat32") (flags '(esp boot))
           (content
            (filesystem
             (name "esp-fs") (device "/dev/sda1")
             (format 'vfat) (mountpoint "/boot/efi"))))
          (partition
           (name "system") (number 2)
           (start-sector 526336) (end-sector 1048575)
           (filesystem-type-name "btrfs")
           (content
            (filesystem
             (name "system-fs") (device "/dev/sda2")
             (format 'btrfs)
             (subvolumes
              (list
               (build-subvolume #:name "root-subvolume"
                                #:subvolume-path "@"
                                #:mountpoint "/")
               (build-subvolume #:name "home-subvolume"
                                #:subvolume-path "@home"
                                #:mountpoint "/home")))))))))))))))

(test-group "walk ordering"
  (test-equal "'mount attaches \"/\" first, whatever the declaration order"
    '("/mnt" "/mnt/home" "/mnt/boot/efi")
    (receive (state) (mock-state)
      (walk (subvolume-rooted-layout) (mock-runtime state) 'mount)
      (mount-targets (mock-state-replay state))))

  (test-equal "'unmount detaches the deepest mountpoint first"
    '("/mnt/boot/efi" "/mnt/home" "/mnt")
    (receive (state) (mock-state)
      (walk (subvolume-rooted-layout) (mock-runtime state) 'unmount)
      (mount-targets (mock-state-replay state)))))

(test-group "validation"
  (test-assert "a subvolume rooted layout satisfies every invariant"
    (validate-layout (subvolume-rooted-layout)))

  (test-assert "subvolumes on a non btrfs format are refused"
    (guard (exn ((subvolumes-on-non-btrfs? exn)
                 (and (string=? "bad-fs"
                                (subvolumes-on-non-btrfs-name exn))
                      (eq? 'ext4 (subvolumes-on-non-btrfs-format exn)))))
      ((invariant-procedure subvolumes-match-their-filesystem)
       (layout
        (disks
         (list
          (disk (name "main") (device "/dev/sda")
                (content
                 (filesystem
                  (name "bad-fs") (device "/dev/sda1")
                  (format 'ext4) (mountpoint "/")
                  (subvolumes (list (build-subvolume
                                     #:device "/dev/sda1"))))))))))
      #f))

  (test-assert "a non subvolume element in the subvolumes list is refused"
    (guard (exn ((filesystem-non-subvolume-child? exn)
                 (swap? (filesystem-non-subvolume-child-value exn))))
      ((invariant-procedure subvolumes-match-their-filesystem)
       (layout
        (disks
         (list
          (disk (name "main") (device "/dev/sda")
                (content
                 (filesystem
                  (name "system-fs") (device "/dev/sda1")
                  (format 'btrfs)
                  (subvolumes (list (swap (name "stray")
                                          (device "/dev/sda1")))))))))))
      #f))

  (test-assert "a subvolume on another device is refused"
    (guard (exn ((subvolume-device-mismatch? exn)
                 (and (string=? "home-subvolume"
                                (subvolume-device-mismatch-subvolume-name
                                 exn))
                      (string=? "/dev/sdb1"
                                (subvolume-device-mismatch-subvolume-device
                                 exn))
                      (string=? "/dev/sda1"
                                (subvolume-device-mismatch-filesystem-device
                                 exn)))))
      ((invariant-procedure subvolumes-match-their-filesystem)
       (layout
        (disks
         (list
          (disk (name "main") (device "/dev/sda")
                (content
                 (filesystem
                  (name "system-fs") (device "/dev/sda1")
                  (format 'btrfs)
                  (subvolumes (list (build-subvolume
                                     #:device "/dev/sdb1"))))))))))
      #f)))

(test-end "types/btrfs")
