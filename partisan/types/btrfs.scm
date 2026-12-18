;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types btrfs)
  #:use-module (partisan errors)
  #:use-module (partisan introspection)
  #:use-module (partisan log)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:use-module (partisan topology)
  #:use-module (partisan types filesystem)
  #:use-module (partisan types btrfs errors)
  #:use-module (partisan tools btrfs-progs)
  #:use-module ((partisan tools coreutils)
                #:select (make-directory*!))
  #:use-module ((partisan tools util-linux)
                #:select (mount! umount!))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (btrfs-subvolume
            btrfs-subvolume?
            btrfs-subvolume-schema
            btrfs-subvolume-name
            btrfs-subvolume-device
            btrfs-subvolume-path
            btrfs-subvolume-mountpoint
            btrfs-subvolume-mount-options
            btrfs-subvolume-create-mountpoint?

            btrfs-subvolume-storage

            subvolumes-match-their-filesystem))

;;;
;;; Schema.
;;;

(define-schema <btrfs-subvolume> btrfs-subvolume
  make-btrfs-subvolume btrfs-subvolume?

  btrfs-subvolume-schema
  #:summary btrfs-subvolume-summary
  (name btrfs-subvolume-name %string
        "Identifier carried by cross-node dependency edges.")
  (device btrfs-subvolume-device %absolute-file-name
          "Block device of the enclosing btrfs filesystem; must equal \
its @code{device}.")
  (subvolume-path btrfs-subvolume-path %relative-file-name
                  "Path relative to the btrfs top level, such as \
@code{\"@@home\"}, passed as the @code{subvol=} mount option.")
  (mountpoint btrfs-subvolume-mountpoint (maybe %absolute-file-name)
              "Where to mount the subvolume, or @code{%unset} to create it \
without mounting it."
              (default %unset))
  (mount-options btrfs-subvolume-mount-options (list-of %argument)
                 "Options passed to @command{mount -o} after @code{subvol=}, \
such as @code{(\"compress=zstd\" \"noatime\")}."
                 (default '()))
  (create-mount-point? btrfs-subvolume-create-mountpoint? %boolean
                       "Whether the mount channel should @code{mkdir \
-p} the mountpoint before mounting."
                       (default #t)))

;; Return the cells 'parti explain' prints on SELF's heading line.
(define (btrfs-subvolume-summary self)
  (define mountpoint (btrfs-subvolume-mountpoint self))
  (list (summary-text '(subvolume-path) (btrfs-subvolume-path self))
        (summary-text '(mountpoint)
                      (if (unset? mountpoint) "" mountpoint))))

;; Mount the top level by its fixed identifier 5 (btrfs(5)).
(define %top-level-mount-options "subvolid=5")

(define (create-subvolume! self runtime)
  (call-with-scratch-mount
   runtime (btrfs-subvolume-device self) "btrfs"
   (lambda (directory)
     (btrfs-subvolume-create!
      runtime (string-append directory "/" (btrfs-subvolume-path self))))
   #:options %top-level-mount-options))

(define (observe-subvolume-path runtime path)
  (if (btrfs-subvolume-present? runtime path)
      'subvolume
      (match ((runtime-exec runtime) "test" "-e" path)
        (0 'other)
        (_ 'absent))))

(define (btrfs-subvolume-plan self context runtime)
  (define device (btrfs-subvolume-device self))
  (define path (btrfs-subvolume-path self))
  (define (observed)
    (if (context-fresh? context device)
        'absent
        (call-with-observation-mount
         runtime device "btrfs" (string-append "/" path)
         (lambda (directory)
           (observe-subvolume-path runtime
                                   (string-append directory "/" path))))))
  (match (observed)
    ('subvolume (values '() context))
    ('other (raise-exception (subvolume-path-occupied-error device path)))
    ('absent
     (values (list (step (kind 'create)
                         (device device)
                         (summary (format #f "create btrfs subvolume ~a \
on ~a" path device))
                         (run (lambda (runtime)
                                (create-subvolume! self runtime)))))
             context))))

(define (subvolume-mount-options-string self)
  (string-join (cons (string-append "subvol=" (btrfs-subvolume-path self))
                     (btrfs-subvolume-mount-options self))
               ","))

(define (btrfs-subvolume-mount self runtime)
  (define declared (btrfs-subvolume-mountpoint self))

  (define (attach)
    (define target (prepend-root-mount (runtime-root-mount runtime)
                                       declared))
    (unless (procfs-mounted-at? target "/proc/mounts"
                                (runtime-read-file runtime))
      (when (btrfs-subvolume-create-mountpoint? self)
        (make-directory*! runtime target))
      (mount! runtime (btrfs-subvolume-device self) target
              #:type "btrfs"
              #:options (subvolume-mount-options-string self))))

  (unless (unset? declared)
    (attach)))

(define (btrfs-subvolume-unmount self runtime)
  (define declared (btrfs-subvolume-mountpoint self))
  (unless (unset? declared)
    (umount! runtime
             (prepend-root-mount (runtime-root-mount runtime) declared))))

(define (btrfs-subvolume-introspect facts runtime)
  (define reference-name (block-device-reference-name facts))
  (define device-path (block-device-facts-device facts))
  (define root (runtime-root-mount runtime))

  (define subvolume-mounts
    (filter-map
     (lambda (candidate)
       (define relative-path
         (procfs-subvolume-path candidate "/proc/mounts"
                                (runtime-read-file runtime)))
       (define rebased (rebase-mountpoint candidate root))
       (and relative-path rebased (cons relative-path rebased)))
     (block-device-facts-mountpoints facts)))

  (and (equal? (block-device-facts-filesystem-type facts) "btrfs")
       (pair? subvolume-mounts)
       (filesystem
        (name (string-append reference-name "-fs"))
        (device device-path)
        (format 'btrfs)
        (subvolumes
         (map (match-lambda
                ((relative-path . rebased)
                 (btrfs-subvolume
                  (name (string-append reference-name "-"
                                       relative-path))
                  (device device-path)
                  (subvolume-path relative-path)
                  (mountpoint rebased))))
              subvolume-mounts)))))

;;;
;;; Storage.
;;;

(define btrfs-subvolume-storage
  (storage
   (schema btrfs-subvolume-schema)
   (actions (list (storage-action 'mount btrfs-subvolume-mount)
                  (storage-action 'unmount btrfs-subvolume-unmount)))
   (specs (list (storage-spec 'introspect btrfs-subvolume-introspect)
                (storage-spec 'plan btrfs-subvolume-plan)))
   (tools (list (cons 'apply '("mktemp" "mount" "umount" "rmdir" "btrfs"
                               "test"))
                (cons 'mount '("mount" "mkdir"))
                (cons 'unmount '("umount"))))
   (mount-path (lambda (self)
                 (define declared (btrfs-subvolume-mountpoint self))
                 (and (not (unset? declared)) declared)))))

;; Raise when NODE's subvolumes are on a non-btrfs format, are not
;; <btrfs-subvolume> records, or name a device other than NODE's.
(define (assert-filesystem-subvolumes-well-formed! node)
  (define subvolumes (filesystem-subvolumes node))

  (unless (null? subvolumes)
    (unless (eq? (filesystem-format node) 'btrfs)
      (raise-exception
       (subvolumes-on-non-btrfs-error (filesystem-name node)
                                      (filesystem-format node))))

    (for-each
     (lambda (child)
       (unless (btrfs-subvolume? child)
         (raise-exception (filesystem-non-subvolume-child-error child)))

       (unless (string=? (btrfs-subvolume-device child)
                         (filesystem-device node))
         (raise-exception
          (subvolume-device-mismatch-error
           (btrfs-subvolume-name child)
           (btrfs-subvolume-device child)
           (filesystem-device node)))))
     subvolumes)))

(define-invariant subvolumes-match-their-filesystem
  (lambda (layout)
    (for-each assert-filesystem-subvolumes-well-formed!
              (filter filesystem? (collect-nodes layout)))))
