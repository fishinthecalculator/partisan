;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types filesystem)
  #:use-module (partisan errors)
  #:use-module (partisan introspection)
  #:use-module (partisan log)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan topology)
  #:use-module (partisan storage)
  #:use-module ((partisan utils) #:select (read-file))
  #:use-module (partisan tools coreutils)
  #:use-module (partisan tools util-linux)
  #:use-module (partisan tools e2fsprogs)
  #:use-module (partisan tools xfsprogs)
  #:use-module (partisan tools btrfs-progs)
  #:use-module (partisan tools dosfstools)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-14)
  #:export (filesystem
            filesystem?
            filesystem-schema
            filesystem-name
            filesystem-device
            filesystem-format
            filesystem-mountpoint
            filesystem-mount-options
            filesystem-needed-for-boot?
            filesystem-check?
            filesystem-create-mountpoint?
            filesystem-uuid
            filesystem-mkfs-options
            filesystem-swapfiles
            filesystem-subvolumes

            %uuid-string

            canonical-uuid
            prepend-root-mount
            procfs-mounted-at?
            procfs-subvolume-path
            scratch-directory

            filesystem-storage

            &destructive-format-refused
            make-destructive-format-refused
            destructive-format-refused?
            destructive-format-refused-device

            &temporary-directory-creation-failed
            make-temporary-directory-creation-failed
            temporary-directory-creation-failed?
            temporary-directory-creation-failed-device

            &root-mountpoint-violation
            make-root-mountpoint-violation
            root-mountpoint-violation?
            root-mountpoint-violation-count
            root-mountpoint-violation-mountpoints

            exactly-one-root-mountpoint))

;;;
;;; <filesystem>: a formatted filesystem on a backing device.
;;;

(define-exception-type &destructive-format-refused &partisan-error
  make-destructive-format-refused destructive-format-refused?
  (device destructive-format-refused-device))

;; Return a compound exception for @code{create} invoked on a runtime
;; that is not authorised for destructive operations.
(define (destructive-format-error device)
  (make-exception
   (make-destructive-format-refused device)
   (make-exception-with-message
    (format #f "refusing to format ~a: \
runtime not authorised for destructive operations"
            device))
   (make-exception-with-origin 'partisan)))

(define-exception-type &temporary-directory-creation-failed
  &partisan-error
  make-temporary-directory-creation-failed
  temporary-directory-creation-failed?
  (device temporary-directory-creation-failed-device))

;; Return a compound exception for a @command{mktemp -d} that failed
;; while preparing the scratch mount of DEVICE.
(define (temporary-directory-creation-error device)
  (make-exception
   (make-temporary-directory-creation-failed device)
   (make-exception-with-message
    (format #f "mktemp -d failed while preparing the scratch mount \
of ~a"
            device))
   (make-exception-with-origin 'partisan)))

(define-exception-type &root-mountpoint-violation &partisan-error
  make-root-mountpoint-violation root-mountpoint-violation?
  (count        root-mountpoint-violation-count)
  (mountpoints  root-mountpoint-violation-mountpoints))

;; Return the exception for a layout without exactly one "/" mountpoint.
;; NAMES lists the 'name' of each of the COUNT matches.
(define (root-mountpoint-error count names)
  (make-exception
   (make-root-mountpoint-violation count names)
   (make-exception-with-message
    (format #f "layout must declare exactly one node mounted \
at \"/\", found ~a~a"
            count
            (if (null? names)
                ""
                (format #f " (~a)" (string-join names ", ")))))
   (make-exception-with-origin 'partisan)))

;;;
;;; Filesystem identity field types.
;;;
;;; Pinning what mkfs would randomize makes runs of a layout byte-comparable,
;;; as in Guix's reproducible partition images.
;;;

;; Return @code{#t} when CHARACTER is one of @code{0-9a-fA-F}.
(define (hexadecimal-digit? character)
  (char-set-contains? char-set:hex-digit character))

;; Return @code{#t} when VALUE is an RFC-4122 UUID string: five groups
;; of hexadecimal digits shaped @code{8-4-4-4-12}.
(define (uuid-string? value)
  (define (valid-at? index)
    (define character (string-ref value index))
    (if (memv index '(8 13 18 23))
        (eqv? character #\-)
        (hexadecimal-digit? character)))
  (and (string? value)
       (= 36 (string-length value))
       (every valid-at? (iota 36))))

;; Return @code{#t} when VALUE is a FAT volume identifier: eight
;; hexadecimal digits, no dashes.
(define (volume-identifier-string? value)
  (and (string? value)
       (= 8 (string-length value))
       (string-every hexadecimal-digit? value)))

;; A strict RFC-4122 UUID string.  Exported so (partisan types swap)
;; can reuse it for mkswap --uuid.
(define %uuid-string
  (field-type
   (name 'uuid-string)
   (sanitiser
    (lambda* (value source)
      (if (uuid-string? value)
          value
          (raise-exception
           (field-type-error %uuid-string value source)))))
   (example "12345678-1234-1234-1234-123456789abc")))

;; The identity shapes mkfs tools accept: an RFC-4122 UUID for
;; ext4/xfs/btrfs, or an eight-hexadecimal-digit volume identifier for
;; vfat.
(define %filesystem-uuid
  (field-type
   (name 'filesystem-uuid)
   (sanitiser
    (lambda* (value source)
      (if (or (uuid-string? value)
              (volume-identifier-string? value))
          value
          (raise-exception
           (field-type-error %filesystem-uuid value source)))))
   (example "12345678-1234-1234-1234-123456789abc")))

(define-schema <filesystem> filesystem make-filesystem filesystem?
               filesystem-schema
  #:summary filesystem-summary
  (name filesystem-name %string
        "Identifier carried by cross-node dependency edges.")
  (device filesystem-device %absolute-file-name
          "Absolute file name of the block device this filesystem is \
formatted onto.")
  (format filesystem-format (enumeration ext4 xfs btrfs vfat)
          "Filesystem type.  Selects the @code{mkfs.*} variant the \
create channel invokes.")
  (mountpoint filesystem-mountpoint (maybe %absolute-file-name)
              "Where to mount the filesystem, or @code{%unset} for none, as \
for a btrfs filesystem whose subvolumes are mounted instead."
              (default %unset))
  (mount-options filesystem-mount-options (list-of %argument)
                 "List of @code{mount -o} option strings.  Empty \
list means @code{defaults}."
                 (default '()))
  (needed-for-boot? filesystem-needed-for-boot? %boolean
                    "Whether the filesystem must be mounted before \
@code{/sbin/init} runs."
                    (default #f))
  (check? filesystem-check? %boolean
          "Whether the boot time fsck pass should check this filesystem."
          (default #t))
  (create-mount-point? filesystem-create-mountpoint? %boolean
                       "Whether the mount channel should @code{mkdir -p} \
the mountpoint before mounting."
                       (default #t))
  (uuid filesystem-uuid (maybe %filesystem-uuid)
        "UUID to format with, or for vfat an eight hex digit volume ID.  \
When unset, @command{mkfs} picks a random one."
        (default %unset))
  ;; Mirrors the file-system-options field of Guix' <partition> record
  ;; (gnu/image.scm), which forwards extra strings to the mkfs
  ;; tool for the same reproducibility purpose.
  (mkfs-options filesystem-mkfs-options (list-of %argument)
                "Extra arguments passed to @command{mkfs} before the device, \
such as @code{(\"-E\" \"hash_seed=…\")}."
                (default '()))
  (swapfiles filesystem-swapfiles (list-of %layout)
             "List of @code{swapfile} records backed by files on this \
filesystem."
             (default '()))
  (subvolumes filesystem-subvolumes (list-of %layout)
              "List of @code{btrfs-subvolume} records of this filesystem; \
requires @code{format} to be @code{btrfs}."
              (default '())))

;; Return the cells 'parti explain' prints on SELF's heading line.
(define (filesystem-summary self)
  (define mountpoint (filesystem-mountpoint self))
  (list (summary-text '(format) (symbol->string (filesystem-format self)))
        (summary-text '(device) (filesystem-device self))
        (summary-text '(mountpoint)
                      (if (unset? mountpoint) "" mountpoint))))

;; Format SELF's device with the mkfs runner for its 'format', as the Guix
;; installer dispatches in gnu/installer/parted.scm.
(define (dispatch-mkfs! self runtime)
  (define device (filesystem-device self))
  (define declared-uuid (filesystem-uuid self))
  (define uuid (if (unset? declared-uuid) #f declared-uuid))
  (define options (filesystem-mkfs-options self))
  (match (filesystem-format self)
    ('ext4  (mkfs-ext4!  runtime device #:uuid uuid #:options options))
    ('xfs   (mkfs-xfs!   runtime device #:uuid uuid #:options options))
    ('btrfs (mkfs-btrfs! runtime device #:uuid uuid #:options options))
    ('vfat  (mkfs-vfat!  runtime device #:uuid uuid #:options options))))

(define (canonical-uuid uuid)
  "Return UUID in lower case without dashes, so UUIDs and FAT volume IDs
compare equal across notations."
  (string-downcase
   (list->string
    (filter (lambda (character) (not (eqv? character #\-)))
            (string->list uuid)))))

;; Return #t when SELF's device already carries the declared format and,
;; if pinned, the declared UUID.
(define (filesystem-matches? self runtime)
  (define fields (blkid-fields runtime (filesystem-device self)))
  (define declared-uuid (filesystem-uuid self))
  (define (field name) (assoc-ref fields name))
  (and fields
       (equal? (field "TYPE")
               (symbol->string (filesystem-format self)))
       (or (unset? declared-uuid)
           (and (field "UUID")
                (string=? (canonical-uuid (field "UUID"))
                          (canonical-uuid declared-uuid))))))

(define %dry-run-scratch-directory "/tmp/partisan-scratch")

(define (scratch-directory runtime device)
  "Return a fresh directory to mount DEVICE at through RUNTIME, or a
placeholder on dry runs.  Raise @code{&temporary-directory-creation-failed}
when @command{mktemp} fails."
  (if (runtime-dry-run? runtime)
      %dry-run-scratch-directory
      (or (make-temporary-directory! runtime)
          (raise-exception (temporary-directory-creation-error device)))))

(define (provision-swapfiles self runtime)
  (define device (filesystem-device self))
  (define mountpoint (filesystem-mountpoint self))
  (define scratch (scratch-directory runtime device))
  (define (on-scratch file)
    (prepend-root-mount scratch (rebase-mountpoint file mountpoint)))
  (mount! runtime device scratch
          #:type (symbol->string (filesystem-format self)))
  (for-each (lambda (child)
              (match (storage-specs-ref (find-storage-for-record child)
                                        'provision)
                (#f *unspecified*)
                (provision (provision child runtime on-scratch))))
            (filesystem-swapfiles self))
  (umount! runtime scratch))

(define (filesystem-create self runtime)
  (define device (filesystem-device self))
  (unless (runtime-destroy? runtime)
    (raise-exception (destructive-format-error device)))
  (if (and (not (runtime-dry-run? runtime))
           (not (runtime-force? runtime))
           (filesystem-matches? self runtime))
      (warn "skipping format of ~a: already formatted ~a as declared"
            device (filesystem-format self))
      (dispatch-mkfs! self runtime))
  (unless (null? (filesystem-swapfiles self))
    (provision-swapfiles self runtime)))

;; Borrowed in shape from gnu/build/file-systems.scm's mount-list
;; reader and (gnu build linux-modules). Split lines on whitespace,
;; pick the second column as the mountpoint, ignore comment lines.
(define* (procfs-mounted-at? mountpoint #:optional (path "/proc/mounts"))
  "Return @code{#t} when something is mounted at MOUNTPOINT according to
PATH, a @file{/proc/mounts} file."
  (define text (read-file path))
  (define (mounted-line? line)
    (match (filter (lambda (column)
                     (not (string-null? column)))
                   (string-split line #\space))
      ((_ (? (lambda (column) (string=? column mountpoint))) . _) #t)
      (_ #f)))
  (and text
       (any mounted-line? (string-split text #\newline))))

;; Return the option strings of PATH's line whose mountpoint is MOUNTPOINT,
;; or #f.  The kernel reports every btrfs mount with a 'subvol=' option,
;; the top level as 'subvol=/'.
(define* (procfs-mount-options-at mountpoint #:optional
                                  (path "/proc/mounts"))
  (define text (read-file path))
  (define (line-options line)
    (match (filter (lambda (column)
                     (not (string-null? column)))
                   (string-split line #\space))
      ((_ (? (lambda (column) (string=? column mountpoint)))
          _ options . _)
       (string-split options #\,))
      (_ #f)))
  (and text
       (any line-options (string-split text #\newline))))

(define* (procfs-subvolume-path mountpoint #:optional
                                (path "/proc/mounts"))
  "Return the btrfs subvolume mounted at MOUNTPOINT according to PATH, a
@file{/proc/mounts} file, or @code{#f} if there is none."
  (define options (procfs-mount-options-at mountpoint path))
  (define (option-subvolume option)
    (define value (substring option (string-length "subvol=")))
    (and (not (member value '("" "/")))
         (if (string-prefix? "/" value)
             (substring value 1)
             value)))
  (and options
       (any (lambda (option)
              (and (string-prefix? "subvol=" option)
                   (option-subvolume option)))
            options)))

(define (mount-options-string options)
  (if (null? options)
      "defaults"
      (string-join options ",")))

(define (prepend-root-mount root mountpoint)
  "Return MOUNTPOINT, an absolute file name in the layout, under ROOT."
  (define trimmed-root (if (and (> (string-length root) 1)
                                (string-suffix? "/" root))
                           (string-drop-right root 1)
                           root))
  (match (list trimmed-root mountpoint)
    (("/" _) mountpoint)
    ((_ "/") trimmed-root)
    (_ (string-append trimmed-root mountpoint))))

;; Mount SELF's device at its mountpoint rebased under the runtime's root
;; mount, unless it is already mounted there.
(define (filesystem-mount self runtime)
  (define declared (filesystem-mountpoint self))
  (define device (filesystem-device self))
  (define (attach)
    (define target (prepend-root-mount (runtime-root-mount runtime) declared))
    (unless (procfs-mounted-at? target)
      (when (filesystem-create-mountpoint? self)
        (make-directory*! runtime target))
      (mount! runtime device target
              #:type (symbol->string (filesystem-format self))
              #:options (mount-options-string
                         (filesystem-mount-options self)))))
  (unless (unset? declared)
    (attach)))

;; Unmount SELF's mountpoint, rebased like 'filesystem-mount' does.
(define (filesystem-unmount self runtime)
  (define declared (filesystem-mountpoint self))
  (unless (unset? declared)
    (umount! runtime
             (prepend-root-mount (runtime-root-mount runtime) declared))))

;; Filesystem types partisan.  Kept in sync with the
;; (enumeration ext4 xfs btrfs vfat) on the schema's format field.
(define %introspectable-filesystem-types '("ext4" "xfs" "btrfs" "vfat"))

(define (filesystem-introspect facts runtime)
  (define filesystem-type (block-device-facts-filesystem-type facts))
  (define mountpoint (find (lambda (mountpoint)
                             (not (procfs-subvolume-path mountpoint)))
                           (block-device-facts-mountpoints facts)))
  (define rebased (and mountpoint
                       (rebase-mountpoint mountpoint
                                          (runtime-root-mount runtime))))
  (and filesystem-type
       (member filesystem-type %introspectable-filesystem-types)
       rebased
       (filesystem
        (name (string-append (block-device-reference-name facts) "-fs"))
        (device (block-device-facts-device facts))
        (format (string->symbol filesystem-type))
        (mountpoint rebased))))

(define filesystem-storage
  (storage
   (schema filesystem-schema)
   (actions (list (storage-action 'create filesystem-create)
                  (storage-action 'mount filesystem-mount)
                  (storage-action 'unmount filesystem-unmount)))
   (specs (list (storage-spec 'introspect filesystem-introspect)))
   ;; create runs the mkfs variant plus blkid, then provisions swapfiles.
   ;; mount runs mount/mkdir (the /proc/mounts idempotency probe reads the
   ;; file natively).
   (tools (list (cons 'create '("mkfs.ext4" "mkfs.xfs" "mkfs.btrfs" "mkfs.vfat"
                                "blkid" "mktemp" "mount" "umount" "mkdir"
                                "fallocate" "chmod" "mkswap"))
                (cons 'mount '("mount" "mkdir"))
                (cons 'unmount '("umount"))))
   ;; The walker sorts the mount walk by this path's depth so "/"
   ;; attaches before "/boot/efi", whatever the declaration order.
   (mount-path (lambda (self)
                 (define declared (filesystem-mountpoint self))
                 (and (not (unset? declared)) declared)))))

;;;
;;; Cross-tree invariant: exactly one node mounted at "/".
;;;

;; Read generically off the schema so the root invariant covers every
;; type with a 'mountpoint' field without naming each.
(define (node-declared-mountpoint node)
  (define strategy (find-storage-for-record node))
  (define field (find (lambda (field)
                        (eq? (schema-field-name field) 'mountpoint))
                      (schema-fields (storage-schema strategy))))
  (define (read-mountpoint)
    (define value ((record-accessor (record-type-descriptor node)
                                    'mountpoint)
                   node))
    (and (string? value) value))
  (and field (read-mountpoint)))

;; Return NODE's @code{name} field value.  Every type schema declares
;; one.
(define (node-declared-name node)
  ((record-accessor (record-type-descriptor node) 'name) node))

(define-invariant exactly-one-root-mountpoint
  (lambda (layout)
    (define roots (filter (lambda (node)
                            (equal? (node-declared-mountpoint node) "/"))
                          (collect-nodes layout)))
    (define count (length roots))
    (unless (= count 1)
      (raise-exception
       (root-mountpoint-error
        count (map node-declared-name roots))))))
