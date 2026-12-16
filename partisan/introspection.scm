;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan introspection)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 match)
  #:export (block-device-facts
            block-device-facts?
            block-device-facts-device
            block-device-facts-kind
            block-device-facts-partition-table-type
            block-device-facts-filesystem-type
            block-device-facts-partition-label
            block-device-facts-partition-type
            block-device-facts-number
            block-device-facts-start-sector
            block-device-facts-end-sector
            block-device-facts-mountpoints
            block-device-facts-children

            block-device-reference-name
            rebase-mountpoint))

;;;
;;; The probed state of one block device, as handed to each '<storage>'
;;; 'introspect claim.
;;;

(define-record-type* <block-device-facts> block-device-facts
  make-block-device-facts block-device-facts?

  ;; Absolute device path, for example "/dev/vda1".
  (device block-device-facts-device)

  ;; Symbol naming what the kernel thinks this device is: 'disk,
  ;; 'partition, or the lsblk device type verbatim ('crypt, 'lvm, …).
  (kind block-device-facts-kind)

  ;; Partition-table type string ("gpt", "dos", …) or #f.
  (partition-table-type block-device-facts-partition-table-type
                        (default #f))

  ;; Filesystem type string as the kernel probes it ("ext4", "vfat",
  ;; "swap", "crypto_LUKS", …) or #f when unformatted.
  (filesystem-type block-device-facts-filesystem-type
                   (default #f))

  ;; GPT partition label or #f.
  (partition-label block-device-facts-partition-label
                   (default #f))

  ;; GPT partition-type GUID string or #f.
  (partition-type block-device-facts-partition-type
                  (default #f))

  ;; 1-based partition slot number, or #f for whole disks.
  (number block-device-facts-number
          (default #f))

  ;; First and last LBA sector in the disk's logical-sector units, or
  ;; #f for whole disks.
  (start-sector block-device-facts-start-sector
                (default #f))
  (end-sector block-device-facts-end-sector
              (default #f))

  ;; Filesystem mountpoints currently active for this device, as
  ;; absolute paths on the running system.
  (mountpoints block-device-facts-mountpoints
               (default '()))

  ;; Child <block-device-facts>, mirroring the kernel's block-device
  ;; hierarchy (partitions of a disk, mappings opened on a partition).
  (children block-device-facts-children
            (default '())))

(define (block-device-reference-name facts)
  "Return the name to carry into records reconstructed from FACTS: the
GPT partition label when one is set, the device basename otherwise."
  (or (block-device-facts-partition-label facts)
      (basename (block-device-facts-device facts))))

(define (rebase-mountpoint mountpoint root)
  "Return MOUNTPOINT relative to ROOT, where the layout's @file{/} is
mounted, or @code{#f} when MOUNTPOINT is outside ROOT."
  (define trimmed-root (if (and (> (string-length root) 1)
                                (string-suffix? "/" root))
                           (string-drop-right root 1)
                           root))
  (match trimmed-root
    ("/" mountpoint)
    ((? (lambda (prefix) (string=? mountpoint prefix))) "/")
    ((? (lambda (prefix)
          (and (string-prefix? prefix mountpoint)
               (eqv? (string-ref mountpoint (string-length prefix)) #\/))))
     (substring mountpoint (string-length trimmed-root)))
    (_ #f)))
