;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;;
;;; A typical Guix System layout for a 20 GiB UEFI VPS image:
;;;   - one VirtIO disk, GPT-partitioned;
;;;   - a 512 MiB FAT32 EFI System Partition mounted at /boot/efi;
;;;   - a 2 GiB swap area;
;;;   - the remainder formatted ext4 and mounted at /.
;;;
;;; This twin is byte-for-byte parallel with @file{layout-vps.scm}
;;; except for the typo on the root filesystem's @code{format} field
;;; — @code{'ext5} instead of @code{'ext4}.  The enumeration sanitiser
;;; in @code{(partisan schema fields)} rejects @code{'ext5}.
;;;
;;; No (use-modules …) preamble: partisan loads layout files in a
;;; sandbox that pre-imports the DSL constructors (see (partisan load)).

(layout
 (version 0)
 (disks
  (list
   (disk
    (name "main")
    (device "/dev/vda")
    (content
     (gpt
      (name "main-gpt")
      (device "/dev/vda")
      (partitions
       (list
        (partition
         (name "esp")
         (number 1)
         (start-sector 2048)
         (end-sector 1050623)
         (filesystem-type-name "fat32")
         (flags '(esp boot))
         (content
          (filesystem
           (name "esp-fs")
           (device "/dev/vda1")
           (format 'vfat)
           (mountpoint "/boot/efi")
           (needed-for-boot? #t))))
        (partition
         (name "swap")
         (number 2)
         (start-sector 1050624)
         (end-sector 5244927)
         (filesystem-type-name "linux-swap(v1)")
         (content
          (swap
           (name "swap-area")
           (device "/dev/vda2"))))
        (partition
         (name "root")
         (number 3)
         (start-sector 5244928)
         (end-sector 41943006)
         (filesystem-type-name "ext4")
         (content
          (filesystem
           (name "root-fs")
           (device "/dev/vda3")
           (format 'ext5)
           (mountpoint "/")
           (needed-for-boot? #t))))))))))))
