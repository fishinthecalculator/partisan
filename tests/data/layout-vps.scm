;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;;
;;; A typical Guix System layout for a 20 GiB UEFI VPS image:
;;;   - one VirtIO disk, GPT-partitioned;
;;;   - a 512 MiB FAT32 EFI System Partition mounted at /boot/efi;
;;;   - a 2 GiB swap area;
;;;   - the remainder formatted ext4 and mounted at /.
;;;
;;; The shape mirrors the user session in
;;; @file{docs/design-recommendations.md} §17.1.  Sector ranges are
;;; chosen against the LBA convention parted reports: sector 0 holds
;;; the protective MBR, sectors 1-33 hold the GPT primary header and
;;; its partition entries, and sectors @math{N-33..N-1} mirror them at
;;; the end of the device.  The first usable sector is 34 but we align
;;; the ESP at 2048 (1 MiB) so that 4 KiB physical-sector firmware
;;; cooperates with the partition start; later partitions inherit the
;;; 1 MiB alignment.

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
           (format 'ext4)
           (mountpoint "/")
           (needed-for-boot? #t))))))))))))
