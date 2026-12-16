;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan parted operations)
  #:use-module (guix-lib guix records)
  #:export (parted-operation?

            mklabel-op
            mklabel-op?
            mklabel-op-device

            mkpart-op
            mkpart-op?
            mkpart-op-device
            mkpart-op-number
            mkpart-op-start-sector
            mkpart-op-end-sector
            mkpart-op-filesystem-type-name

            set-name-op
            set-name-op?
            set-name-op-device
            set-name-op-number
            set-name-op-name

            set-system-op
            set-system-op?
            set-system-op-device
            set-system-op-number
            set-system-op-filesystem-type-name

            set-flag-op
            set-flag-op?
            set-flag-op-device
            set-flag-op-number
            set-flag-op-flag

            set-pmbr-boot-op
            set-pmbr-boot-op?
            set-pmbr-boot-op-device

            commit-op
            commit-op?
            commit-op-device

            sync-op
            sync-op?
            sync-op-device))

;;;
;;; Operation records.
;;;

;; Create a fresh GPT partition table (label) on the device, wiping
;; all the tables it currently contains.
(define-record-type* <mklabel-op> mklabel-op make-mklabel-op mklabel-op?
  (device mklabel-op-device))

;; Create the numbered partition out of the given inclusive sector range.
(define-record-type* <mkpart-op> mkpart-op make-mkpart-op mkpart-op?
  (device                mkpart-op-device)
  (number                mkpart-op-number)
  (start-sector          mkpart-op-start-sector)
  (end-sector            mkpart-op-end-sector)
  (filesystem-type-name  mkpart-op-filesystem-type-name))

;; Write the partition name (Linux PARTLABEL) into the numbered GPT slot.
(define-record-type* <set-name-op> set-name-op
  make-set-name-op set-name-op?
  (device set-name-op-device)
  (number set-name-op-number)
  (name   set-name-op-name))

;; Derive the numbered partition's GPT type code from a libparted
;; filesystem type name.
(define-record-type* <set-system-op> set-system-op
  make-set-system-op set-system-op?
  (device                set-system-op-device)
  (number                set-system-op-number)
  (filesystem-type-name  set-system-op-filesystem-type-name))

;; Turn one symbolic GPT flag on for the partition with number is in this record.
(define-record-type* <set-flag-op> set-flag-op
  make-set-flag-op set-flag-op?
  (device set-flag-op-device)
  (number set-flag-op-number)
  (flag   set-flag-op-flag))

;; Mark the protective MBR bootable, for BIOS firmware that boots GPT
;; disks through it.
(define-record-type* <set-pmbr-boot-op> set-pmbr-boot-op
  make-set-pmbr-boot-op set-pmbr-boot-op?
  (device set-pmbr-boot-op-device))

;; Hand the in-memory table to the kernel via libparted's
;; disk-commit.
(define-record-type* <commit-op> commit-op
  make-commit-op commit-op?
  (device commit-op-device))

;; Force the kernel to re-read the device's partition table (BLKRRPART).
(define-record-type* <sync-op> sync-op
  make-sync-op sync-op?
  (device sync-op-device))

(define (parted-operation? value)
  "Return @code{#t} when VALUE is one of the operation records this
module exports."
  (or (mklabel-op? value)
      (mkpart-op? value)
      (set-name-op? value)
      (set-system-op? value)
      (set-flag-op? value)
      (set-pmbr-boot-op? value)
      (commit-op? value)
      (sync-op? value)))
