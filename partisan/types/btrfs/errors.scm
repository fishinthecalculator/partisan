;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types btrfs errors)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:export (&subvolumes-on-non-btrfs
            make-subvolumes-on-non-btrfs
            subvolumes-on-non-btrfs?
            subvolumes-on-non-btrfs-name
            subvolumes-on-non-btrfs-format

            &filesystem-non-subvolume-child
            make-filesystem-non-subvolume-child
            filesystem-non-subvolume-child?
            filesystem-non-subvolume-child-value

            &subvolume-device-mismatch
            make-subvolume-device-mismatch
            subvolume-device-mismatch?
            subvolume-device-mismatch-subvolume-name
            subvolume-device-mismatch-subvolume-device
            subvolume-device-mismatch-filesystem-device

            &subvolume-path-occupied
            make-subvolume-path-occupied
            subvolume-path-occupied?
            subvolume-path-occupied-device
            subvolume-path-occupied-path

            subvolumes-on-non-btrfs-error
            filesystem-non-subvolume-child-error
            subvolume-device-mismatch-error
            subvolume-path-occupied-error))

(define-exception-type &subvolumes-on-non-btrfs &partisan-error
  make-subvolumes-on-non-btrfs subvolumes-on-non-btrfs?
  (name   subvolumes-on-non-btrfs-name)
  (format subvolumes-on-non-btrfs-format))

(define (subvolumes-on-non-btrfs-error name declared-format)
  "Return an exception for the filesystem NAME declaring subvolumes while its
format is DECLARED-FORMAT."
  (make-exception
   (make-subvolumes-on-non-btrfs name declared-format)
   (make-exception-with-message
    (format #f "filesystem ~a declares subvolumes but its format \
is ~a, not btrfs"
            name declared-format))
   (make-exception-with-origin 'partisan)))

(define-exception-type &filesystem-non-subvolume-child &partisan-error
  make-filesystem-non-subvolume-child filesystem-non-subvolume-child?
  (value filesystem-non-subvolume-child-value))

(define (filesystem-non-subvolume-child-error value)
  "Return an exception for VALUE, a non-subvolume in a filesystem's
@code{subvolumes}."
  (make-exception
   (make-filesystem-non-subvolume-child value)
   (make-exception-with-message
    (format #f "filesystem subvolumes slot contains a \
non-<btrfs-subvolume> value: ~s"
            value))
   (make-exception-with-origin 'partisan)))

(define-exception-type &subvolume-device-mismatch &partisan-error
  make-subvolume-device-mismatch subvolume-device-mismatch?
  (subvolume-name    subvolume-device-mismatch-subvolume-name)
  (subvolume-device  subvolume-device-mismatch-subvolume-device)
  (filesystem-device subvolume-device-mismatch-filesystem-device))

(define (subvolume-device-mismatch-error name subvolume-device
                                         filesystem-device)
  "Return an exception for subvolume NAME declaring SUBVOLUME-DEVICE while
its filesystem is on FILESYSTEM-DEVICE."
  (make-exception
   (make-subvolume-device-mismatch name subvolume-device
                                   filesystem-device)
   (make-exception-with-message
    (format #f "subvolume ~a declares device ~a but its enclosing \
filesystem lives on ~a"
            name subvolume-device filesystem-device))
   (make-exception-with-origin 'partisan)))

(define-exception-type &subvolume-path-occupied &partisan-error
  make-subvolume-path-occupied subvolume-path-occupied?
  (device subvolume-path-occupied-device)
  (path   subvolume-path-occupied-path))

(define (subvolume-path-occupied-error device path)
  "Return an exception for PATH, where a subvolume is declared on the btrfs
file system of DEVICE, holding a file or directory that is not a
subvolume."
  (make-exception
   (make-subvolume-path-occupied device path)
   (make-exception-with-message
    (format #f "the btrfs file system on ~a holds a file or directory at ~a \
that is not a subvolume: move it away, then plan again"
            device path))
   (make-exception-with-origin 'partisan)))
