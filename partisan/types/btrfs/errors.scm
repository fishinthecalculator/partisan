;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types btrfs errors)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:export (&destructive-subvolume-creation-refused
            make-destructive-subvolume-creation-refused
            destructive-subvolume-creation-refused?
            destructive-subvolume-creation-refused-device
            destructive-subvolume-creation-refused-path

            &subvolumes-on-non-btrfs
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

            destructive-subvolume-creation-error
            subvolumes-on-non-btrfs-error
            filesystem-non-subvolume-child-error
            subvolume-device-mismatch-error))

(define-exception-type &destructive-subvolume-creation-refused
  &partisan-error
  make-destructive-subvolume-creation-refused
  destructive-subvolume-creation-refused?
  (device destructive-subvolume-creation-refused-device)
  (path   destructive-subvolume-creation-refused-path))

(define (destructive-subvolume-creation-error device path)
  "Return an exception refusing to create subvolume PATH on DEVICE without
destructive operations allowed."
  (make-exception
   (make-destructive-subvolume-creation-refused device path)
   (make-exception-with-message
    (format #f "refusing to create btrfs subvolume ~a on ~a: \
runtime not authorised for destructive operations"
            path device))
   (make-exception-with-origin 'partisan)))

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
