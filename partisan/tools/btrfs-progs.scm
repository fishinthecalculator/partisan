;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan tools btrfs-progs)
  #:use-module (partisan runtime)
  #:use-module (ice-9 receive)
  #:export (mkfs-btrfs!
            btrfs-subvolume-create!
            btrfs-subvolume-present?))

(define* (mkfs-btrfs! runtime device #:key uuid (options '()))
  "Format DEVICE as btrfs through RUNTIME, passing UUID when true and
OPTIONS, a list of strings, to @command{mkfs.btrfs}."
  (apply (runtime-exec runtime)
         `("mkfs.btrfs" "-f"
           ,@(if uuid (list "-U" uuid) '())
           ,@options
           ,device)))

;; The same invocation Guix' installation tests script against a
;; freshly formatted pool: "btrfs subvolume create /mnt/rootfs"
;; (gnu/tests/install.scm).
(define (btrfs-subvolume-create! runtime path)
  "Create the btrfs subvolume at PATH, an absolute file name, through
RUNTIME."
  ((runtime-exec runtime) "btrfs" "subvolume" "create" path))

(define (btrfs-subvolume-present? runtime path)
  "Return @code{#t} when PATH, an absolute file name, is a btrfs
subvolume, probing through RUNTIME."
  (receive (exit stdout stderr)
      ((runtime-capture runtime) "btrfs" "subvolume" "show" path)
    (eqv? exit 0)))
