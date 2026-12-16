;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan tools dosfstools)
  #:use-module (partisan runtime)
  #:export (mkfs-vfat!))

(define* (mkfs-vfat! runtime device #:key uuid (options '()))
  "Format DEVICE as FAT32 through RUNTIME, passing UUID as the volume ID
when true and OPTIONS, a list of strings, to @command{mkfs.vfat}."
  (apply (runtime-exec runtime)
         `("mkfs.vfat" "-F" "32"
           ,@(if uuid (list "-i" uuid) '())
           ,@options
           ,device)))
