;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan tools e2fsprogs)
  #:use-module (partisan runtime)
  #:export (mkfs-ext4!))

(define* (mkfs-ext4! runtime device #:key uuid (options '()))
  "Format DEVICE as ext4 through RUNTIME, passing UUID when true and
OPTIONS, a list of strings, to @command{mkfs.ext4}."
  (apply (runtime-exec runtime)
         `("mkfs.ext4" "-F"
           ,@(if uuid (list "-U" uuid) '())
           ,@options
           ,device)))
