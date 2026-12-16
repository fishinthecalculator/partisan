;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan tools xfsprogs)
  #:use-module (partisan runtime)
  #:export (mkfs-xfs!))

(define* (mkfs-xfs! runtime device #:key uuid (options '()))
  "Format DEVICE as XFS through RUNTIME, passing UUID when true and
OPTIONS, a list of strings, to @command{mkfs.xfs}."
  (apply (runtime-exec runtime)
         `("mkfs.xfs" "-f"
           ,@(if uuid (list "-m" (string-append "uuid=" uuid)) '())
           ,@options
           ,device)))
