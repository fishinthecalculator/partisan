;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers cli)
  #:use-module (tests helpers files)
  #:use-module (ice-9 match)
  #:export (%good-layout
            %vps-layout-path
            void-port
            yes-to-all
            no-to-all
            replace-string))

;; One disk (/dev/sda), one GPT, one ESP (vfat), one ext4 root, one swap.
(define %good-layout
  '(layout
    (disks
     (list
      (disk
       (name "main")
       (device "/dev/sda")
       (content
        (gpt
         (name "main-gpt")
         (device "/dev/sda")
         (partitions
          (list
           (partition
            (name "esp") (number 1)
            (start-sector 2048) (end-sector 22527)
            (filesystem-type-name "fat32") (flags '(esp boot))
            (content
             (filesystem
              (name "esp-fs") (device "/dev/sda1")
              (format 'vfat) (mountpoint "/boot/efi")
              (needed-for-boot? #t))))
           (partition
            (name "root") (number 2)
            (start-sector 22528) (end-sector 480127)
            (filesystem-type-name "ext4")
            (content
             (filesystem
              (name "root-fs") (device "/dev/sda2")
              (format 'ext4) (mountpoint "/")
              (needed-for-boot? #t))))
           (partition
            (name "swap") (number 3)
            (start-sector 480128) (end-sector 524287)
            (filesystem-type-name "linux-swap(v1)")
            (content
             (swap (name "swap-area")
                   (device "/dev/sda3")))))))))))))

(define %vps-layout-path
  (string-append %data-dir "/layout-vps.scm"))

(define (void-port)
  "Return an output port that discards what is written to it."
  (open-output-string))

(define (yes-to-all)
  "Return a confirmation procedure that always accepts."
  (const #t))

(define (no-to-all)
  "Return a confirmation procedure that always refuses."
  (const #f))

(define (replace-string tree old new)
  "Return TREE with every string equal to OLD replaced by NEW."
  (match tree
    ((? string?) (if (string=? tree old) new tree))
    ((head . tail) (cons (replace-string head old new)
                         (replace-string tail old new)))
    (_ tree)))
