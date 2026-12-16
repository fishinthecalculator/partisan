;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers types gpt)
  #:use-module (partisan types gpt)
  #:use-module (partisan types partition)
  #:export (build-gpt
            %matching-gpt-json))

(define* (build-gpt #:key (device "/dev/sda") (name "main-gpt")
                    (esp-name "esp") (root-name "root"))
  "Return a GPT on DEVICE with an ESP and a root partition, spanning
sectors 2048 to 22527 and 22528 to 480127."
  (gpt (name name) (device device)
       (partitions
        (list
         (partition (name esp-name) (number 1)
                    (start-sector 2048) (end-sector 22527)
                    (filesystem-type-name "fat32"))
         (partition (name root-name) (number 2)
                    (start-sector 22528) (end-sector 480127)
                    (filesystem-type-name "ext4"))))))

;; START is in 512-byte sectors and SIZE in bytes, matching 'build-gpt'.
;; lsblk renders absent columns, such as PARTLABEL on the disk, as null.
(define %matching-gpt-json
  "{\"blockdevices\":[{\"path\":\"/dev/sda\",\"type\":\"disk\",\"pttype\":\"gpt\",\"partlabel\":null,\"partn\":null,\"start\":null,\"size\":512000000,\"log-sec\":512,\"children\":[{\"path\":\"/dev/sda1\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"esp\",\"partn\":1,\"start\":2048,\"size\":10485760,\"log-sec\":512},{\"path\":\"/dev/sda2\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"root\",\"partn\":2,\"start\":22528,\"size\":234291200,\"log-sec\":512}]}]}")
