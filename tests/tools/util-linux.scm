;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests tools util-linux)
  #:use-module ((partisan errors)
                #:select (unreadable-device? unreadable-device-device))
  #:use-module (partisan runtime)
  #:use-module (partisan tools util-linux)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-64))

;;; Decomposed (NFD) and precomposed (NFC) text is spelled with \u
;;; escapes, so the difference is visible.

;; Return a mock runtime whose capture prints STDOUT and exits 0.
(define (capturing-runtime stdout)
  (mock-runtime (mock-state)
                #:capture-returns (lambda _ (values 0 stdout ""))))

;; Return the blkid fields of a device whose blkid export is STDOUT.
(define (blkid-fields-of stdout)
  (blkid-fields (capturing-runtime stdout) "/dev/sda1"))

;; Return the devices of the lsblk JSON report STDOUT.
(define (lsblk-devices-of stdout)
  (receive (exit stderr devices)
      (lsblk-devices (capturing-runtime stdout) '("PATH" "PARTLABEL"))
    devices))

;; Return the partition label of the first child of the only disk of
;; the lsblk JSON report STDOUT.
(define (first-partlabel stdout)
  (block-device-partlabel
   (car (block-device-children (car (lsblk-devices-of stdout))))))

(test-begin "tools/util-linux")

(test-group "blkid-fields"
  (test-equal "labels are normalized to NFC, other values kept as written"
    '(("LABEL" . "p\u00eache")              ; French, peach, precomposed ê
      ("PARTLABEL" . "\u3076\u3069\u3046") ; Japanese, grape (budou),
                                            ; precomposed ぶ
      ("UUID" . "pe\u0302che"))             ; French, peach, decomposed ê
    (blkid-fields-of
     ;; LABEL: e and a combining circumflex.  PARTLABEL: ふ and a
     ;; combining dakuten.
     "LABEL=pe\u0302che\nPARTLABEL=\u3075\u3099\u3069\u3046\nUUID=pe\u0302che\n"))

  (test-equal "non-Latin labels are kept"
    '(("LABEL" . "تفاح"))                   ; Arabic, apple (tuffah)
    (blkid-fields-of "LABEL=تفاح\n"))

  ;; blkid without -p prints nothing but exits 0 for a device it can't
  ;; read, so ask the runtime first and never run blkid.
  (test-assert "an unreadable device raises &unreadable-device"
    (guard (exception ((unreadable-device? exception)
                       (string=? "/dev/sda1"
                                 (unreadable-device-device exception))))
      (blkid-fields (runtime
                     (inherit (capturing-runtime ""))
                     (readable? (const #f)))
                    "/dev/sda1")
      #f)))

(test-group "lsblk-devices"
  (test-equal "partition labels are normalized to NFC"
    "p\u00eache"                            ; French, peach, precomposed ê
    (first-partlabel
     "{\"blockdevices\":[{\"path\":\"/dev/sda\",\"partlabel\":null,\
\"children\":[{\"path\":\"/dev/sda1\",\"partlabel\":\"pe\u0302che\"}]}]}"))

  (test-equal "device paths are kept as written"
    "/dev/disk/by-partlabel/pe\u0302che"    ; French, peach, decomposed ê
    (block-device-path
     (car (lsblk-devices-of
           "{\"blockdevices\":[{\"path\":\"/dev/disk/by-partlabel/pe\u0302che\",\
\"partlabel\":null}]}")))))

(test-group "lsblk-sectors"
  (test-equal "sectors are 512-byte sectors on a 512-byte sector disk"
    '(2048 . 1050623)
    (block-device-sectors
     (car (lsblk-devices-of
           "{\"blockdevices\":[{\"path\":\"/dev/sda1\",\"start\":2048,\
\"size\":536870912,\"log-sec\":512}]}"))))

  ;; lsblk reports START in 512-byte sectors whatever the logical sector
  ;; size, and so do layouts.
  (test-equal "sectors are 512-byte sectors on a 4096-byte sector disk"
    '(2048 . 1050623)
    (block-device-sectors
     (car (lsblk-devices-of
           "{\"blockdevices\":[{\"path\":\"/dev/sda1\",\"start\":2048,\
\"size\":536870912,\"log-sec\":4096}]}")))))

(test-end "tools/util-linux")
