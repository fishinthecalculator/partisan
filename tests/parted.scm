;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests parted)
  #:use-module (partisan errors)
  #:use-module (partisan parted)
  #:use-module (partisan parted errors)
  #:use-module (partisan schema fields)
  #:use-module ((partisan types gpt) #:select (gpt gpt-partition-specs))
  #:use-module ((partisan types partition) #:select (partition))
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-64))

(define (build-table . partitions)
  (gpt-table
   (device "/dev/sda")
   (partitions partitions)))

(define* (build-spec number start end #:key (flags '())
                     (name (string-append "root-part-"
                                          (number->string number)))
                     (filesystem-type-name "ext4"))
  (partition-spec
   (number number)
   (name name)
   (start-sector start)
   (end-sector end)
   (filesystem-type-name filesystem-type-name)
   (flags flags)))

(define (image-file-name suffix)
  (string-append (or (getenv "TMPDIR") "/tmp")
                 "/partisan-parted-" (number->string (getpid)) "-" suffix
                 ".img"))

(define (call-with-image size suffix proc)
  (define file (image-file-name suffix))
  (call-with-output-file file (const #t))
  (truncate-file file size)
  (dynamic-wind
    (const #t)
    (lambda () (proc file))
    (lambda () (delete-file file))))

(define %mebibyte (* 1024 1024))

(define (partition-tuples table)
  (map (lambda (partition)
         (list (observed-partition-number partition)
               (observed-partition-name partition)
               (observed-partition-start-sector partition)
               (observed-partition-end-sector partition)
               (observed-partition-flags partition)))
       (table-observation-partitions table)))

(define (ignore-reread device) *unspecified*)

(define (with-environment-variable name value thunk)
  (dynamic-wind
    (lambda () (setenv name value))
    thunk
    (lambda () (unsetenv name))))

(define (name-field name)
  (define encoded (string->utf16 name (endianness little)))
  (define field (make-bytevector 72 0))
  (bytevector-copy! encoded 0 field 0 (bytevector-length encoded))
  field)

;; Return the 72 bytes of the name field of the first entry of the
;; primary GPT of FILE: entries start at LBA 2 and the name at byte 56
;; of an entry (GuidPartitionEntry_t in libparted/labels/gpt.c, parted
;; 3.7).
(define (first-entry-name-field file)
  (call-with-input-file file
    (lambda (port)
      (seek port (+ (* 2 512) 56) SEEK_SET)
      (get-bytevector-n port 72))
    #:binary #t))

(test-begin "parted")

(test-group "field sanitisers"
  (test-error "overlapping partition list raises &partition-order-violation"
    #t
    (build-table
     (build-spec 1 2048 1050623)
     ;; Second partition starts before the first ends.
     (build-spec 2 524288 2097151)))

  (test-assert "&partition-order-violation carries the offending pair"
    (guard (exn ((partition-order-violation? exn)
                 (and (= 1 (partition-spec-number
                            (partition-order-violation-prior exn)))
                      (= 2 (partition-spec-number
                            (partition-order-violation-current exn))))))
      (build-table
       (build-spec 1 2048 1050623)
       (build-spec 2 524288 2097151))
      #f))

  (test-error "a layout may not use the pending name prefix"
    #t
    (build-spec 1 2048 4095 #:name (pending-partition-name 1)))

  (test-assert "pending names are recognised"
    (and (pending-partition-name? (pending-partition-name 12))
         (not (pending-partition-name? "root")))))

(test-group "table-edits->command"
  (test-equal "renders edits with the parted(8) vocabulary"
    '("libparted" "commit" "/dev/sda"
      "mklabel gpt"
      "mkpart 1 \"partisan-pending-1\" \"fat32\" 2048 4095 set:esp"
      "name 1 \"esp\""
      "set 1 boot on"
      "rm 2"
      "disk_set pmbr_boot on")
    (table-edits->command
     "/dev/sda"
     `((label)
       (add ,(build-spec 1 2048 4095 #:flags '(esp)
                         #:filesystem-type-name "fat32"))
       (set-name 1 "esp")
       (set-flag 1 boot)
       (delete 2)
       (set-pmbr-boot #t)))))

(test-group "read-partition-table"
  (test-equal "the observation carries the sector size of the medium"
    '(512 4096)
    (list (call-with-image (* 8 %mebibyte) "sector-512"
            (lambda (file)
              (table-observation-sector-size (read-partition-table file))))
          (call-with-image (* 8 %mebibyte) "sector-4096"
            (lambda (file)
              (with-environment-variable "PARTED_SECTOR_SIZE" "4096"
                (lambda ()
                  (table-observation-sector-size
                   (read-partition-table file))))))))

  (test-equal "a zeroed file has no label"
    #f
    (call-with-image (* 8 %mebibyte) "blank"
      (lambda (file)
        (table-observation-label (read-partition-table file)))))

  (unless (zero? (geteuid))
    (test-assert "an unreadable file raises &unreadable-device"
      (call-with-image (* 8 %mebibyte) "unreadable"
        (lambda (file)
          (chmod file #o200)
          (guard (exception ((unreadable-device? exception)
                             (string=? file
                                       (unreadable-device-device exception))))
            (read-partition-table file)
            #f))))))

(test-group "commit-partition-table!"
  (test-equal "a new label with partitions reads back with pending names"
    `("gpt"
      ((1 "partisan-pending-1" 2048 4095 (boot esp))
       (2 "partisan-pending-2" 4096 8191 ())))
    (call-with-image (* 8 %mebibyte) "new"
      (lambda (file)
        (commit-partition-table!
         file
         `((label)
           (add ,(build-spec 1 2048 4095 #:flags '(esp)
                             #:filesystem-type-name "fat32"))
           (add ,(build-spec 2 4096 8191)))
         ignore-reread)
        (define table (read-partition-table file))
        (list (table-observation-label table) (partition-tuples table)))))

  (test-equal "renames, flags and pmbr_boot edit the existing table"
    '(((1 "esp" 2048 4095 (boot esp))
       ;; Greek, "apple", transliterated mílo.
       (2 "μήλο" 4096 8191 (legacy-boot)))
      #t)
    (call-with-image (* 8 %mebibyte) "edit"
      (lambda (file)
        (commit-partition-table!
         file
         `((label)
           (add ,(build-spec 1 2048 4095 #:flags '(esp)
                             #:filesystem-type-name "fat32"))
           (add ,(build-spec 2 4096 8191)))
         ignore-reread)
        (commit-partition-table!
         file
         '((set-name 1 "esp")
           (set-name 2 "μήλο")
           (set-flag 2 legacy-boot)
           (set-pmbr-boot #t))
         ignore-reread)
        (define table (read-partition-table file))
        (list (partition-tuples table)
              (table-observation-pmbr-boot? table)))))

  ;; Needs .guix/patches/parted-gpt-clear-partition-name.patch: without
  ;; it the field keeps "isan-pending-1" after the terminator.
  (test-equal "a rename clears the rest of the former name"
    (name-field "esp")
    (call-with-image (* 8 %mebibyte) "rename"
      (lambda (file)
        (commit-partition-table!
         file `((label) (add ,(build-spec 1 2048 4095))) ignore-reread)
        (commit-partition-table! file '((set-name 1 "esp")) ignore-reread)
        (first-entry-name-field file))))

  (test-equal "a deleted slot is the one libparted gives the next partition"
    '((1 "partisan-pending-1" 2048 4095 ())
      (2 "partisan-pending-2" 10240 12287 ())
      (3 "partisan-pending-3" 8192 10239 ()))
    (call-with-image (* 8 %mebibyte) "slot"
      (lambda (file)
        (commit-partition-table!
         file
         `((label)
           (add ,(build-spec 1 2048 4095))
           (add ,(build-spec 2 4096 8191))
           (add ,(build-spec 3 8192 10239)))
         ignore-reread)
        (commit-partition-table!
         file
         `((delete 2)
           (add ,(build-spec 2 10240 12287)))
         ignore-reread)
        (partition-tuples (read-partition-table file)))))

  (test-assert "adding a partition whose number is not the free slot raises"
    (call-with-image (* 8 %mebibyte) "unreachable"
      (lambda (file)
        (guard (exn ((parted-error? exn) #t))
          (commit-partition-table!
           file
           `((label) (add ,(build-spec 2 2048 4095)))
           ignore-reread)
          #f))))

  (test-assert "a failed commit leaves the medium unchanged"
    (call-with-image (* 8 %mebibyte) "atomic"
      (lambda (file)
        (guard (exn ((parted-error? exn)
                     (not (table-observation-label
                           (read-partition-table file)))))
          (commit-partition-table!
           file
           `((label)
             (add ,(build-spec 1 2048 4095))
             (add ,(build-spec 3 4096 8191)))
           ignore-reread)
          #f))))

  (test-assert "editing a file with no GPT raises"
    (call-with-image (* 8 %mebibyte) "no-gpt"
      (lambda (file)
        (guard (exn ((parted-error? exn) #t))
          (commit-partition-table! file '((set-name 1 "x")) ignore-reread)
          #f))))

  (test-equal "REREAD is not called for regular files"
    "gpt"
    (call-with-image (* 8 %mebibyte) "reread"
      (lambda (file)
        (commit-partition-table!
         file '((label))
         (lambda (device)
           (error "REREAD called for" device)))
        (table-observation-label (read-partition-table file))))))

(define %tebibyte (* 1024 1024 1024 1024))

(define* (build-sized-gpt size #:key (sector-size 512))
  (gpt (name "sized-gpt") (device "/dev/sda")
       (size size)
       (sector-size sector-size)
       (partitions
        (list (partition (name "esp") (number 1) (size (* 512 %mebibyte))
                         (filesystem-type-name "fat32"))
              (partition (name "root") (number 2) (size 'remaining)
                         (filesystem-type-name "ext4"))))))

(define (commit-and-read-back file self sector-size)
  (commit-partition-table!
   file
   (cons '(label)
         (map (lambda (spec) (list 'add spec))
              (gpt-partition-specs self sector-size)))
   ignore-reread)
  (map (match-lambda ((number _ start end _) (list number start end)))
       (partition-tuples (read-partition-table file))))

(test-group "medium size"
  (test-equal "an 8 TiB medium of 512-byte sectors holds a partition past \
sector 2^32"
    '((1 2048 1050623) (2 1050624 17179867135))
    (call-with-image (* 8 %tebibyte) "large-512"
      (lambda (file)
        (commit-and-read-back file (build-sized-gpt (* 8 %tebibyte)) 512))))

  (test-equal "an 8 TiB medium of 4096-byte sectors gives the same \
partitions"
    '((1 2048 1050623) (2 1050624 17179867135))
    (call-with-image (* 8 %tebibyte) "large-4096"
      (lambda (file)
        (with-environment-variable "PARTED_SECTOR_SIZE" "4096"
          (lambda ()
            (commit-and-read-back
             file
             (build-sized-gpt (* 8 %tebibyte) #:sector-size 4096)
             4096))))))

  (test-equal "a 3 MiB medium holds a 1 MiB 'remaining partition"
    '((1 2048 4095))
    (call-with-image (* 3 %mebibyte) "small"
      (lambda (file)
        (commit-and-read-back
         file
         (gpt (name "small-gpt") (device "/dev/sda") (size (* 3 %mebibyte))
              (partitions
               (list (partition (name "root") (number 1) (size 'remaining)
                                (filesystem-type-name "ext4")))))
         512)))))

(test-end "parted")
