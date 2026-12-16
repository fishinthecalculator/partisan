;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types filesystem-invariant)
  #:use-module (partisan errors)
  #:use-module (partisan topology)
  #:use-module (partisan topology errors)
  #:use-module (partisan types disk)
  #:use-module (partisan types filesystem)
  #:use-module (partisan types gpt)
  #:use-module (partisan types partition)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module ((srfi srfi-1) #:hide (partition))
  #:use-module (srfi srfi-64))

;; Build a minimal @code{<filesystem>} record mounted at MOUNTPOINT.
(define (filesystem-at mountpoint name device)
  (filesystem (name name)
              (device device)
              (format 'ext4)
              (mountpoint mountpoint)))

;; Build a minimal @code{<partition>} with FILESYSTEM as its content
;; slot.  Sector ranges are chosen so the @code{%partition-spec-list}
;; sanitiser's monotonicity check passes for any number of siblings.
(define (partition-carrying number filesystem)
  (define start (* number 2048))
  (define end   (+ (* number 2048) 2047))
  (partition (name (string-append "p" (number->string number)))
             (number number)
             (start-sector start)
             (end-sector end)
             (filesystem-type-name "ext4")
             (content filesystem)))

(define (layout-with-mountpoints mountpoints)
  (layout
   (disks
    (list
     (disk
      (name "d")
      (device "/dev/sda")
      (content
       (gpt
        (name "g")
        (device "/dev/sda")
        (partitions
         (map (lambda (mountpoint index)
                (partition-carrying
                 index
                 (filesystem-at
                  mountpoint
                  (string-append "f" (number->string index))
                  (string-append "/dev/sda" (number->string index)))))
              mountpoints
              (iota (length mountpoints) 1))))))))))

(define (validation-violation layout)
  (guard (exception
          ((topology-validation-failed? exception)
           (find root-mountpoint-violation?
                 (topology-validation-failed-errors exception))))
    (validate-layout layout)
    (raise-exception
     (make-exception-with-message
      "validate-layout returned without raising"))))

(test-begin "types/filesystem-invariant")

(test-group "exactly-one-root-mountpoint"
  (test-equal "validate-layout returns #t for exactly one filesystem at /"
    #t
    (validate-layout (layout-with-mountpoints '("/" "/boot/efi"))))

  (test-assert "raises &root-mountpoint-violation when zero filesystems \
mount at /"
    (receive (violation) (validation-violation
                         (layout-with-mountpoints '("/boot/efi" "/home")))
      (and violation
           (= 0 (root-mountpoint-violation-count violation))
           (null? (root-mountpoint-violation-mountpoints violation)))))

  (test-assert "raises &root-mountpoint-violation when two filesystems \
mount at /"
    (receive (violation) (validation-violation
                         (layout-with-mountpoints '("/" "/")))
      (and violation
           (= 2 (root-mountpoint-violation-count violation))
           (= 2 (length
                 (root-mountpoint-violation-mountpoints violation)))))))

(test-end "types/filesystem-invariant")
