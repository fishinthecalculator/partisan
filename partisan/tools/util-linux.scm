;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan tools util-linux)
  #:use-module ((partisan errors) #:select (unreadable-device-error))
  #:use-module (partisan runtime)
  #:use-module (json)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:export (;; blkid
            blkid-fields

            ;; lsblk
            block-device?
            block-device-path
            block-device-type
            block-device-pttype
            block-device-fstype
            block-device-partlabel
            block-device-parttype
            block-device-partn
            block-device-start
            block-device-size
            block-device-log-sec
            block-device-mountpoints
            block-device-children
            scm->block-device
            block-device->scm

            json-field
            as-integer
            as-string

            block-device-sectors
            block-device-child-list

            lsblk-command
            lsblk-devices
            lsblk-sectors

            ;; mount / swap / partition table
            mount!
            umount!
            fallocate!
            mkswap!
            swapon!
            swapoff!
            blockdev-rereadpt!))

;;;
;;; blkid.
;;;

;; The blkid export keys whose values are labels.  Labels read from a
;; disk are normalized to NFC, like the labels of a layout, so the two
;; compare equal however the label was written.
(define %blkid-label-keys '("LABEL" "PARTLABEL"))

(define (blkid-variable->pair line)
  (define result (string-split line #\=))
  (define (value key raw)
    (if (member key %blkid-label-keys)
        (string-normalize-nfc raw)
        raw))
  (and (= 2 (length result))
       (cons (first result) (value (first result) (second result)))))

(define (blkid-fields runtime device)
  "Return the fields @command{blkid -o export} reports for DEVICE as an
alist of strings, or @code{#f} when DEVICE has no signature.  Raise
@code{&unreadable-device} when RUNTIME can't read DEVICE."
  (define (output->pairs stdout)
    (define pairs (filter-map blkid-variable->pair
                              (string-split (or stdout "") #\newline)))
    (and (pair? pairs) pairs))
  (unless ((runtime-readable? runtime) device)
    (raise-exception (unreadable-device-error device)))
  (receive (exit stdout stderr)
      ((runtime-capture runtime) "blkid" "-o" "export" device)
    (and (eqv? exit 0)
         (output->pairs stdout))))

;;;
;;; lsblk.
;;;

;; The lsblk --json --output tree.
(define-json-type <block-device>
  (path)
  (type)
  (pttype)
  (fstype)
  (partlabel)
  (parttype)
  (partn)
  (start)
  (size)
  (log-sec)
  (mountpoints)
  (children "children" #(<block-device)))

(define (json-field value)
  "Return VALUE, or @code{#f} if it is JSON @code{null} or unspecified."
  (if (or (eq? value 'null) (unspecified? value)) #f value))

(define (as-integer value)
  "Convert VALUE, which lsblk may render as a number or a numeric
string, to an integer, or @code{#f} when it is neither."
  (match value
    ((? exact-integer?) value)
    ((? string?) (string->number value))
    (_ #f)))

(define (as-string value)
  "Return VALUE when it is a string, otherwise @code{#f}."
  (and (string? value) value))

(define (lsblk-sectors start size)
  "Return the inclusive @code{(FIRST . LAST)} 512-byte sectors of a
partition lsblk reports at START, in 512-byte sectors, with SIZE bytes.
They are the unit of the start-sector and end-sector fields of
@code{<partition>}, whatever the logical sector size of the device."
  (if (and start size)
      (cons start (+ start (quotient size 512) -1))
      (cons #f #f)))

(define (block-device-sectors device)
  "Return a @code{(FIRST . LAST)} pair of DEVICE's first and last
inclusive 512-byte sector."
  (lsblk-sectors (as-integer (block-device-start device))
                 (as-integer (block-device-size device))))

(define (block-device-child-list device)
  "Return DEVICE's children as a list of @code{block-device} records,
or the empty list when it has none."
  (define children (block-device-children device))
  (if (list? children) children '()))

(define* (lsblk-command columns #:optional (devices '()))
  "Return the @command{lsblk} argv listing COLUMNS (a comma separated
string) for DEVICES, or every block device when DEVICES is empty."
  (append (list "lsblk" "--json" "--bytes" "--paths" "--tree=PATH"
                "--output" columns)
          devices))

(define-json-type <lsblk-report>
  (blockdevices "blockdevices" #(<block-device)))

;; The lsblk JSON keys whose values are labels.
(define %lsblk-label-keys '("label" "partlabel"))

;; Return NODE, parsed lsblk JSON, with every label normalized to NFC.
;; JSON objects are alists and arrays are vectors.
(define (normalize-lsblk-labels node)
  (define (normalize-entry entry)
    (match entry
      (((? (lambda (key) (member key %lsblk-label-keys)) key)
        . (? string? label))
       (cons key (string-normalize-nfc label)))
      ((key . value)
       (cons key (normalize-lsblk-labels value)))))
  (match node
    ((? vector?)
     (list->vector (map normalize-lsblk-labels (vector->list node))))
    ((? list?)
     (map normalize-entry node))
    (_ node)))

;; Parse 'lsblk --json' STDOUT into a list of top level block-device
;; records, or the empty list when STDOUT is empty or unparseable.
(define (parse-lsblk-devices stdout)
  (define devices (false-if-exception
                   (lsblk-report-blockdevices
                    (scm->lsblk-report
                     (normalize-lsblk-labels (json-string->scm stdout))))))
  (if (list? devices) devices '()))

(define* (lsblk-devices runtime columns #:optional (devices '()))
  "Run @command{lsblk} for COLUMNS on DEVICES, or on all devices, through
RUNTIME.  Return its exit code, its stderr and a list of @code{block-device}s."
  (receive (exit stdout stderr)
      (apply (runtime-capture runtime) (lsblk-command columns devices))
    (values exit stderr
            (if (and (eqv? exit 0) (string? stdout) (not (string-null? stdout)))
                (parse-lsblk-devices stdout)
                '()))))

;;;
;;; mount / umount.
;;;

(define* (mount! runtime device target #:key type (options "defaults"))
  "Mount DEVICE at TARGET through RUNTIME, with filesystem TYPE and OPTIONS,
a comma-separated string."
  ((runtime-exec runtime) "mount" "-t" type "-o" options device target))

(define (umount! runtime target)
  "Unmount TARGET with @command{umount} through RUNTIME."
  ((runtime-exec runtime) "umount" target))

;;;
;;; swap.
;;;

(define (fallocate! runtime path size)
  "Allocate SIZE bytes to the file PATH with @command{fallocate} through
RUNTIME."
  ((runtime-exec runtime) "fallocate" "-l" (number->string size) path))

(define* (mkswap! runtime device #:key uuid)
  "Format DEVICE as a swap area with @command{mkswap} through RUNTIME,
pinning UUID with @code{--uuid} when non @code{#f}."
  (apply (runtime-exec runtime)
         `("mkswap" ,@(if uuid (list "--uuid" uuid) '()) ,device)))

(define* (swapon! runtime device #:key priority discard)
  "Activate swap on DEVICE through RUNTIME, with PRIORITY, an integer, and
DISCARD, a symbol, when true."
  (apply (runtime-exec runtime)
         "swapon"
         (append
          (if priority (list "--priority" (number->string priority 10)) '())
          (if discard (list (string-append "--discard=" (symbol->string discard)))
              '())
          (list device))))

(define (swapoff! runtime device)
  "Deactivate DEVICE as swap with @command{swapoff} through RUNTIME."
  ((runtime-exec runtime) "swapoff" device))

;;;
;;; blockdev.
;;;

(define (blockdev-rereadpt! runtime device)
  "Reread DEVICE's partition table with @command{blockdev --rereadpt}
through RUNTIME.  Return the exit code."
  ((runtime-exec runtime) "blockdev" "--rereadpt" device))
