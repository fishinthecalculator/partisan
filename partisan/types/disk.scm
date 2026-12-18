;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types disk)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:export (disk
            disk?
            disk-schema
            disk-name
            disk-device
            disk-content

            disk-storage))

;;;
;;; The top level physical medium node.  It's container that has no side
;;; effects, its children do.
;;;

(define-schema <disk> disk make-disk disk? disk-schema
  #:summary disk-summary
  (name disk-name %string
        "Name of the disk.")
  (device disk-device %absolute-file-name
          "Absolute file name of the block device for this disk record, \
typically @code{/dev/disk/by-id/…} on a real system.")
  (content disk-content %layout
           "The child table record sitting on the disk, typically a \
@code{<gpt>}."))

;; Return the cells 'parti explain' prints on SELF's heading line.
(define (disk-summary self)
  (list (summary-text '(device) (disk-device self))))


(define (disk-noop self runtime)
  *unspecified*)

(define disk-storage
  (storage
   (schema disk-schema)
   (actions (list (storage-action 'create disk-noop)
                  (storage-action 'mount disk-noop)
                  (storage-action 'unmount disk-noop)))))
