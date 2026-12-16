;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types test-disk)
  #:use-module (partisan errors)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan topology)
  #:use-module (ice-9 exceptions)
  #:export (test-disk
            test-disk?
            test-disk-name
            test-disk-partitions
            test-disk-storage

            refuse-arnaldo))

(define %anything
  (field-type
   (name 'anything)
   (sanitiser (lambda* (value source) value))))

(define-schema <test-disk> test-disk
  make-test-disk test-disk?

  test-disk-schema
  (name test-disk-name %string
        "Identifier carried by cross-node dependency edges.")
  (partitions test-disk-partitions %anything
              "Child <test-partition> records living on this disk."
              (default '())))

(define test-disk-storage
  (storage
   (name 'test-disk)
   (schema test-disk-schema)
   (actions
    (list (storage-action 'mount
                          (lambda (self runtime)
                            ((runtime-exec runtime)
                             "mount" (test-disk-name self))))
          (storage-action 'unmount
                          (lambda (self runtime)
                            ((runtime-exec runtime)
                             "unmount" (test-disk-name self))))))
   (tools (list (cons 'mount '("mount"))
                (cons 'unmount '("unmount"))))))

(define-invariant refuse-arnaldo
  (lambda (layout)
    (for-each
     (lambda (node)
       (when (and (test-disk? node)
                  (string=? (test-disk-name node) "arnaldo"))
         (raise-exception
          (make-exception
           (make-partisan-error)
           (make-exception-with-message "arnaldo still needs to apologize")
           (make-exception-with-origin 'partisan)))))
     (layout-disks layout))))
