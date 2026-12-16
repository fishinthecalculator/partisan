;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Minimal storage type driving the (tests topology) test suite: a
;;; named leaf whose requirement slot names the sibling partitions it
;;; depends on, and whose mount and unmount actions record themselves
;;; through the runtime.

(define-module (partisan types test-partition)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:export (test-partition
            test-partition?
            test-partition-name
            test-partition-requirement
            test-partition-storage))

(define-schema <test-partition> test-partition
  make-test-partition test-partition?

  test-partition-schema
  (name test-partition-name %string
        "Identifier carried by cross-node dependency edges.")
  (requirement test-partition-requirement (list-of %string)
               "Names of the sibling partitions this one depends on."
               (default '())))

(define test-partition-storage
  (storage
   (name 'test-partition)
   (schema test-partition-schema)
   (actions
    (list (storage-action 'mount
                          (lambda (self runtime)
                            ((runtime-exec runtime)
                             "mount" (test-partition-name self))))
          (storage-action 'unmount
                          (lambda (self runtime)
                            ((runtime-exec runtime)
                             "unmount" (test-partition-name self))))))
   (tools (list (cons 'mount '("mount"))
                (cons 'unmount '("unmount"))))
   (deps (lambda (self)
           (map (lambda (name) (cons 'test-partition name))
                (test-partition-requirement self))))))
