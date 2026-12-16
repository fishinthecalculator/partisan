;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Fixture: a storage whose record type name, <test-renamed>, differs from
;;; its constructor, test-renamed-node.  Layout files must reach it through
;;; the constructor, never through a name derived from the record type.

(define-module (partisan types test-renamed)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:export (test-renamed-node
            test-renamed?
            test-renamed-name
            test-renamed-schema
            test-renamed-storage))

(define-schema <test-renamed> test-renamed-node
  make-test-renamed test-renamed?

  test-renamed-schema
  (name test-renamed-name %string
        "Identifier carried by cross-node dependency edges."))

(define test-renamed-storage
  (storage
   (schema test-renamed-schema)))
