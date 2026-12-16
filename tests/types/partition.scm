;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types partition)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types partition)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-64))

;;; The tests below drive the public surface of
;;; (partisan types partition): schema rejection of malformed values,
;;; the selector-symbol bound on partition-storage, and the noop
;;; nature of the three channels.

;; Return a @code{<partition>} with sensible defaults; EXTRAS is a list
;; of @code{(field value)} forms forwarded to the constructor.  Helper so
;; each test body keeps its focus on the assertion under test.
(define (build-partition . extras)
  (apply
   (lambda* (#:key (name "esp")
                   (number 1)
                   (start-sector 2048)
                   (end-sector 22527)
                   (filesystem-type-name "fat32")
                   (flags '()))
     (partition (name name)
                (number number)
                (start-sector start-sector)
                (end-sector end-sector)
                (filesystem-type-name filesystem-type-name)
                (flags flags)))
   extras))

(test-begin "types/partition")

(test-group "schema"
  (test-assert "rejects a non-integer number"
    (guard (exn ((field-type-violation? exn) #t))
      (build-partition #:number 'not-an-integer)
      #f))

  (test-assert "rejects a flag not in the symbolic enumeration"
    (guard (exn ((field-type-violation? exn) #t))
      (build-partition #:flags '(esp boot bogus))
      #f))

  (test-assert "accepts a flag list of every supported symbol"
    (build-partition #:flags '(bios-grub boot esp hidden lba legacy-boot
                               lvm msft-data msft-reserved raid root swap)))

  (test-assert "rejects a non-string filesystem-type-name"
    (guard (exn ((field-type-violation? exn) #t))
      (build-partition #:filesystem-type-name 'symbol)
      #f))

  (test-assert "the content slot defaults to %unset"
    (unset? (partition-content (build-partition))))

  (test-equal "keeps a non-Latin name"
    "苹果"                              ; Chinese, apple (pingguo)
    (partition-name (build-partition #:name "苹果"))))

(test-group "partition-storage"
  (test-eq "name field is the selector symbol"
    'partition (storage-name partition-storage))

  (test-equal "create records no exec calls on a mock runtime"
    '()
    (receive (state) (mock-state)
      ((storage-actions-ref partition-storage 'create)
       (build-partition) (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "mount records no exec calls on a mock runtime"
    '()
    (receive (state) (mock-state)
      ((storage-actions-ref partition-storage 'mount)
       (build-partition) (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "unmount records no exec calls on a mock runtime"
    '()
    (receive (state) (mock-state)
      ((storage-actions-ref partition-storage 'unmount)
       (build-partition) (mock-runtime state))
      (mock-state-replay state)))

  (test-equal "deps yields no edges"
    '()
    ((storage-deps partition-storage) (build-partition))))

(test-end "types/partition")
