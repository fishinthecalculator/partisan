;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types disk)
  #:use-module (partisan parted)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (partisan types disk)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-64))

;;; The tests below drive the public surface of (partisan types disk):
;;; schema rejection of malformed values, the selector-symbol
;;; bound on disk-storage, and the noop nature of the three channels.
;;; Nothing here pokes private helpers, asserts on slot defaults, or
;;; exercises (guix records) machinery.

(define %valid-content
  ;; Any struct value satisfies the %layout-node sanitiser; a
  ;; <gpt-table> from (partisan parted) gives a stable instance with no
  ;; coupling to (partisan types gpt).
  (gpt-table (device "/dev/sda")))

(test-begin "types/disk")

(test-group "schema"
  (test-assert "rejects a non-string name"
    (guard (exn ((field-type-violation? exn) #t))
      (disk (name 'not-a-string) (device "/dev/sda") (content %valid-content))
      #f))

  (test-assert "rejects a non-absolute device path"
    (guard (exn ((field-type-violation? exn) #t))
      (disk (name "d") (device "relative") (content %valid-content))
      #f))

  (test-equal "keeps a non-Latin name and device"
    '("груша"                           ; Russian, pear (grusha)
      "/dev/disk/by-id/груша")
    (receive (d) (disk (name "груша") (device "/dev/disk/by-id/груша")
                       (content %valid-content))
      (list (disk-name d) (disk-device d))))

  (test-assert "rejects a non-struct content value"
    (guard (exn ((field-type-violation? exn) #t))
      (disk (name "d") (device "/dev/sda") (content "not-a-struct"))
      #f)))

(test-group "disk-storage"
  (test-eq "name field is the selector symbol"
    'disk (storage-name disk-storage))

  (test-equal "create records no exec calls on a mock runtime"
    '()
    (receive (state) (mock-state)
      (define rt (mock-runtime state))
      (define d (disk (name "d") (device "/dev/sda")
                      (content %valid-content)))
      ((storage-actions-ref disk-storage 'create) d rt)
      (mock-state-replay state)))

  (test-equal "mount records no exec calls on a mock runtime"
    '()
    (receive (state) (mock-state)
      (define rt (mock-runtime state))
      (define d (disk (name "d") (device "/dev/sda")
                      (content %valid-content)))
      ((storage-actions-ref disk-storage 'mount) d rt)
      (mock-state-replay state)))

  (test-equal "unmount records no exec calls on a mock runtime"
    '()
    (receive (state) (mock-state)
      (define rt (mock-runtime state))
      (define d (disk (name "d") (device "/dev/sda")
                      (content %valid-content)))
      ((storage-actions-ref disk-storage 'unmount) d rt)
      (mock-state-replay state)))

  (test-equal "deps yields no edges"
    '()
    ((storage-deps disk-storage)
     (disk (name "d") (device "/dev/sda") (content %valid-content)))))

(test-end "types/disk")
