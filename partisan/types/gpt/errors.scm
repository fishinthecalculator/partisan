;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types gpt errors)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:export (&gpt-non-partition-child
            make-gpt-non-partition-child
            gpt-non-partition-child?
            gpt-non-partition-child-value

            &partition-geometry-conflict
            make-partition-geometry-conflict
            partition-geometry-conflict?
            partition-geometry-conflict-partition

            &partition-geometry-unspecified
            make-partition-geometry-unspecified
            partition-geometry-unspecified?
            partition-geometry-unspecified-partition

            &medium-size-required
            make-medium-size-required
            medium-size-required?
            medium-size-required-partition

            &layout-exceeds-medium
            make-layout-exceeds-medium
            layout-exceeds-medium?
            layout-exceeds-medium-partition
            layout-exceeds-medium-end-sector
            layout-exceeds-medium-last-usable

            &partition-empty
            make-partition-empty
            partition-empty?
            partition-empty-partition
            partition-empty-start-sector
            partition-empty-end-sector

            &partition-slot-unreachable
            make-partition-slot-unreachable
            partition-slot-unreachable?
            partition-slot-unreachable-number
            partition-slot-unreachable-free-slot

            &sector-size-mismatch
            make-sector-size-mismatch
            sector-size-mismatch?
            sector-size-mismatch-device
            sector-size-mismatch-declared
            sector-size-mismatch-observed

            &partition-sector-misaligned
            make-partition-sector-misaligned
            partition-sector-misaligned?
            partition-sector-misaligned-partition
            partition-sector-misaligned-sector-size))

(define-exception-type &gpt-non-partition-child &partisan-error
  make-gpt-non-partition-child gpt-non-partition-child?
  (value gpt-non-partition-child-value))

(define-exception-type &partition-geometry-conflict &partisan-error
  make-partition-geometry-conflict partition-geometry-conflict?
  (partition partition-geometry-conflict-partition))

(define-exception-type &partition-geometry-unspecified &partisan-error
  make-partition-geometry-unspecified partition-geometry-unspecified?
  (partition partition-geometry-unspecified-partition))

(define-exception-type &medium-size-required &partisan-error
  make-medium-size-required medium-size-required?
  (partition medium-size-required-partition))

(define-exception-type &layout-exceeds-medium &partisan-error
  make-layout-exceeds-medium layout-exceeds-medium?
  (partition   layout-exceeds-medium-partition)
  (end-sector  layout-exceeds-medium-end-sector)
  (last-usable layout-exceeds-medium-last-usable))

(define-exception-type &partition-empty &partisan-error
  make-partition-empty partition-empty?
  (partition    partition-empty-partition)
  (start-sector partition-empty-start-sector)
  (end-sector   partition-empty-end-sector))

(define-exception-type &partition-slot-unreachable &partisan-error
  make-partition-slot-unreachable partition-slot-unreachable?
  (number    partition-slot-unreachable-number)
  (free-slot partition-slot-unreachable-free-slot))

(define-exception-type &sector-size-mismatch &partisan-error
  make-sector-size-mismatch sector-size-mismatch?
  (device   sector-size-mismatch-device)
  (declared sector-size-mismatch-declared)
  (observed sector-size-mismatch-observed))

(define-exception-type &partition-sector-misaligned &partisan-error
  make-partition-sector-misaligned partition-sector-misaligned?
  (partition   partition-sector-misaligned-partition)
  (sector-size partition-sector-misaligned-sector-size))
