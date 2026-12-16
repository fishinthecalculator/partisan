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
            layout-exceeds-medium-last-usable))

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
