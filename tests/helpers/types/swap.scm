;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers types swap)
  #:use-module (partisan schema fields)
  #:use-module (partisan types swap)
  #:export (build-swap))

(define* (build-swap #:key (name "swap") (device "/dev/sda3")
                     (priority %unset) (discard-policy %unset) (uuid %unset))
  "Return a swap record; each field can be overridden by keyword."
  (swap (name name) (device device)
        (priority priority)
        (discard-policy discard-policy)
        (uuid uuid)))
