;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan utils)
  #:export (set-port-nonblocking!))

(define (set-port-nonblocking! port)
  "Sets PORT's underlying file descriptor to @code{O_NONBLOCK} so a blocking
read suspends the current fiber instead of the OS thread."
  (let ((flags (fcntl port F_GETFL 0)))
    (fcntl port F_SETFL (logior flags O_NONBLOCK))))
