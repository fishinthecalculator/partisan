;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan utils)
  #:use-module (ice-9 textual-ports)
  #:export (set-port-nonblocking!
            read-file
            remove-file*))

(define (set-port-nonblocking! port)
  "Sets PORT's underlying file descriptor to @code{O_NONBLOCK} so a blocking
read suspends the current fiber instead of the OS thread."
  (define flags (fcntl port F_GETFL 0))
  (fcntl port F_SETFL (logior flags O_NONBLOCK)))

(define (read-file path)
  "Return the contents of PATH as a string, or @code{#f} when PATH cannot
be opened, it does not exist or is unreadable."
  (false-if-exception
   (call-with-input-file path get-string-all)))

(define (remove-file* path)
  "Remove PATH, treating its absence as success — the semantics of
@command{rm -f}.  Any other failure (a permission error, say) is raised.
Returns an unspecified value."
  (catch 'system-error
    (lambda () (delete-file path))
    (lambda (key . args)
      (unless (= ENOENT (system-error-errno (cons key args)))
        (apply throw key args)))))
