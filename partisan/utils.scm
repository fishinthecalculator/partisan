;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan utils)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 textual-ports)
  #:export (set-port-nonblocking!
            read-file
            resolve-path
            unescape-procfs-field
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
   (call-with-input-file path get-string-all #:encoding "UTF-8")))

(define (resolve-path path)
  "Return the absolute file name PATH names once every symbolic link is
followed, such as @file{/dev/sda1} for
@file{/dev/disk/by-id/ata-DISK-part1}, or PATH when it can't be resolved,
for example because it does not exist."
  (or (false-if-exception (canonicalize-path path)) path))

(define (unescape-procfs-field field)
  "Return FIELD, a column of @file{/proc/mounts} or @file{/proc/swaps},
with its octal escapes such as @code{\\040} replaced by the characters
they stand for."
  ;; The kernel escapes space, tab, newline and backslash in the paths of
  ;; these files as a backslash and three octal digits: fstab(5) from
  ;; util-linux 2.42.2, and swap_show in mm/swapfile.c, which calls
  ;; seq_file_path with " \t\n\\":
  ;;   <https://github.com/torvalds/linux/blob/v6.12/mm/swapfile.c>
  (define (octal-digit? char)
    (and (char<=? #\0 char) (char<=? char #\7)))
  (define (unescape chars)
    (match chars
      (() '())
      ((#\\ (? octal-digit? a) (? octal-digit? b) (? octal-digit? c) . rest)
       (cons (integer->char (string->number (string a b c) 8))
             (unescape rest)))
      ((char . rest) (cons char (unescape rest)))))
  (list->string (unescape (string->list field))))

(define (remove-file* path)
  "Remove PATH, like @command{rm -f}."
  (define (absent-file-error? exception)
    (and (eq? 'system-error (exception-kind exception))
         (= ENOENT (system-error-errno
                    (cons 'system-error (exception-args exception))))))
  (with-exception-handler
      (lambda (exception)
        (unless (absent-file-error? exception)
          (raise-exception exception)))
    (lambda () (delete-file path))
    #:unwind? #t))
