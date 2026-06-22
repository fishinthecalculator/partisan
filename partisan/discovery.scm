;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan discovery)
  #:use-module (ice-9 ftw)
  #:export (scheme-files))

;;; This code has been adapted from Guix' guix/discovery.scm.
;;; Check out the original, it's remarkable.

(define (scheme-files directory)
  "Return every file ending with @code{.scm} under DIRECTORY, recursively.
Symlinks pointing to directories are followed; the inode-tracking
@code{visited} set inside @code{file-system-fold} prevents cycles.
Return the empty list when DIRECTORY does not exist or is not a directory."
  (define (leaf name file-stat result)
    (if (string-suffix? ".scm" name)
        (cons name result)
        result))
  (define (skip name file-stat result) result)
  (define (error-handler name file-stat errno result) result)
  (if (and (file-exists? directory)
           (eq? 'directory (stat:type (stat directory))))
      ;; Pass stat (not the default lstat) so symlinks to directories
      ;; are seen as directories and entered.
      (file-system-fold (const #t) leaf skip skip skip error-handler
                        '() directory stat)
      '()))
