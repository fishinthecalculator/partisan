;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan discovery)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (ice-9 vlist)
  #:use-module (srfi srfi-1)
  #:export (scheme-files
            all-modules
            fold-module-public-variables))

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

;; Convert FILE, a file name under ROOT, to a Guile module name.
(define (file->module-name file root)
  (define name (substring file (string-length root)))
  (define no-extension (string-drop-right name 4))    ; strip ".scm"
  (define parts (filter (negate string-null?)
                        (string-split no-extension #\/)))
  (map string->symbol parts))

(define* (all-modules path #:key (warn (const #t)))
  "Return the interfaces of every Scheme module under PATH, a list whose
entries are either directory names (strings) or pairs:
@code{(DIRECTORY . SUB-DIRECTORY)}.  In case of pairs modules are searched
for beneath SUB-DIRECTORY.  @code{(WARN FILE EXCEPTION)} is called for any
Scheme file that fails to load.  Failing modules are mapped to @code{#f} and
skipped."
  (define (modules-under root walk-directory)
    (filter-map
     (lambda (file)
       (with-exception-handler
           (lambda (exn) (warn file exn) #f)
         (lambda () (resolve-interface (file->module-name file root)))
         #:unwind? #t))
     (scheme-files walk-directory)))
  (append-map
   (lambda (entry)
     (match entry
       ((? string? directory)
        (modules-under directory directory))
       ((root . sub-directory)
        (modules-under root (string-append root "/" sub-directory)))))
   path))

(define (fold-module-public-variables proc init modules)
  "Call (PROC VALUE RESULT) for every public binding of every module in
MODULES, using INIT as the initial value of RESULT.  It is guaranteed to
never traverse the same object twice.  Unbound exported variables are
folded over as @code{#f}."
  (define (module-values module)
    (module-map (lambda (symbol variable)
                  (false-if-exception
                   (variable-ref variable)))
                module))
  (define (value-loop values rest-modules result seen)
    (match values
      (() (module-loop rest-modules result seen))
      ((value . rest-values)
       (if (vhash-assq value seen)
           (value-loop rest-values rest-modules result seen)
           (value-loop rest-values
                       rest-modules
                       (proc value result)
                       (vhash-consq value #t seen))))))
  (define (module-loop modules result seen)
    (match modules
      (() result)
      ((module . rest-modules)
       (value-loop (module-values module) rest-modules result seen))))
  (module-loop modules init vlist-null))
