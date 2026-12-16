;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan tools coreutils)
  #:use-module (partisan runtime)
  #:use-module (ice-9 receive)
  #:export (make-directory*!
            make-temporary-directory!
            truncate-file!
            change-file-mode!
            copy-blocks!))

;;;
;;; Runners for the coreutils commands partisan shells out to.  Native
;;; replacements such as 'read-file' live in (partisan utils).
;;;

(define (make-directory*! runtime path)
  "Create PATH and any missing parents with @command{mkdir -p} through
RUNTIME."
  ((runtime-exec runtime) "mkdir" "-p" path))

(define (make-temporary-directory! runtime)
  "Create a temporary directory through RUNTIME and return its name, or
@code{#f} on failure."
  (define (non-empty text)
    (and (not (string-null? text)) text))
  (receive (exit stdout stderr)
      ((runtime-capture runtime) "mktemp" "-d")
    (and (eqv? exit 0)
         (string? stdout)
         (non-empty (string-trim-right stdout)))))

(define (truncate-file! runtime path size)
  "Set PATH's length to SIZE bytes with @command{truncate -s} through
RUNTIME."
  ((runtime-exec runtime) "truncate" "-s" (number->string size) path))

(define (change-file-mode! runtime path mode)
  "Set the permission bits of PATH to MODE, an octal string such as
@code{\"600\"}, with @command{chmod} through RUNTIME."
  ((runtime-exec runtime) "chmod" mode path))

(define (copy-blocks! runtime input output block-size seek)
  "Splice INPUT into OUTPUT at SEEK blocks of BLOCK-SIZE bytes with
@command{dd conv=notrunc,sparse status=none} through RUNTIME."
  ((runtime-exec runtime)
   "dd"
   (string-append "if=" input)
   (string-append "of=" output)
   (string-append "bs=" (number->string block-size))
   (string-append "seek=" (number->string seek))
   "conv=notrunc,sparse"
   "status=none"))
