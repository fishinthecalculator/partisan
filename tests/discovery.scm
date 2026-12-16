;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests discovery)
  #:use-module (partisan discovery)
  #:use-module (partisan errors)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-64))

;;; Some of this code has been adapted from Guix test/discovery.scm.
;;; Check out the original, it's remarkable.

;;; These tests are based on the fixture tree under tests/fixtures/discovery.
;;; The test environment puts tests/fixtures on GUILE_LOAD_PATH, so its
;;; modules are named (discovery ...):
;;;
;;;   <root>/discovery/types/laura-palmer.scm    ; laura-palmer-record
;;;   <root>/discovery/maddy-ferguson            ; symlink to <root>/discovery/types
;;;   <root>/discovery/types/sub/dale-cooper.scm ; dale-cooper-record
;;;   <root>/discovery/types/mike.scm            ; shared-record
;;;   <root>/discovery/types/leland-palmer.scm   ; re-exports shared-record
;;;   <root>/discovery/types/unbound.scm         ; exports an undefined name
;;;   <root>/discovery/types/broken.scm          ; raises on load
;;;   <root>/discovery/types/notes.txt           ; non-Scheme, must be ignored

(define %fixture-root
  (string-append (or (getenv "abs_top_srcdir") ".") "/tests/fixtures"))

(define (fixture-path relative)
  (string-append %fixture-root "/" relative))

(define (record-warning file exception warnings)
  ;; Allows to write outside static scope.
  (variable-set! warnings
                 (cons (cons file exception)
                       (variable-ref warnings))))

(define-exception-type &fake-error
  &partisan-error
  make-fake-error
  fake-error?)

(define (fake-error)
  (make-exception
   (make-fake-error)
   (make-exception-with-message "fake error raised by a test procedure")
   (make-exception-with-origin 'partisan)))

(define %types-directory (fixture-path "discovery/types"))
(define %maddy-ferguson-path (fixture-path "discovery/maddy-ferguson"))
(define %laura-palmer-path (fixture-path "discovery/types/laura-palmer.scm"))
(define %dale-cooper-path (fixture-path "discovery/types/sub/dale-cooper.scm"))
(define %mike-path (fixture-path "discovery/types/mike.scm"))
(define %leland-palmer-path (fixture-path "discovery/types/leland-palmer.scm"))
(define %unbound-path (fixture-path "discovery/types/unbound.scm"))
(define %broken-path (fixture-path "discovery/types/broken.scm"))

(define (warning-for-laura-palmer)
  (define warnings (make-variable '()))
  (all-modules (list %types-directory)
               #:warn (cut record-warning <> <> warnings))
  (find (lambda (entry) (string=? (car entry) %laura-palmer-path))
        (variable-ref warnings)))

(define (unbound-export-visited-as-false? interface)
  (define visited (fold-module-public-variables cons '() (list interface)))
  (and (member '(defined) visited)
       (member #f visited)))

(test-begin "discovery")

(test-group "scheme-files"
  (test-equal "non existent directory returns the empty list"
    '()
    (scheme-files
     (string-append %fixture-root "/the-giant")))

  (test-equal "every Scheme file is returned, non Scheme files are ignored"
    (sort (list %laura-palmer-path %dale-cooper-path %mike-path %leland-palmer-path
                %unbound-path %broken-path)
          string<?)
    (sort (scheme-files %types-directory) string<?))

  (test-assert "scheme-files recurses in symlinks to directories"
    ;; %fixture-root/discovery/maddy-ferguson is a symlink to
    ;; %fixture-root/discovery/types.
    (any (lambda (file) (string-suffix? "/laura-palmer.scm" file))
         (scheme-files %maddy-ferguson-path))))

(test-group "all-modules"
  (define warned (make-variable '()))

  (define modules-from-pair
    (all-modules `((,%fixture-root . "discovery/types"))
                 #:warn (cut record-warning <> <> warned)))

  (test-assert "module names are sound"
    (and (find (lambda (module)
                 (equal? (module-name module) '(discovery types laura-palmer)))
               modules-from-pair)
         (find (lambda (module)
                 (equal? (module-name module) '(discovery types sub dale-cooper)))
               modules-from-pair)))

  (test-assert "a module that raises on load raises a warning and is skipped"
    (and (not (find (lambda (module)
                      (equal? (module-name module) '(discovery types broken)))
                    modules-from-pair))
         (find (lambda (entry) (string=? (car entry) %broken-path))
               (variable-ref warned))))

  (test-assert "warnings are catched"
    ;; By passing all-modules the types directory itself, the module
    ;; name for laura-palmer.scm is just (laura-palmer).  resolve-interface
    ;; won't find (laura-palmer), so a warning will be raised.
    (warning-for-laura-palmer)))

(test-group "fold-module-public-variables"
  (define laura-palmer-interface
    (resolve-interface '(discovery types laura-palmer)))
  (define dale-cooper-interface
    (resolve-interface '(discovery types sub dale-cooper)))
  (define mike-interface
    (resolve-interface '(discovery types mike)))
  (define leland-palmer-interface
    (resolve-interface '(discovery types leland-palmer)))
  (define unbound-interface
    (resolve-interface '(discovery types unbound)))

  (test-equal "INIT is returned unchanged when MODULES is empty"
    'initial
    (fold-module-public-variables (lambda (value result)
                                    (raise-exception (fake-error)))
                                  'initial
                                  '()))

  (test-assert "every exported value is visited"
    (lset= equal?
           (list '(laura-palmer) '(dale-cooper))
           (fold-module-public-variables cons '()
                                         (list laura-palmer-interface dale-cooper-interface))))

  (test-equal "re-exported values are visited at most once"
    (list '(shared))
    (fold-module-public-variables cons '()
                                  (list mike-interface leland-palmer-interface)))

  (test-assert "unbound exported variables surface as #f, fold continues"
    (unbound-export-visited-as-false? unbound-interface))

  (test-assert "exceptions raised by PROC propagates to the caller"
    (guard (exception ((fake-error? exception) #t))
      (fold-module-public-variables
       (lambda (value result)
         (raise-exception (fake-error)))
       '()
       (list laura-palmer-interface))
      #f)))

(test-end "discovery")
