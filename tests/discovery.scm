;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests discovery)
  #:use-module (partisan discovery)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-64))

;;; Some of this code has been adapted from Guix test/discovery.scm.
;;; Check out the original, it's remarkable.

;;; These tests are based on a temporary tree shaped like follows:
;;;
;;;   <root>/partisan/types/laura-palmer.scm    ; laura-palmer-record
;;;   <root>/partisan/types/maddy-ferguson      ; symlink to <root>/partisan/types
;;;   <root>/partisan/types/sub/dale-cooper.scm ; dale-cooper-record
;;;   <root>/partisan/types/mike.scm            ; shared-record
;;;   <root>/partisan/types/leland-palmer.scm   ; re-exports shared-record
;;;   <root>/partisan/types/unbound.scm         ; exports an undefined name
;;;   <root>/partisan/types/broken.scm          ; raises on load
;;;   <root>/partisan/types/notes.txt           ; non-Scheme, must be ignored

(define %fixture-root (mkdtemp "/tmp/partisan-discovery-test-XXXXXX"))

(define (make-directory-recursive name)
  (unless (file-exists? name)
    (let ((parent (dirname name)))
      (unless (or (string=? parent name) (string=? parent "/"))
        (make-directory-recursive parent)))
    (mkdir name)))

(define (write-fixture-file relative content)
  (let ((fixture-file (string-append %fixture-root "/" relative)))
    (make-directory-recursive (dirname fixture-file))
    (call-with-output-file fixture-file
      (lambda (port) (display content port)))
    fixture-file))

(define (make-fixture-symlink relative relative-target)
  (let ((fixture-symlink (string-append %fixture-root "/" relative))
        (target (string-append %fixture-root "/" relative-target)))
    (symlink target fixture-symlink)
    fixture-symlink))

(define (delete-tree path)
  (file-system-fold (const #t)
                    (lambda (file stat result) (delete-file file) result)
                    (lambda (directory stat result) result)
                    (lambda (directory stat result) (rmdir directory) result)
                    (lambda (file stat result) result)
                    (lambda (file stat errno result) result)
                    #t path))

(define (record-warning file exception warnings)
  ;; Allows to write outside static scope.
  (variable-set! warnings
                 (cons (cons file exception)
                       (variable-ref warnings))))

(define-exception-type &fake-error
  &error
  make-fake-error
  fake-error?)

(define %types-directory
  (string-append %fixture-root "/partisan/types"))

(define %laura-palmer-path
  (write-fixture-file
   "partisan/types/laura-palmer.scm"
   "(define-module (partisan types laura-palmer) #:export (laura-palmer-record))
(define laura-palmer-record '(laura-palmer))
"))

(define %maddy-ferguson-path
  (make-fixture-symlink "partisan/maddy-ferguson" "partisan/types"))

(define %dale-cooper-path
  (write-fixture-file
   "partisan/types/sub/dale-cooper.scm"
   "(define-module (partisan types sub dale-cooper) #:export (dale-cooper-record))
(define dale-cooper-record '(dale-cooper))
"))

(define %mike-path
  (write-fixture-file
   "partisan/types/mike.scm"
   "(define-module (partisan types mike) #:export (shared-record))
(define shared-record '(shared))
"))

(define %leland-palmer-path
  (write-fixture-file
   "partisan/types/leland-palmer.scm"
   "(define-module (partisan types leland-palmer)
  #:use-module (partisan types mike)
  #:re-export (shared-record))
"))

(define %unbound-path
  (write-fixture-file
   "partisan/types/unbound.scm"
   "(define-module (partisan types unbound) #:export (defined-export undefined-export))
(define defined-export '(defined))
"))

(define %broken-path
  (write-fixture-file
   "partisan/types/broken.scm"
   "(define-module (partisan types broken) #:export (anything))
(define anything (this-symbol-is-not-defined-anywhere))
"))

(define %notes-path
  (write-fixture-file "partisan/types/notes.txt"
                      "This is not a Scheme file.\n"))

(add-to-load-path %fixture-root)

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
    ;; %fixture-root/partisan/maddy-ferguson is a symlink to
    ;; %fixture-root/partisan/types.
    (any (lambda (file) (string-suffix? "/laura-palmer.scm" file))
         (scheme-files %maddy-ferguson-path))))

(test-group "all-modules"
  (define warned (make-variable '()))

  (define modules-from-pair
    (all-modules `((,%fixture-root . "partisan/types"))
                 #:warn (cut record-warning <> <> warned)))

  (test-assert "module names are sound"
    (and (find (lambda (module)
                 (equal? (module-name module) '(partisan types laura-palmer)))
               modules-from-pair)
         (find (lambda (module)
                 (equal? (module-name module) '(partisan types sub dale-cooper)))
               modules-from-pair)))

  (test-assert "a module that raises on load raises a warning and is skipped"
    (and (not (find (lambda (module)
                      (equal? (module-name module) '(partisan types broken)))
                    modules-from-pair))
         (find (lambda (entry) (string=? (car entry) %broken-path))
               (variable-ref warned))))

  (test-assert "warnings are catched"
    ;; By passing all-modules the types directory itself, the module
    ;; name for laura-palmer.scm is just (laura-palmer).  resolve-interface
    ;; won't find (laura-palmer), so a warning will be raised.
    (let ((warnings (make-variable '())))
      (all-modules (list %types-directory)
                   #:warn (cut record-warning <> <> warnings))
      (find (lambda (entry) (string=? (car entry) %laura-palmer-path))
            (variable-ref warnings)))))

(test-group "fold-module-public-variables"
  (define laura-palmer-interface
    (resolve-interface '(partisan types laura-palmer)))
  (define dale-cooper-interface
    (resolve-interface '(partisan types sub dale-cooper)))
  (define mike-interface
    (resolve-interface '(partisan types mike)))
  (define leland-palmer-interface
    (resolve-interface '(partisan types leland-palmer)))
  (define unbound-interface
    (resolve-interface '(partisan types unbound)))

  (test-equal "INIT is returned unchanged when MODULES is empty"
    'initial
    (fold-module-public-variables (lambda (value result)
                                    (error "PROC must not be called"))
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
    (let ((values (fold-module-public-variables cons '()
                                                (list unbound-interface))))
      (and (member '(defined) values)
           (member #f values))))

  (test-assert "exceptions raised by PROC propagates to the caller"
    (guard (exception ((fake-error? exception) #t))
      (fold-module-public-variables
       (lambda (value result)
         (raise-exception (make-fake-error)))
       '()
       (list laura-palmer-interface))
      #f)))

(test-end "discovery")

(delete-tree %fixture-root)
;; Dropping %fixture-root cleans the search path, but Guile keeps the loaded
;; (partisan types laura-palmer) ... interfaces in its global module cache.
;; If this test is executed in a long running runner, a later
;; (resolve-interface '(partisan types laura-palmer)) would still return the
;; cached interface even though the source file is gone.
(set! %load-path (delete %fixture-root %load-path))
