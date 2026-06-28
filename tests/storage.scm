;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests storage)
  #:use-module (partisan errors)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan storage)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

(define (make-directory-recursive name)
  (unless (file-exists? name)
    (let ((parent (dirname name)))
      (unless (or (string=? parent name) (string=? parent "/"))
        (make-directory-recursive parent)))
    (mkdir name)))

(define (write-fixture-file root relative content)
  (let ((path (string-append root "/" relative)))
    (make-directory-recursive (dirname path))
    (call-with-output-file path
      (lambda (port) (display content port)))
    path))

(define (delete-tree path)
  (file-system-fold (const #t)
                    (lambda (file stat result) (delete-file file) result)
                    (lambda (directory stat result) result)
                    (lambda (directory stat result) (rmdir directory) result)
                    (lambda (file stat result) result)
                    (lambda (file stat errno result) result)
                    #t path))

(define %laura-palmer-source
  "(define-module (partisan types laura-palmer)
   #:use-module (partisan schema)
   #:use-module (partisan schema fields)
   #:use-module (partisan storage)
   #:export (laura-palmer-storage))
(define-schema <laura-palmer> laura-palmer make-laura-palmer
               laura-palmer? laura-palmer-schema
  (name laura-palmer-record-name %string \"Identifier.\"))
(define laura-palmer-storage
  (storage
   (name 'laura-palmer)
   (schema laura-palmer-schema)
   (actions
    (list (storage-action 'create  (lambda (self runtime) #t))
          (storage-action 'mount   (lambda (self runtime) #t))
          (storage-action 'unmount (lambda (self runtime) #t))))))
")

(define %dale-cooper-source
  "(define-module (partisan types dale-cooper)
   #:use-module (partisan schema)
   #:use-module (partisan schema fields)
   #:use-module (partisan storage)
   #:export (dale-cooper-storage))
(define-schema <dale-cooper> dale-cooper make-dale-cooper
               dale-cooper? dale-cooper-schema
  (name dale-cooper-record-name %string \"Identifier.\"))
(define dale-cooper-storage
  (storage
   (name 'dale-cooper)
   (schema dale-cooper-schema)
   (actions
    (list (storage-action 'create  (lambda (self runtime) #t))
          (storage-action 'mount   (lambda (self runtime) #t))
          (storage-action 'unmount (lambda (self runtime) #t))))))
")

(define %maddy-ferguson-source
  "(define-module (partisan types maddy-ferguson)
   #:use-module (partisan schema)
   #:use-module (partisan schema fields)
   #:use-module (partisan storage)
   #:export (maddy-ferguson-storage))
(define-schema <maddy-ferguson> maddy-ferguson make-maddy-ferguson
               maddy-ferguson? maddy-ferguson-schema
  (name maddy-ferguson-record-name %string \"Identifier.\"))
(define maddy-ferguson-storage
  (storage
   (name 'laura-palmer)
   (schema maddy-ferguson-schema)
   (actions
    (list (storage-action 'create  (lambda (self runtime) #t))
          (storage-action 'mount   (lambda (self runtime) #t))
          (storage-action 'unmount (lambda (self runtime) #t))))))
")

(define %clean-root
  (mkdtemp "/tmp/partisan-types-clean-XXXXXX"))

(define %conflicting-root
  (mkdtemp "/tmp/partisan-types-conflict-XXXXXX"))

(write-fixture-file %clean-root "partisan/types/laura-palmer.scm"
                    %laura-palmer-source)
(write-fixture-file %clean-root "partisan/types/dale-cooper.scm"
                    %dale-cooper-source)

(write-fixture-file %conflicting-root "partisan/types/laura-palmer.scm"
                    %laura-palmer-source)
(write-fixture-file %conflicting-root "partisan/types/maddy-ferguson.scm"
                    %maddy-ferguson-source)

(add-to-load-path %clean-root)
(add-to-load-path %conflicting-root)

(test-begin "types")

(test-group "fold-storages"
  (test-assert "every storage reachable through the search path can be folded
over"
    (parameterize ((%partisan-storage-path (list %clean-root)))
      (let ((names (fold-storages
                    (lambda (s acc) (cons (storage-name s) acc))
                    '())))
        (and (memq 'laura-palmer names)
             (memq 'dale-cooper names)
             #t))))

  (test-equal "an empty search path folds to the seed value"
    'seed
    (parameterize ((%partisan-storage-path '()))
      (fold-storages (lambda (s acc) (error "must not run")) 'seed))))

(test-group "find-storages-by-name"
  (test-assert "looks up a registered storage by its name"
    (parameterize ((%partisan-storage-path (list %clean-root)))
      (eq? 'laura-palmer (storage-name (find-storages-by-name 'laura-palmer)))))

  (test-assert "raises &unknown-storage-type for an unregistered name"
    (parameterize ((%partisan-storage-path (list %clean-root)))
      (guard (exception ((unknown-storage-type? exception)
                         (eq? 'audrey-horne
                              (unknown-storage-type-name exception))))
        (find-storages-by-name 'audrey-horne)
        #f)))

  (test-assert "the &unknown-storage-type exception is a &partisan-error"
    (parameterize ((%partisan-storage-path (list %clean-root)))
      (guard (exception ((partisan-error? exception) #t))
        (find-storages-by-name 'audrey-horne)
        #f))))

(test-end "types")

(delete-tree %clean-root)
(delete-tree %conflicting-root)
(set! %load-path (delete %clean-root %load-path))
(set! %load-path (delete %conflicting-root %load-path))
