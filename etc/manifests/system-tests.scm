;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2016, 2018-2020, 2022 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;; Borrowed in shape from sops-guix/etc/manifests/system-tests.scm:1-93,
;; itself adapted from the Guix mainline system-tests manifest.

(use-modules (partisan tests)
             ((gnu tests) #:select (system-test
                                    system-test-name
                                    system-test-value))
             (gnu packages package-management)
             ((guix gexp) #:select (local-file))
             (guix monads)
             ((guix profiles) #:select (manifest manifest-entry))
             (guix store)
             ((guix git-download) #:select (git-predicate))
             ((guix utils) #:select (current-source-directory))
             (git)
             (ice-9 match))

(define (source-commit directory)
  "Return the commit of the head of DIRECTORY or #f if it could not be
determined."
  (let ((repository #f))
    (catch 'git-error
      (lambda ()
        (set! repository (repository-open directory))
        (let* ((head   (repository-head repository))
               (target (reference-target head))
               (commit (oid->string target)))
          (repository-close! repository)
          commit))
      (lambda _
        (when repository
          (repository-close! repository))
        #f))))

(define (tests-for-current-partisan source commit)
  "Return a list of tests to perform, using partisan built from SOURCE."
  ;; Honor the 'TESTS' environment variable so that one can select a
  ;; subset of tests to run in the usual way:
  ;;
  ;;   TESTS=parted guix build -m etc/manifests/system-tests.scm
  (let ((guix (channel-source->package source #:commit commit)))
    (map (lambda (test)
           (system-test
            (inherit test)
            (value (store-parameterize ((current-guix-package guix))
                     (system-test-value test)))))
         (match (getenv "TESTS")
           (#f
            (all-system-tests))
           ((= string-tokenize (tests ...))
            (filter (lambda (test)
                      (member (system-test-name test) tests))
                    (all-system-tests)))))))

(define (system-test->manifest-entry test)
  "Return a manifest entry for TEST, a system test."
  (manifest-entry
    (name (string-append "test." (system-test-name test)))
    (version "0")
    (item test)))

(define (system-test-manifest)
  "Return a manifest containing the requested system tests."
  (define source
    (string-append (current-source-directory) "/../.."))

  (define commit
    (source-commit source))

  (let* ((source (local-file source
                             (if commit
                                 (string-append "partisan-"
                                                (string-take commit 7))
                                 "partisan-source")
                             #:recursive? #t
                             #:select?
                             (or (git-predicate source)
                                 (const #t))))
         (tests  (tests-for-current-partisan source commit)))
    (format (current-error-port) "Selected ~a system tests...~%"
            (length tests))

    (manifest (map system-test->manifest-entry tests))))

(system-test-manifest)
