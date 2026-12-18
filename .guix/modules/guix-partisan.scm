;;; SPDX-License-Identifier: GPL-3.0-or-later

(define-module (guix-partisan)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages disk)
  #:use-module (gnu packages guile)
  #:use-module (gnu packages guile-xyz)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages texinfo)
  #:use-module (guix build-system gnu)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (guix-lib-guix-records)
  #:use-module (srfi srfi-1))

(define %source-dir
  (dirname (dirname (current-source-directory))))

;; From https://guix.gnu.org/en/blog/2023/from-development-environments-to-continuous-integrationthe-ultimate-guide-to-software-development-with-guix/
(define vcs-file?
  ;; Return true if the given file is under version control.
  (or (git-predicate %source-dir)
      (const #t)))                                ;not in a Git checkout

(define partisan-git-source
  (local-file "../.." "partisan-checkout"
              #:recursive? #t
              #:select? vcs-file?))

;; guile-quickcheck with test-case shrinking, which the property tests
;; need to report small counterexamples.
(define-public guile-quickcheck/shrinking
  (package
    (inherit guile-quickcheck)
    (version (string-append (package-version guile-quickcheck)
                            "-shrinking"))
    (source
     (origin
       (inherit (package-source guile-quickcheck))
       (patches
        (list (local-file "../patches/guile-quickcheck-shrinking.patch")))))))

;; GNU Parted with the GPT name field cleared before each rename.
(define-public parted/partisan
  (package
    (inherit parted)
    (name "parted-partisan")
    (source
     (origin
       (inherit (package-source parted))
       (patches
        (cons (local-file "../patches/parted-gpt-clear-partition-name.patch")
              (origin-patches (package-source parted))))))))

(define-public guile-parted/partisan
  (package
    (inherit guile-parted)
    (name "guile-parted-partisan")
    (inputs (modify-inputs (package-inputs guile-parted)
              (replace "parted" parted/partisan)))))

;; The Guile libraries partisan uses.
(define %guile-dependencies
  (list guile-arguments
        guile-json-4
        guile-parted/partisan
        guix-lib-guix-records.git))

(define (guile-dependency-closure)
  (delete-duplicates
   (append %guile-dependencies
           (append-map (lambda (dependency)
                         (map second
                              (package-transitive-propagated-inputs
                               dependency)))
                       %guile-dependencies))
   eq?))

(define-public partisan.git
  (package
   (name "partisan.git")
   (version "0.0.0")
   (source partisan-git-source)
   (build-system gnu-build-system)
   (arguments
    (list
     #:modules `(((guix build guile-build-system)
                  #:select
                  (target-guile-effective-version))
                 ,@%default-gnu-modules)
     #:phases
     (with-imported-modules `((guix build guile-build-system)
                              ,@%default-gnu-imported-modules)
       #~(modify-phases %standard-phases
           ;; tests/simulation.scm uses a random seed unless PARTISAN_SEED
           ;; is set.  Pin it so that the build is reproducible.
           (add-before 'check 'pin-property-seed
             (lambda _
               (setenv "PARTISAN_SEED" "20261217")))
           (add-after 'install 'wrap-binaries
             (lambda _
               (define version (target-guile-effective-version))
               (define site-ccache (string-append "/lib/guile/"
                                                  version "/site-ccache"))
               (define site (string-append "/share/guile/site/" version))
               (define (dep-path env path)
                 (list env ":" 'prefix
                       (map (lambda (directory)
                              (string-append directory path))
                            (list #$output
                                  #$@(guile-dependency-closure)))))
               (define bin (string-append (ungexp output) "/bin/"))
               (wrap-program (string-append bin "parti")
                 (dep-path "GUILE_LOAD_PATH" site)
                 (dep-path "GUILE_LOAD_COMPILED_PATH" site-ccache))))
           ;; 'make check' loads modules from the source tree, so it can't
           ;; tell when a module the program needs is missing from SOURCES
           ;; and therefore not installed.  Run the installed program, in an
           ;; empty environment so it can't pick up a 'guile' from PATH.
           (add-after 'wrap-binaries 'check-installed-program
             (lambda* (#:key tests? #:allow-other-keys)
               (when tests?
                 (invoke (which "env") "-i"
                         (string-append #$output "/bin/parti") "--help"))))))))

   (native-inputs
    (list autoconf
          automake
          ;; Tests need UTF8 strings.
          (make-glibc-utf8-locales
           glibc
           #:locales (list "it_IT")
           #:name "partisan-test-utf8-locales")
          guile-quickcheck/shrinking
          pkg-config
          texinfo))
   (inputs (list bash-minimal util-linux guile-3.0-latest))
   (propagated-inputs %guile-dependencies)
   (synopsis "Declarative fronted for libparted")
   (description "This package provides a simple declarative DSL to describe
disk layouts in Guile Scheme. It is able to apply the layouts to a system using
@code{guile-parted} and to tell in advance what commands it will run on the
system so that you can review them upfront.  It also includes facilities to
derive layout definitions from running systems.")
   (home-page "https://codeberg.org/fishinthecalculator/partisan")
   (license license:gpl3+)))

partisan.git
