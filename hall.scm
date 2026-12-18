(hall-description
 (name "partisan")
 (prefix "")
 (postfix "")
 (version "0.0.0")
 (author "Giacomo Leidi")
 (email "therewasa@fishinthecalculator.me")
 (copyright (2026))
 (synopsis "Declarative fronted for libparted")
 (description
  "This package provides a simple declarative DSL to describe\ndisk layouts in Guile Scheme. It is able to apply the layouts to a system using\n@code{guile-parted} and to tell in advance what commands it will run on the\nsystem so that you can review them upfront.  It also includes facilities to\nderive layout definitions from running systems.")
 (home-page "https://codeberg.org/fishinthecalculator/partisan")
 (license gpl3+)
 (dependencies
  (("guile-parted" (parted))
   ("guile-arguments" (arguments))
   ("guile-json" (json))))
 (build-dependencies ())
 (target-dependencies ())
 (skip (".envrc"
        ".direnv"
        "doc/html"
        "doc/info"
        ".*release.scm"
        ".gitignore"
        ".*\\.go$"
        ".*\\.sin$"
        ".*\\.sed$"
        ".*\\.log$"
        ".*\\.trs$"
        ".*\\.header$"
        ".*\\.template$"
        "m4"
        "scripts/hall_refresh.sh"
        "Rules-quot"
        "po/Makevars"
        "po/Makefile.in.in"
        "configure.ac"))
 (features
  ((guix #f)
   (use-guix-specs-for-dependencies #t)
   (native-language-support #f)
   (licensing #t)))
 (files (libraries
         ((directory
           "partisan"
           ((directory
             "parted"
             ((scheme-file "errors")))
            (scheme-file "parted")
            (directory "topology" ((scheme-file "errors")))
            (scheme-file "topology")
            (scheme-file "storage")
            (scheme-file "errors")
            (directory
             "schema"
             ((scheme-file "fields") (scheme-file "summary")))
            (scheme-file "schema")
            (scheme-file "utils")
            (scheme-file "discovery")
            (scheme-file "runtime")
            (scheme-file "log")
            (scheme-file "introspection")
            (directory
             "tools"
             ((scheme-file "util-linux")
              (scheme-file "coreutils")
              (scheme-file "e2fsprogs")
              (scheme-file "xfsprogs")
              (scheme-file "btrfs-progs")
              (scheme-file "dosfstools")))
            (scheme-file "plan")
            (directory
             "types"
             ((scheme-file "disk")
              (scheme-file "partition")
              (directory "gpt" ((scheme-file "errors")))
              (scheme-file "gpt")
              (scheme-file "filesystem")
              (scheme-file "swap")
              (directory "btrfs" ((scheme-file "errors")))
              (scheme-file "btrfs")))
            (scheme-file "load")
            (directory "cli" ((scheme-file "explain")))
            (scheme-file "cli")))))
        (tests ((directory
                 "tests"
                 ((scheme-file "parted")
                  (scheme-file "topology")
                  (scheme-file "storage")
                  (scheme-file "schema")
                  (directory "schema" ((scheme-file "fields")))
                  (scheme-file "runtime")
                  (scheme-file "discovery")
                  (directory
                   "types"
                   ((scheme-file "disk")
                    (scheme-file "partition")
                    (scheme-file "gpt")
                    (scheme-file "filesystem")
                    (scheme-file "filesystem-invariant")
                    (scheme-file "swap")
                    (scheme-file "btrfs")
                    (scheme-file "discovery")))
                  (directory "tools" ((scheme-file "util-linux")))
                  (scheme-file "load")
                  (scheme-file "explain")
                  (scheme-file "cli")
                  (scheme-file "utils")
                  (scheme-file "simulation")
                  (scheme-file "log-writes")))))
        (programs ((directory "scripts" ((in-file "parti")))))
        (documentation ((markdown-file "README") (text-file "COPYING")))
        (infrastructure
         ((directory
           "tests"
           ((directory
             "helpers"
             ((scheme-file "runtime")
              (scheme-file "files")
              (scheme-file "cli")
              (scheme-file "generators")
              (scheme-file "quickcheck")
              (scheme-file "simulator")
              (directory
               "types"
               ((scheme-file "gpt") (scheme-file "swap")))))
            (directory
             "data"
             ((scheme-file "layout-vps")
              (scheme-file "layout-vps-broken")))
            (directory
             "fixtures"
             ((directory
               "partisan"
               ((directory
                 "types"
                 ((scheme-file "test-partition")
                  (scheme-file "test-disk")
                  (scheme-file "test-renamed")))))
              (directory
               "discovery"
               ((text-file "maddy-ferguson")
                (directory
                 "types"
                 ((scheme-file "broken")
                  (scheme-file "laura-palmer")
                  (scheme-file "leland-palmer")
                  (scheme-file "mike")
                  (text-file "notes.txt")
                  (scheme-file "unbound")
                  (directory "sub" ((scheme-file "dale-cooper")))))))))))
          (directory
           "partisan"
           ((directory "tests" ((scheme-file "log-writes")))))
          (directory
           "etc"
           ((directory "fuzz"
                       ((scheme-file "read-table")
                        (scheme-file "afl-read-table")))))
          (in-file "pre-inst-env")
          (scheme-file "guix")
          (text-file ".guix-channel")
          (text-file ".guix-authorizations")
          (scheme-file "hall")
          (scheme-file "manifest")
          (directory
           ".guix"
           ((directory "modules" ((scheme-file "guix-partisan")))))
          (automake-file "Makefile")
          (directory "build-aux" ((scheme-file "test-driver")))))))
