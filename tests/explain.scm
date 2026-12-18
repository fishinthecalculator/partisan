;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests explain)
  #:use-module (partisan cli)
  #:use-module (partisan cli explain)
  #:use-module (partisan load)
  #:use-module ((tests helpers files)
                #:select (%data-dir with-temp-layout))
  #:use-module ((tests helpers cli)
                #:select (%vps-layout-path void-port))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

;;; Behaviour tests for (partisan cli explain) and the 'explain'
;;; subcommand.

(define (render-layout path . options)
  (define layout (load-layout path))
  (define port (open-output-string))
  (apply explain-layout layout port options)
  (get-output-string port))

(define (render-vps . options)
  (apply render-layout %vps-layout-path options))

(define (output-lines rendered)
  (string-split rendered #\newline))

(define (leading-whitespace line)
  (or (string-skip line char-whitespace?)
      (string-length line)))

(define (find-line lines substring)
  (find (lambda (line) (string-contains line substring)) lines))

(define (child-indented-past-parent? rendered)
  (define lines (output-lines rendered))
  (define parent (find-line lines "disk \"main\""))
  (define child (find-line lines "gpt \"main-gpt\""))
  (and parent child
       (< (string-contains parent "disk")
          (string-contains child "gpt"))))

(define (count-occurrences text needle)
  (define (scan start total)
    (define found (string-contains text needle start))
    (if found
        (scan (+ found (string-length needle)) (+ total 1))
        total))
  (scan 0 0))

(define (trailing-whitespace? rendered)
  (any (lambda (line)
         (and (not (string-null? line))
              (char-whitespace? (string-ref line
                                            (- (string-length line) 1)))))
       (output-lines rendered)))

(define (unset-fields-omitted? rendered)
  (and (not (string-contains rendered "priority:"))
       (not (string-contains rendered "discard-policy:"))))

(define (unset-fields-shown? rendered)
  (and (string-contains rendered "priority: unset (default)")
       (string-contains rendered "discard-policy: unset (default)")))

;; Return the column at which NEEDLE starts on the line holding HEADING.
(define (column-of rendered heading needle)
  (define line (find-line (output-lines rendered) heading))
  (and line (string-contains line needle)))

(define (explain-cli-output . arguments)
  (define port (open-output-string))
  (define exit-code
    (run (append (list "parti" "explain") arguments)
         #:output port
         #:error-port (void-port)))
  (values exit-code (get-output-string port)))

(define (explain-cli-exit-code . arguments)
  (run (append (list "parti" "explain") arguments)
       #:output (void-port)
       #:error-port (void-port)))

(define (cli-output . arguments)
  (call-with-values (lambda () (apply explain-cli-output arguments))
    (lambda (exit-code output) output)))

(define (read-sexp-output)
  (call-with-input-string (render-vps #:output-format 'sexp) read))

;; A GPT laid out by sizes rather than sectors.
(define %sized-layout
  '(layout
    (disks
     (list
      (disk
       (name "main") (device "/dev/vdb")
       (content
        (gpt
         (name "main-gpt") (device "/dev/vdb") (size '(1 . TB))
         (partitions
          (list
           (partition
            (name "esp") (number 1) (size '(512 . MiB))
            (filesystem-type-name "fat32"))
           (partition
            (name "rest") (number 2) (size 'remaining)
            (filesystem-type-name "ext4")))))))))))

(define (render-sized . options)
  (with-temp-layout %sized-layout "explain-sized"
    (lambda (path) (apply render-layout path options))))

(define %fruit-source
  "(layout
  (disks
   (list
    (disk
     (name \"苹果\")                    ; Chinese, apple (pingguo)
     (device \"/dev/sda\")
     (content
      (gpt
       (name \"яблоко\")                ; Russian, apple (yabloko)
       (device \"/dev/sda\")
       (partitions
        (list
         (partition
          (name \"تفاح\")                ; Arabic, apple (tuffah)
          (number 1) (start-sector 2048) (end-sector 22527)
          (filesystem-type-name \"ext4\")
          (content
           (filesystem
            (name \"ვაშლი\")             ; Georgian, apple (vashli)
            (device \"/dev/sda1\") (format 'ext4)
            (mountpoint \"/マンゴー\"))))  ; Japanese, mango (mangoo)
         (partition
          (name \"梨\")                  ; Chinese, pear (li)
          (number 2) (start-sector 22528) (end-sector 480127)
          (filesystem-type-name \"ext4\")
          (content
           (filesystem
            (name \"груша\")             ; Russian, pear (grusha)
            (device \"/dev/sda2\") (format 'ext4)
            (mountpoint \"/\"))))))))))))
")

;; Write %FRUIT-SOURCE to a temp file with a non-Latin name, run
;; @code{parti explain} on it and return the rendered tree.
(define (explain-fruit-output)
  (define path (string-append (or (getenv "TMPDIR") "/tmp")
                              "/partisan-explain-test-केला.scm")) ; Hindi, banana (kela)
  (call-with-output-file path
    (lambda (file) (format file "~a" %fruit-source))
    #:encoding "UTF-8")
  (dynamic-wind
    (const #t)
    (lambda () (cli-output path))
    (lambda () (when (file-exists? path) (delete-file path)))))

(test-begin "explain")

(test-group "tree"
  (test-assert "heading folds the name field of <disk>"
    (string-contains (render-vps) "disk \"main\""))

  (test-assert "heading folds the name field of <partition>"
    (string-contains (render-vps) "partition \"esp\""))

  (test-assert "child heading is indented past its parent"
    (child-indented-past-parent? (render-vps)))

  (test-assert "children hang off box-drawing branches"
    (and (string-contains (render-vps) "├─ partition \"esp\"")
         (string-contains (render-vps) "└─ partition \"root\"")))

  (test-assert "summary cells follow the heading"
    (string-contains (render-vps) "vfat  /dev/vda1  /boot/efi"))

  (test-equal "cells of nodes of one type are aligned"
    (column-of (render-vps) "partition \"esp\"" "fat32")
    (column-of (render-vps) "partition \"root\"" "ext4"))

  (test-assert "a field set to a non-default value gets its own line"
    (string-contains (render-vps) "needed-for-boot?: #t"))

  (test-assert "no line ends in whitespace"
    (not (trailing-whitespace? (render-vps))))

  (test-assert "the closing line counts the nodes by type"
    (string-contains (render-vps)
                     "1 disk, 1 gpt, 3 partitions, 2 filesystems, 1 swap")))

(test-group "defaults"
  (test-assert "fields left at their default are hidden"
    (unset-fields-omitted? (render-vps)))

  (test-assert "fields set to their default value are hidden"
    (not (string-contains (render-vps) "check?:")))

  (test-assert "the closing line counts the hidden fields"
    (string-contains (render-vps) "18 fields hidden at their default"))

  (test-assert "all? reveals the fields left at their default"
    (unset-fields-shown? (render-vps #:all? #t)))

  (test-assert "all? marks the values equal to the default"
    (string-contains (render-vps #:all? #t) "check?: #t (default)"))

  (test-assert "all? leaves explicit values unmarked"
    (not (string-contains (find-line (output-lines (render-vps #:all? #t))
                                     "needed-for-boot?: #t")
                          "(default)"))))

(test-group "units"
  ;; parted 3.7 prints the same geometry as 537MB, 2147MB and 18.8GB with
  ;; 'unit compact', and 0.50GiB, 2.00GiB and 17.5GiB with 'unit GiB'.
  (test-assert "parted units are the default"
    (and (string-contains (render-vps) "537MB")
         (string-contains (render-vps) "2147MB")
         (string-contains (render-vps) "18.8GB")))

  (test-assert "iec units print binary sizes with one decimal"
    (and (string-contains (render-vps #:units 'iec) "512MiB")
         (string-contains (render-vps #:units 'iec) "2GiB")
         (string-contains (render-vps #:units 'iec) "17.5GiB")))

  (test-assert "sectors units print exact sector counts"
    (and (string-contains (render-vps #:units 'sectors) "1048576s")
         (string-contains (render-vps #:units 'sectors) "36698079s")))

  (test-assert "bytes units print exact byte counts"
    (string-contains (render-vps #:units 'bytes) "536870912B"))

  (test-assert "a size given in bytes is converted"
    (and (string-contains (render-sized) "537MB")
         (string-contains (render-sized #:units 'iec) "512MiB")))

  (test-assert "the size of the medium joins the gpt line"
    (string-contains (render-sized) "1000GB"))

  (test-assert "a partition filling the medium reads remaining"
    (string-contains (render-sized) "remaining"))

  (test-assert "an unknown units style raises &unknown-explain-variant"
    (guard (exception ((unknown-explain-variant? exception) #t))
      (render-vps #:units 'furlongs)
      #f)))

(test-group "charsets"
  (test-assert "ascii draws the tree without box-drawing characters"
    (and (string-contains (render-vps #:charset 'ascii) "|- partition")
         (string-contains (render-vps #:charset 'ascii) "`- partition")
         (not (string-contains (render-vps #:charset 'ascii) "─")))))

(test-group "documentation"
  (test-assert "documentation is off by default"
    (not (string-contains (render-vps)
                          "1 index based GPT slot this partition occupies.")))

  (test-equal "docs? prints each field documentation once"
    1
    (count-occurrences (render-vps #:docs? #t #:width 200)
                       "1 index based GPT slot this partition occupies."))

  (test-assert "docs? keys documentation by type and field"
    (string-contains (render-vps #:docs? #t) "partition.number"))

  (test-assert "docs? strips Texinfo markup"
    (and (not (string-contains (render-vps #:docs? #t) "@code{"))
         (string-contains (render-vps #:docs? #t #:width 200)
                          "mounted before /sbin/init runs.")))

  (test-assert "docs? wraps the documentation to the width"
    (every (lambda (line) (<= (string-length line) 60))
           (member "Fields:"
                   (output-lines (render-vps #:docs? #t #:width 60))))))

(test-group "color"
  (test-assert "no escape sequences by default"
    (not (string-index (render-vps) (integer->char 27))))

  (test-assert "color? adds escape sequences"
    (string-index (render-vps #:color? #t) (integer->char 27))))

(test-group "sexp"
  (test-equal "the S-expression format carries its version"
    '(format-version 1)
    (second (read-sexp-output)))

  (test-equal "the S-expression format starts at the layout node"
    '(node layout #f)
    (list-head (third (read-sexp-output)) 3))

  (test-assert "the S-expression format marks default values"
    (string-contains (render-vps #:output-format 'sexp)
                     "(check? #t #:default)")))

(test-group "non-Latin input"
  (define rendered (explain-fruit-output))

  (test-assert "headings fold non-Latin names"
    (and (string-contains rendered "disk \"苹果\"")
         (string-contains rendered "filesystem \"ვაშლი\"")))

  (test-assert "a non-Latin mountpoint reaches its summary cell"
    (string-contains rendered "/dev/sda1  /マンゴー"))

  (test-equal "cells align after names of equal width in other scripts"
    (column-of rendered "filesystem \"ვაშლი\"" "/dev/sda1")
    (column-of rendered "filesystem \"груша\"" "/dev/sda2"))

  ;; 苹果 takes four terminal columns but two characters.
  (test-equal "cells align after names of double-width characters"
    (+ 2 (column-of rendered "disk \"苹果\"" "/dev/sda"))
    (column-of rendered "gpt \"яблоко\"" "/dev/sda")))

(test-group "run explain"
  (test-equal "explain on the typical VPS layout returns 0"
    0
    (explain-cli-exit-code %vps-layout-path))

  (test-assert "--all surfaces unset fields in the CLI output"
    (unset-fields-shown? (cli-output "--all" %vps-layout-path)))

  (test-assert "--units selects the units style"
    (string-contains (cli-output "--units" "iec" %vps-layout-path)
                     "17.5GiB"))

  (test-equal "--units rejects an unknown style as an argument error"
    2
    (explain-cli-exit-code "--units" "furlongs" %vps-layout-path))

  (test-assert "--format sexp prints the S-expression format"
    (string-prefix? "(explain" (cli-output "--format" "sexp"
                                           %vps-layout-path)))

  (test-assert "--charset ascii selects the ASCII tree"
    (string-contains (cli-output "--charset" "ascii" %vps-layout-path)
                     "`- partition"))

  (test-assert "--docs appends the field documentation"
    (string-contains (cli-output "--docs" %vps-layout-path) "Fields:"))

  (test-assert "no color when the output is not a terminal"
    (not (string-index (cli-output %vps-layout-path) (integer->char 27)))))

(test-end "explain")
