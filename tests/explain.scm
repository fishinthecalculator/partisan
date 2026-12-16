;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests explain)
  #:use-module (partisan cli)
  #:use-module (partisan cli explain)
  #:use-module (partisan load)
  #:use-module ((tests helpers files)
                #:select (%data-dir))
  #:use-module ((tests helpers cli)
                #:select (%vps-layout-path void-port))
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

;;; Behaviour tests for (partisan cli explain) and the 'explain'
;;; subcommand.

(define (render-vps)
  (define layout (load-layout %vps-layout-path))
  (define port   (open-output-string))
  (explain-layout layout port)
  (get-output-string port))

(define (render-vps/show-unset)
  (define layout (load-layout %vps-layout-path))
  (define port   (open-output-string))
  (explain-layout layout port #:show-unset? #t)
  (get-output-string port))

(define (leading-whitespace line)
  (or (string-skip line char-whitespace?)
      (string-length line)))

(define (find-line lines substring)
  (find (lambda (line) (string-contains line substring)) lines))

(define (child-indented-past-parent? rendered)
  (define lines (string-split rendered #\newline))
  (define parent (find-line lines "disk \"main\""))
  (define child (find-line lines "gpt \"main-gpt\""))
  (and parent child
       (< (leading-whitespace parent)
          (leading-whitespace child))))

(define (unset-fields-omitted? rendered)
  (and (not (string-contains rendered "priority:"))
       (not (string-contains rendered "discard-policy:"))))

(define (unset-fields-shown? rendered)
  (and (string-contains rendered "priority:")
       (string-contains rendered "discard-policy:")))

(define (explain-show-unset-output)
  (define port (open-output-string))
  (run (list "parti" "explain" "--show-unset" %vps-layout-path)
       #:output port
       #:error-port (void-port))
  (get-output-string port))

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
  (define port (open-output-string))
  (call-with-output-file path
    (lambda (file) (format file "~a" %fruit-source))
    #:encoding "UTF-8")
  (dynamic-wind
    (const #t)
    (lambda ()
      (run (list "parti" "explain" path)
           #:output port
           #:error-port (void-port))
      (get-output-string port))
    (lambda () (when (file-exists? path) (delete-file path)))))

(test-begin "explain")

(test-group "explain-layout"
  (test-assert "non-empty rendering of the VPS layout"
    (positive? (string-length (render-vps))))

  (test-assert "heading folds in the toplevel selector"
    (string-contains (render-vps) "layout"))

  (test-assert "heading folds the name field of <disk>"
    (string-contains (render-vps) "disk \"main\""))

  (test-assert "heading folds the name field of <partition>"
    (string-contains (render-vps) "partition \"esp\""))

  (test-assert "scalar field row prints field-name: value"
    (string-contains (render-vps) "mountpoint: \"/\""))

  (test-assert "scalar field row carries the schema docstring as a comment"
    (string-contains (render-vps)
                     "1 index based GPT slot this partition occupies."))

  (test-assert "child heading is indented past its parent"
    (child-indented-past-parent? (render-vps)))

  (test-assert "by default omits fields whose resolved value is unset"
    (unset-fields-omitted? (render-vps)))

  (test-assert "show-unset? #t reveals fields whose resolved value is unset"
    (unset-fields-shown? (render-vps/show-unset))))

(test-group "non-Latin input"
  (define rendered (explain-fruit-output))

  (test-assert "headings fold non-Latin names"
    (and (string-contains rendered "disk \"苹果\"")
         (string-contains rendered "filesystem \"ვაშლი\"")))

  (test-assert "a non-Latin mountpoint reaches its field row"
    (string-contains rendered "mountpoint: \"/マンゴー\"")))

(test-group "run explain"
  (test-equal "explain on the typical VPS layout returns 0"
    0
    (run (list "parti" "explain" %vps-layout-path)
         #:output (void-port)
         #:error-port (void-port)))

  (test-equal "explain --show-unset on the typical VPS layout returns 0"
    0
    (run (list "parti" "explain" "--show-unset" %vps-layout-path)
         #:output (void-port)
         #:error-port (void-port)))

  (test-assert "--show-unset surfaces unset fields in the CLI output"
    (string-contains (explain-show-unset-output) "priority:")))

(test-end "explain")
