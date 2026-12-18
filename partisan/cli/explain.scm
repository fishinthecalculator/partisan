;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan cli explain)
  #:use-module (partisan errors)
  #:use-module ((partisan parted) #:select (%sector-size))
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:use-module (partisan topology)
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:export (explain-layout

            explain-variant?
            explain-variant-name
            explain-variant-description
            %unit-styles
            %explain-formats
            %charsets

            &unknown-explain-variant
            make-unknown-explain-variant
            unknown-explain-variant?
            unknown-explain-variant-kind
            unknown-explain-variant-name))

;;;
;;; Pretty-printer for 'parti explain'.  The text format prints one tree
;;; line per node: its selector, its name and the cells of its schema's
;;; #:summary hook, aligned per node type.  Fields the summary does not
;;; stand for follow on 'key: value' lines; fields left at their default
;;; are hidden and counted in the closing summary line.
;;;

;; Interchangeable implementations of one aspect of the output.  Each
;; registry below lists them: adding an entry adds a CLI choice.
(define-record-type* <explain-variant> explain-variant
  make-explain-variant explain-variant?
  (name explain-variant-name)
  (description explain-variant-description)
  (implementation explain-variant-implementation))

(define-exception-type &unknown-explain-variant &partisan-error
  make-unknown-explain-variant unknown-explain-variant?
  (kind unknown-explain-variant-kind)
  (name unknown-explain-variant-name))

(define (unknown-explain-variant-error kind name registry)
  (make-exception
   (make-unknown-explain-variant kind name)
   (make-exception-with-message
    (format #f "unknown ~a ~s; expected one of: ~a"
            kind name
            (string-join (map (compose symbol->string explain-variant-name)
                              registry)
                         ", ")))
   (make-exception-with-origin 'partisan)))

(define (find-variant kind registry name)
  (or (find (lambda (variant) (eq? (explain-variant-name variant) name))
            registry)
      (raise-exception (unknown-explain-variant-error kind name registry))))

;;;
;;; Size units.  Each implementation takes a cell kind, 'bytes or
;;; 'sectors, and an exact count, and returns a string.
;;;

(define (cell-bytes kind count)
  (match kind
    ('bytes count)
    ('sectors (* count %sector-size))))

;; Return the exact RATIO rounded half up to PLACES decimals, as a string.
(define (decimal-string ratio places)
  (define scale (expt 10 places))
  (define scaled (floor (+ (* ratio scale) 1/2)))
  (if (zero? places)
      (number->string scaled)
      (format #f "~d.~v,'0d" (quotient scaled scale) places
              (remainder scaled scale))))

;; Decimal units of parted's "compact" unit, largest first.
(define %si-units
  '(("TB" . 1000000000000) ("GB" . 1000000000) ("MB" . 1000000)
    ("kB" . 1000)))

;; Mirror ped_unit_format_custom_byte in libparted/unit.c of parted 3.7:
;; pick the largest decimal unit the count reaches ten times, then print
;; two decimals below 10, one below 100, none above.
(define (parted-compact kind count)
  (define bytes (cell-bytes kind count))
  (define unit (or (find (lambda (unit) (>= bytes (* 10 (cdr unit))))
                         %si-units)
                   '("B" . 1)))
  (define ratio (/ bytes (cdr unit)))
  (define padded (+ ratio (match ratio
                            ((? (cut < <> 10)) 1/200)
                            ((? (cut < <> 100)) 1/20)
                            (_ 1/2))))
  (define places (match padded
                   ((? (cut < <> 10)) 2)
                   ((? (cut < <> 100)) 1)
                   (_ 0)))
  (string-append (decimal-string ratio places) (car unit)))

;; Binary units, largest first.
(define %iec-units
  `(("TiB" . ,(expt 1024 4)) ("GiB" . ,(expt 1024 3))
    ("MiB" . ,(expt 1024 2)) ("KiB" . 1024)))

;; One decimal of the largest binary unit the count reaches, without a
;; trailing ".0", as lsblk prints sizes.
(define (iec-compact kind count)
  (define bytes (cell-bytes kind count))
  (define unit (or (find (lambda (unit) (>= bytes (cdr unit))) %iec-units)
                   '("B" . 1)))
  (define text (decimal-string (/ bytes (cdr unit)) 1))
  (string-append (if (string-suffix? ".0" text)
                     (string-drop-right text 2)
                     text)
                 (car unit)))

(define (exact-sectors kind count)
  (match kind
    ('sectors (format #f "~ds" count))
    ('bytes (format #f "~ds" (quotient count %sector-size)))))

(define (exact-bytes kind count)
  (format #f "~dB" (cell-bytes kind count)))

(define %unit-styles
  (list (explain-variant
         (name 'parted)
         (description "decimal units, as parted's compact unit")
         (implementation parted-compact))
        (explain-variant
         (name 'iec)
         (description "binary units with one decimal, as lsblk")
         (implementation iec-compact))
        (explain-variant
         (name 'sectors)
         (description "exact 512-byte sectors")
         (implementation exact-sectors))
        (explain-variant
         (name 'bytes)
         (description "exact bytes")
         (implementation exact-bytes))))

;;;
;;; Character sets for the tree.
;;;

(define %charsets
  (list (explain-variant
         (name 'utf8)
         (description "box-drawing characters")
         (implementation '((branch . "├─ ") (last . "└─ ") (pipe . "│  ")
                           (blank . "   ") (separator . " · "))))
        (explain-variant
         (name 'ascii)
         (description "ASCII only")
         (implementation '((branch . "|- ") (last . "`- ") (pipe . "|  ")
                           (blank . "   ") (separator . " - "))))))

;;;
;;; Options shared by the formats.
;;;

(define-record-type* <options> options
  make-options options?
  (all? options-all?)
  (docs? options-docs?)
  (units options-units)
  (glyphs options-glyphs)
  (color? options-color?)
  (width options-width))

(define (glyph options name)
  (assq-ref (options-glyphs options) name))

(define (render-cell options cell)
  (match (summary-cell-kind cell)
    ('text (summary-cell-value cell))
    (kind ((options-units options) kind (summary-cell-value cell)))))

;;;
;;; Text measures.
;;;

;; Code point ranges terminals draw two columns wide: East Asian Wide and
;; Fullwidth blocks, approximated by their enclosing ranges.
(define %wide-ranges
  '((#x1100 . #x115F) (#x2E80 . #x303E) (#x3041 . #x33FF)
    (#x3400 . #x4DBF) (#x4E00 . #x9FFF) (#xA000 . #xA4CF)
    (#xAC00 . #xD7A3) (#xF900 . #xFAFF) (#xFE30 . #xFE4F)
    (#xFF00 . #xFF60) (#xFFE0 . #xFFE6) (#x1F300 . #x1F64F)
    (#x1F900 . #x1F9FF) (#x20000 . #x3FFFD)))

(define (char-width char)
  (define code (char->integer char))
  (match (char-general-category char)
    ((or 'Mn 'Me 'Cf) 0)
    (_ (if (any (match-lambda ((low . high) (<= low code high)))
                %wide-ranges)
           2
           1))))

(define (display-width text)
  (string-fold (lambda (char total) (+ total (char-width char))) 0 text))

(define (pad-right text width)
  (string-append text
                 (make-string (max 0 (- width (display-width text)))
                              #\space)))

(define (pad-left text width)
  (string-append (make-string (max 0 (- width (display-width text)))
                              #\space)
                 text))

(define (words text)
  (filter (negate string-null?) (string-split text char-whitespace?)))

;; Split TEXT into lines at most WIDTH columns wide, breaking at
;; whitespace.  A word wider than WIDTH gets a line of its own.
(define (wrap-text text width)
  (define (add-word word lines)
    (match lines
      (() (list word))
      ((current . done)
       (if (<= (+ (display-width current) 1 (display-width word)) width)
           (cons (string-append current " " word) done)
           (cons word lines)))))
  (reverse (fold add-word '() (words text))))

;;;
;;; Docstrings are Texinfo.
;;;

(define %texinfo-command (make-regexp "@[a-zA-Z]+\\{([^{}]*)\\}"))
(define %texinfo-escape (make-regexp "@([@{}])"))

(define (strip-texinfo text)
  (define stripped
    (regexp-substitute/global #f %texinfo-command text 'pre 1 'post))
  (if (string=? stripped text)
      (regexp-substitute/global #f %texinfo-escape text 'pre 1 'post)
      (strip-texinfo stripped)))

(define (field-documentation field)
  (string-join (words (strip-texinfo (schema-field-documentation field)))
               " "))

;;;
;;; Color: SGR sequences, emitted only when the caller asks.
;;;

(define %escape (string (integer->char 27)))

(define (paint options style text)
  (define code (match style
                 ('bold "1")
                 ('dim "2")
                 (_ #f)))
  (if (and code (options-color? options) (not (string-null? text)))
      (string-append %escape "[" code "m" text %escape "[0m")
      text))

;;;
;;; Views.
;;;

(define-record-type* <view> view
  make-view view?
  (schema view-schema)
  (selector view-selector)
  (name view-name)
  (cells view-cells)
  (rows view-rows)
  (children view-children)
  (hidden view-hidden))

(define-record-type* <row> row
  make-row row?
  ;; Symbol naming the schema field, or #f for a dependency row.
  (field-name row-field-name)
  (key row-key)
  (text row-text)
  (default? row-default?))

(define (find-schema-field fields name)
  (find (lambda (field) (eq? (schema-field-name field) name)) fields))

(define (field-value node field)
  ((record-accessor (record-type-descriptor node)
                    (schema-field-name field))
   node))

(define (node-name-value node fields)
  (define name-field (find-schema-field fields 'name))
  (and name-field (field-value node name-field)))

(define (list-of-structs? value)
  (and (list? value) (pair? value) (every struct? value)))

;; Return the nodes FIELD of NODE holds, or '() when it holds a plain value.
(define (field-children node field)
  (match (field-value node field)
    ((? struct? child) (list child))
    ((? list-of-structs? children) children)
    (_ '())))

(define (default-value? node field)
  (equal? (field-value node field) (schema-field-default field)))

(define (value-text value)
  (if (unset? value)
      "unset"
      (format #f "~s" value)))

(define (field-row node field)
  (row (field-name (schema-field-name field))
       (key (symbol->string (schema-field-name field)))
       (text (value-text (field-value node field)))
       (default? (default-value? node field))))

;; Return the dependency edges NODE declares or '() for a node without a
;; storage strategy, such as the toplevel layout.
(define (node-dependencies node)
  (with-exception-handler (const '())
    (lambda ()
      ((storage-deps (find-storage-for-record node)) node))
    #:unwind? #t
    #:unwind-for-type &unknown-storage-type))

(define (dependency-rows node)
  (map (match-lambda
         ((kind . name)
          (row (field-name #f)
               (key "needs")
               (text (format #f "~a ~s" kind name))
               (default? #f))))
       (node-dependencies node)))

(define (listed-fields node fields cells)
  (define summarised (cons 'name (append-map summary-cell-fields cells)))
  (remove (lambda (field)
            (or (memq (schema-field-name field) summarised)
                (pair? (field-children node field))))
          fields))

(define (node->view node all?)
  (define schema (node-schema node))
  (define fields (schema-fields schema))
  (define hook (schema-summary schema))
  (define cells (if hook (hook node) '()))
  (define listed (listed-fields node fields cells))
  (define shown (if all?
                    listed
                    (remove (cut default-value? node <>) listed)))
  (view (schema schema)
        (selector (node-selector node))
        (name (node-name-value node fields))
        (cells cells)
        (rows (append (map (cut field-row node <>) shown)
                      (dependency-rows node)))
        (children (map (cut node->view <> all?)
                       (append-map (cut field-children node <>) fields)))
        (hidden (- (length listed) (length shown)))))

(define (view-preorder view)
  (cons view (append-map view-preorder (view-children view))))

;;;
;;; Text format.
;;;

(define (view-lines options view lead continuation)
  (define children (view-children view))
  (define body-prefix
    (string-append continuation
                   (glyph options (if (null? children) 'blank 'pipe))))
  (define last-child (and (pair? children) (last children)))
  (define (child-lines child)
    (define last? (eq? child last-child))
    (view-lines options child
                (string-append continuation
                               (glyph options (if last? 'last 'branch)))
                (string-append continuation
                               (glyph options (if last? 'blank 'pipe)))))
  (append (list (list 'heading lead view))
          (map (cut list 'row body-prefix <>) (view-rows view))
          (append-map child-lines children)))

(define (heading-text view)
  (format #f "~a~@[ ~s~]" (view-selector view) (view-name view)))

(define (numeric-cell? cell)
  (memq (summary-cell-kind cell) '(bytes sectors)))

(define (merge-widths a b)
  (match (list a b)
    ((() rest) rest)
    ((rest ()) rest)
    (((x . xs) (y . ys)) (cons (max x y) (merge-widths xs ys)))))

(define (cell-widths options views)
  (define (merge view table)
    (define selector (view-selector view))
    (define widths (map (compose display-width (cut render-cell options <>))
                        (view-cells view)))
    (alist-cons selector
                (merge-widths widths (or (assq-ref table selector) '()))
                (alist-delete selector table)))
  (fold merge '() views))

;; Join SEGMENTS, (STYLE . TEXT) pairs, without trailing whitespace.
(define (segments->string options segments)
  (define (trim segment)
    (match segment
      ((style . text) (cons style (string-trim-right text)))))
  (define (blank? segment) (string-null? (cdr (trim segment))))
  (define kept
    (match (drop-while blank? (reverse segments))
      (() '())
      ((final . others) (reverse (cons (trim final) others)))))
  (string-join (map (match-lambda
                      ((style . text) (paint options style text)))
                    kept)
               ""))

(define (heading-string options prefix view heading-width widths)
  (define (cell-segment cell width)
    (define text (render-cell options cell))
    (cons 'plain (if (numeric-cell? cell)
                     (pad-left text width)
                     (pad-right text width))))
  (define cells (view-cells view))
  (define padding (- heading-width
                     (display-width prefix)
                     (display-width (heading-text view))))
  (segments->string
   options
   (append (list (cons 'dim prefix)
                 (cons 'bold (symbol->string (view-selector view))))
           (if (view-name view)
               (list (cons 'plain (format #f " ~s" (view-name view))))
               '())
           (list (cons 'plain (make-string (max 0 padding) #\space)))
           (append-map (lambda (cell width)
                         (list (cons 'plain "  ") (cell-segment cell width)))
                       cells
                       (list-head widths (length cells))))))

(define (row-string options prefix row)
  (segments->string
   options
   (append (list (cons 'dim prefix)
                 (cons 'plain (format #f "~a: ~a" (row-key row)
                                      (row-text row))))
           (if (row-default? row)
               (list (cons 'dim " (default)"))
               '()))))

(define (plural count noun)
  (format #f "~d ~a~a" count noun (if (= count 1) "" "s")))

(define (summary-line options root)
  (define views (cdr (view-preorder root)))
  (define selectors (delete-duplicates (map view-selector views) eq?))
  (define counts
    (map (lambda (selector)
           (plural (count (lambda (view) (eq? (view-selector view) selector))
                          views)
                   (symbol->string selector)))
         selectors))
  (define hidden (apply + (map view-hidden (view-preorder root))))
  (define parts
    (append (if (null? counts) '() (list (string-join counts ", ")))
            (if (zero? hidden)
                '()
                (list (format #f "~a hidden at their default (--all)"
                              (plural hidden "field"))))))
  (paint options 'dim (string-join parts (glyph options 'separator))))

(define (documented-fields root)
  (define (view-entries view)
    (define fields (schema-fields (view-schema view)))
    (define names (append (append-map summary-cell-fields (view-cells view))
                          (filter-map row-field-name (view-rows view))))
    (filter-map (lambda (name)
                  (define field (find-schema-field fields name))
                  (define documentation
                    (and field (field-documentation field)))
                  (and documentation
                       (not (string-null? documentation))
                       (cons (format #f "~a.~a" (view-selector view) name)
                             documentation)))
                names))
  (delete-duplicates (append-map view-entries (view-preorder root))
                     (lambda (a b) (string=? (car a) (car b)))))

(define (print-documentation options root port)
  (define entries (documented-fields root))
  (define key-width
    (min 32 (apply max 0 (map (compose display-width car) entries))))
  (define text-width (max 20 (- (options-width options) key-width 4)))
  (define indent (make-string (+ key-width 4) #\space))
  (define (print-entry key documentation)
    (define lines (wrap-text documentation text-width))
    (define key-text (paint options 'bold key))
    (if (> (display-width key) key-width)
        (format port "  ~a~%~{~a~a~%~}" key-text
                (append-map (cut list indent <>) lines))
        (format port "  ~a~a  ~a~%~{~a~a~%~}"
                key-text
                (make-string (- key-width (display-width key)) #\space)
                (car lines)
                (append-map (cut list indent <>) (cdr lines)))))
  (unless (null? entries)
    (format port "~%Fields:~%")
    (for-each (match-lambda ((key . documentation)
                              (print-entry key documentation)))
              entries)))

(define (explain-text layout port options)
  (define root (node->view layout (options-all? options)))
  (define lines (view-lines options root "" ""))
  (define headings (filter (match-lambda (('heading . _) #t) (_ #f)) lines))
  (define heading-width
    (apply max 0 (map (match-lambda
                        ((_ prefix view)
                         (+ (display-width prefix)
                            (display-width (heading-text view)))))
                      headings)))
  (define widths (cell-widths options (view-preorder root)))
  (for-each (match-lambda
              (('heading prefix view)
               (format port "~a~%"
                       (heading-string options prefix view heading-width
                                       (assq-ref widths
                                                 (view-selector view)))))
              (('row prefix row)
               (format port "~a~%" (row-string options prefix row))))
            lines)
  (format port "~%~a~%" (summary-line options root))
  (when (options-docs? options)
    (print-documentation options root port)))

(define %explain-formats
  (list (explain-variant
         (name 'text)
         (description "tree for people")
         (implementation explain-text))))

;;;
;;; Entry point.
;;;

(define* (explain-layout layout
                         #:optional (port (current-output-port))
                         #:key
                         (all? #f)
                         (docs? #f)
                         (units 'parted)
                         (output-format 'text)
                         (charset 'utf8)
                         (color? #f)
                         (width 80))
  "Print LAYOUT to PORT in OUTPUT-FORMAT, a name from
@code{%explain-formats}.  The text format prints one line per node with its
summary cells, then the fields left out of the summary. ALL? includes the
fields left at their default.  DOCS? appends the documentation of the fields
shown.  UNITS names a size style from @code{%unit-styles}, CHARSET a tree
character set from @code{%charsets}.  COLOR? adds SGR sequences.  WIDTH
bounds wrapped text.  Raise @code{&unknown-explain-variant} on an unknown
name."
  (define options*
    (options (all? all?)
             (docs? docs?)
             (units (explain-variant-implementation
                     (find-variant "units style" %unit-styles units)))
             (glyphs (explain-variant-implementation
                      (find-variant "charset" %charsets charset)))
             (color? color?)
             (width width)))
  ((explain-variant-implementation
    (find-variant "format" %explain-formats output-format))
   layout port options*))
