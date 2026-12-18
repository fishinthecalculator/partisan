;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers generators)
  #:use-module (quickcheck generator)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (choose-element
            choose-boolean
            choose-list*
            choose-non-empty-list
            choose-text
            choose-name
            choose-gpt-name
            choose-uuid
            choose-volume-identifier

            %minimum-content-mebibytes

            choose-layout-model
            layout-model->source
            choose-layout-source))

;;;
;;; guile-quickcheck generators of layout sources: the s-expressions a
;;; layout file holds.  Properties load them through 'load-layout', the
;;; path user input takes.
;;;
;;; Generators draw every choice so that choice 0 is the simplest value:
;;; the first alternative, the empty list, #f.  The shrinker lowers
;;; choices, so a failing layout shrinks toward a short, plain one.
;;;

;;;
;;; Basic combinators.
;;;

;; 'choose-list*' draws whether to go on before each element, as the
;; Hypothesis list strategy does, so that the shrinker's "delete a run of
;; choices" pass deletes elements.  See David R. MacIver and Alastair F.
;; Donaldson, "Test-Case Reduction via Test-Case Generation: Insights
;; from the Hypothesis Reducer", ECOOP 2020,
;; <https://doi.org/10.4230/LIPIcs.ECOOP.2020.13>.

(define (choose-element items)
  "Return a generator of one of ITEMS, preferring the first when
shrinking."
  (choose-one (map generator-return items)))

(define choose-boolean
  (generator-lift (lambda (choice) (= choice 1))
                  (choose-integer 0 1)))

(define* (choose-list* element #:key (max-length 6))
  "Return a generator of lists of ELEMENT, at most MAX-LENGTH long.
Before each element it draws whether to go on, as Hypothesis does, so
deleting a run of choices while shrinking deletes list elements."
  (define (elements count)
    (if (>= count max-length)
        (generator-return '())
        (generator-let* ((continue (choose-integer 0 3)))
          (if (zero? continue)
              (generator-return '())
              (generator-let* ((head element)
                               (tail (elements (+ count 1))))
                (generator-return (cons head tail)))))))
  (elements 0))

;; Return a generator of lists of ELEMENT with at least one element.
(define* (choose-non-empty-list element #:key (max-length 6))
  (generator-let* ((head element)
                   (tail (choose-list* element
                                       #:max-length (- max-length 1))))
    (generator-return (cons head tail))))

;;;
;;; Text.  CONTRIBUTING.md asks for user input in every script.
;;;

(define %ascii-words
  '("root" "home" "data" "esp" "swap" "boot" "var" "srv" "store"))

(define %fruit-names
  '("苹果"                              ; Chinese, apple (pingguo)
    "яблоко"                            ; Russian, apple (yabloko)
    "تفاح"                              ; Arabic, apple (tuffah)
    "ვაშლი"                             ; Georgian, apple (vashli)
    "バナナ"                             ; Japanese, banana (banana)
    "みかん"                             ; Japanese, mandarin orange (mikan)
    "梨"                                ; Chinese, pear (li)
    "आम"                                ; Hindi, mango (aam)
    "תפוח"                              ; Hebrew, apple (tapuach)
    "사과"))                             ; Korean, apple (sagwa)

;; Inclusive code point ranges of the Basic Multilingual Plane random
;; text is drawn from: Latin, Latin-1 letters, Cyrillic, Arabic,
;; Devanagari, Georgian, Hiragana and CJK ideographs.
(define %bmp-script-ranges
  '((#x61 . #x7a) (#xc0 . #xff) (#x410 . #x44f) (#x627 . #x64a)
    (#x905 . #x939) (#x10d0 . #x10f0) (#x3041 . #x3096)
    (#x4e00 . #x9fff)))

;; Combining diacritical marks.  Following a letter with one spells it
;; in decomposed form, which NFC normalization composes.
(define %combining-marks '(#x300 . #x36f))

;; Food emoji, outside the Basic Multilingual Plane.
(define %astral-range '(#x1f34e . #x1f353))

(define (choose-in-range range)
  (match range
    ((low . high)
     (generator-lift integer->char (choose-integer low high)))))

;; Return a generator of one letter, possibly followed by a combining
;; mark, from one of RANGES.
(define (choose-letter ranges)
  (generator-let* ((letter (choose-one (map choose-in-range ranges)))
                   (decomposed? choose-boolean))
    (if decomposed?
        (generator-lift (lambda (mark) (list letter mark))
                        (choose-in-range %combining-marks))
        (generator-return (list letter)))))

(define* (choose-text #:key (astral? #t))
  "Return a generator of non-empty random text from several scripts.
Unless ASTRAL? is false, the text may hold characters outside the Basic
Multilingual Plane."
  (define ranges (if astral?
                     (append %bmp-script-ranges (list %astral-range))
                     %bmp-script-ranges))
  (generator-lift (lambda (letters)
                    (list->string (concatenate letters)))
                  (choose-non-empty-list (choose-letter ranges)
                                         #:max-length 12)))

(define* (choose-name #:key (astral? #t))
  "Return a generator of a node name: an English word, a fruit name in
some script, or random text."
  (choose-one/weighted
   `((4 . ,(choose-element %ascii-words))
     (3 . ,(choose-element %fruit-names))
     (2 . ,(choose-text #:astral? astral?)))))

;; Libparted stores GPT partition names in 36 UTF-16 code units with a
;; terminating NUL; see '%gpt-partition-name' in (partisan parted).
(define %gpt-partition-name-max-length 35)

(define (choose-gpt-name suffix)
  "Return a generator of a GPT partition name ending in SUFFIX: at most
35 characters, all in the Basic Multilingual Plane, once normalized to
NFC."
  (define room (- %gpt-partition-name-max-length (string-length suffix)))
  (generator-lift (lambda (name)
                    (define composed (string-normalize-nfc name))
                    (string-append
                     (string-take composed
                                  (min room (string-length composed)))
                     suffix))
                  (choose-name #:astral? #f)))

(define %hexadecimal-digits (string->list "0123456789abcdef"))

(define (choose-hexadecimal count)
  (generator-lift list->string
                  (choose-list (choose-element %hexadecimal-digits) count)))

(define choose-uuid
  (generator-lift (lambda (digits)
                    (format #f "~a-~a-~a-~a-~a"
                            (substring digits 0 8) (substring digits 8 12)
                            (substring digits 12 16) (substring digits 16 20)
                            (substring digits 20 32)))
                  (choose-hexadecimal 32)))

(define choose-volume-identifier
  (generator-lift string-upcase (choose-hexadecimal 8)))

;;;
;;; The layout model: plain data a generator draws, from which the layout
;;; source is rendered.
;;;
;;;   disk:       (disk NAME DEVICE GEOMETRY-MODE GPT-SIZE PARTITIONS)
;;;   partition:  (partition NAME NUMBER GEOMETRY TYPE-NAME FLAGS CONTENT)
;;;   geometry:   (size MEBIBYTES) | (size remaining)
;;;               | (sectors START END)
;;;   content:    #f | (filesystem NAME DEVICE FORMAT MOUNTPOINT UUID
;;;                                SUBVOLUMES)
;;;               | (swap NAME DEVICE UUID PRIORITY DISCARD-POLICY)
;;;   subvolume:  (subvolume NAME PATH MOUNTPOINT)
;;;
;;; GPT-SIZE is #f or a byte count.  MOUNTPOINT, UUID, PRIORITY and
;;; DISCARD-POLICY are #f when unset.
;;;

;; The smallest partition, in mebibytes, generated for each content, so
;; that the real tools accept it.  Measured on files of growing sizes
;; (1, 2, 8, 16, 32, 33, 64, 100, 109, 110, 114, 120, 128, 299 and
;; 300 MiB; 16, 32, 40 KiB and up for swap) with the tools of 'guix shell'
;; on 2026-12-17: mkfs.btrfs from btrfs-progs 7.0 accepts 109 MiB,
;; mkfs.xfs 6.12.0 300 MiB, 'mkfs.vfat -F 32' (as 'mkfs-vfat!' runs it)
;; 16 MiB, mke2fs 1.47.2 1 MiB, and mkswap from util-linux 2.42.2 40 KiB.
;; The values below round those up.
(define %minimum-content-mebibytes
  '((ext4 . 16) (vfat . 33) (btrfs . 128) (xfs . 300) (swap . 1)
    (none . 1)))

(define (minimum-mebibytes kind)
  (assq-ref %minimum-content-mebibytes kind))

(define %sectors-per-mebibyte 2048)

;; Return the device file of partition NUMBER of DISK-DEVICE, as udev
;; names it.
(define (partition-device disk-device number)
  (if (string-prefix? "/dev/disk/" disk-device)
      (format #f "~a-part~a" disk-device number)
      (format #f "~a~a" disk-device number)))

;; Return a generator of the device file of the INDEX-th disk.
(define (choose-disk-device index)
  (choose-one
   (list (generator-return
          (format #f "/dev/vd~a" (integer->char (+ (char->integer #\a)
                                                   index))))
         (generator-lift (lambda (name)
                           (format #f "/dev/disk/by-id/~a-~a" name index))
                         (choose-name)))))

;; Return a generator of the content kind of a partition, root if ROOT?.
(define (choose-content-kind root?)
  (if root?
      (choose-one/weighted `((3 . ,(generator-return 'ext4))
                             (1 . ,(generator-return 'xfs))
                             (1 . ,(generator-return 'btrfs))))
      (choose-one/weighted `((4 . ,(generator-return 'ext4))
                             (1 . ,(generator-return 'swap))
                             (1 . ,(generator-return 'none))
                             (1 . ,(generator-return 'vfat))
                             (1 . ,(generator-return 'xfs))
                             (1 . ,(generator-return 'btrfs))))))

(define (partition-type-name kind)
  (match kind
    ('ext4 "ext4")
    ('xfs "xfs")
    ('btrfs "btrfs")
    ('vfat "fat32")
    ('swap "linux-swap(v1)")
    ('none "ext4")))

(define (partition-flags kind)
  (match kind
    ('vfat '(esp))
    ('swap '(swap))
    (_ '())))

;; Return the mountpoint, relative to the layout's root, of the
;; filesystem of format KIND on the INDEX-th partition of the layout.
;; Indices keep mountpoints apart.
(define (mountpoint-for kind index name)
  (match kind
    ('vfat (if (zero? index) "/boot/efi" (format #f "/boot/efi~a" index)))
    (_ (format #f "/srv/~a-~a" index name))))

;; Return a generator of the subvolumes of a btrfs filesystem on the
;; INDEX-th partition.  ROOT? makes the first subvolume the layout's root.
(define (choose-subvolumes index root?)
  (generator-lift
   (lambda (names mounted)
     (map (lambda (name position mounted?)
            (list 'subvolume
                  (format #f "subvolume-~a.~a" index position)
                  (format #f "@~a-~a" name position)
                  (match (list root? position mounted?)
                    ((#t 0 _) "/")
                    ((_ _ #t) (format #f "/srv/~a/~a" index position))
                    (_ #f))))
          names (iota (length names))
          (append mounted (make-list (length names) #f))))
   (if root?
       (choose-non-empty-list (choose-name #:astral? #f) #:max-length 3)
       (choose-list* (choose-name #:astral? #f) #:max-length 3))
   (choose-list choose-boolean 3)))

;; Return the mountpoint of the top level of a btrfs filesystem on the
;; INDEX-th partition: / when it holds the root itself, nothing when one
;; of its subvolumes does.
(define (btrfs-top-level-mountpoint root? subvolume-root? mounted? index
                                    name)
  (match (list root? subvolume-root? mounted?)
    ((_ #t _) #f)
    ((#t #f _) "/")
    ((#f _ #t) (mountpoint-for 'btrfs index name))
    (_ #f)))

;; Return a generator of a btrfs filesystem named FS-NAME on DEVICE.
(define (choose-btrfs fs-name device index name uuid root?
                      subvolume-root? mounted?)
  (generator-lift
   (lambda (subvolumes)
     (list 'filesystem fs-name device 'btrfs
           (btrfs-top-level-mountpoint root? subvolume-root? mounted?
                                       index name)
           uuid subvolumes))
   (choose-subvolumes index (and root? subvolume-root?))))

;; Return a generator of a filesystem of format KIND on DEVICE, the
;; INDEX-th partition.  ROOT? mounts it, or one of its subvolumes, at /.
(define (choose-filesystem kind device index root?)
  (generator-let* ((name (choose-name))
                   (uuid (choose-one
                          (list (generator-return #f)
                                (if (eq? kind 'vfat)
                                    choose-volume-identifier
                                    choose-uuid))))
                   (subvolume-root? choose-boolean)
                   (mounted? choose-boolean))
    (define fs-name (format #f "~a-fs-~a" name index))
    (match kind
      ('btrfs
       (choose-btrfs fs-name device index name uuid root? subvolume-root?
                     mounted?))
      ('vfat
       (generator-return
        (list 'filesystem fs-name device kind
              (mountpoint-for kind index name) uuid '())))
      (_
       (generator-return
        (list 'filesystem fs-name device kind
              (if root? "/" (mountpoint-for kind index name)) uuid
              '()))))))

(define (choose-swap device index)
  (generator-let* ((name (choose-name))
                   (uuid (choose-one (list (generator-return #f)
                                           choose-uuid)))
                   (priority (choose-one
                              (list (generator-return #f)
                                    (choose-integer -1 32767))))
                   (discard (choose-element '(#f once pages both))))
    (generator-return
     (list 'swap (format #f "~a-swap-~a" name index) device uuid priority
           discard))))

(define (choose-content kind device index root?)
  (match kind
    ('none (generator-return #f))
    ('swap (choose-swap device index))
    (_ (choose-filesystem kind device index root?))))

;; Return a generator of the partitions of a disk on DISK-DEVICE, its
;; contents chosen per partition.  FIRST-INDEX is the layout-wide index
;; of the disk's first partition and ROOT-INDEX the one holding the
;; root.
(define (choose-partitions disk-device count first-index root-index mode)
  (define (partition-at position cursor)
    (define number (+ position 1))
    (define index (+ first-index position))
    (define root? (= index root-index))
    (define device (partition-device disk-device number))
    (generator-let* ((kind (choose-content-kind root?))
                     (extra (choose-integer 0 256))
                     (gap (choose-integer 0 2))
                     (remaining? choose-boolean)
                     (name (choose-gpt-name (format #f "-~a" index)))
                     (content (choose-content kind device index root?)))
      (define mebibytes (+ (minimum-mebibytes kind) extra))
      (define last? (= number count))
      (define start (+ cursor (* gap %sectors-per-mebibyte)))
      (define end (- (+ start (* mebibytes %sectors-per-mebibyte)) 1))
      (define geometry
        (match mode
          ('sizes (if (and last? remaining?)
                      (list 'size 'remaining mebibytes)
                      (list 'size mebibytes)))
          ('sectors (list 'sectors start end))))
      (generator-return
       (cons (list 'partition name number geometry
                   (partition-type-name kind) (partition-flags kind)
                   content)
             (+ end 1)))))
  (define (partitions-from position cursor)
    (if (= position count)
        (generator-return '())
        (generator-let* ((placed (partition-at position cursor))
                         (rest (partitions-from (+ position 1)
                                                (cdr placed))))
          (generator-return (cons (car placed) rest)))))
  (partitions-from 0 %sectors-per-mebibyte))

;; Return the mebibytes the partitions of PARTITIONS span from the
;; start of the disk, the first alignment included.
(define (spanned-mebibytes partitions)
  (fold (lambda (partition total)
          (match partition
            (('partition _ _ ('size mebibytes) . _)
             (+ total mebibytes))
            (('partition _ _ ('size 'remaining mebibytes) . _)
             (+ total mebibytes))
            (('partition _ _ ('sectors start end) . _)
             (max total (quotient (+ end %sectors-per-mebibyte)
                                  %sectors-per-mebibyte)))))
        1
        partitions))

(define (choose-disk index first-partition-index partition-count
                     root-index)
  (generator-let* ((device (choose-disk-device index))
                   (name (choose-name))
                   (mode (choose-element '(sectors sizes)))
                   (spare (choose-integer 1 64))
                   (sized? choose-boolean)
                   (partitions (choose-partitions device partition-count
                                                  first-partition-index
                                                  root-index mode)))
    ;; The backup GPT takes 33 sectors at the end of the disk; a spare
    ;; mebibyte or more covers it.
    (define gpt-size
      (and (or sized? (eq? mode 'sizes))
           (* 1024 1024 (+ (spanned-mebibytes partitions) spare))))
    (generator-return
     (list 'disk (format #f "~a-disk-~a" name index) device mode gpt-size
           partitions))))

(define choose-layout-model
  (generator-let* ((counts (choose-non-empty-list (choose-integer 1 5)
                                                  #:max-length 3))
                   (root-index (choose-integer 0 (- (apply + counts) 1))))
    (define first-indices
      (reverse (cdr (fold (lambda (count indices)
                            (cons (+ count (car indices)) indices))
                          '(0)
                          counts))))
    (generator-fold-right
     cons '()
     (map (lambda (index count first)
            (choose-disk index first count root-index))
          (iota (length counts)) counts first-indices))))

;;;
;;; Rendering the model to layout source.
;;;

;; Return the (FIELD VALUE) clause list holding FIELD when VALUE is
;; true, or the empty list.
(define (optional-clause field value)
  (if value (list (list field value)) '()))

(define (render-subvolume device subvolume)
  (match subvolume
    (('subvolume name path mountpoint)
     `(btrfs-subvolume (name ,name) (device ,device)
                       (subvolume-path ,path)
                       ,@(optional-clause 'mountpoint mountpoint)))))

(define (render-content content)
  (match content
    (#f '())
    (('filesystem name device format mountpoint uuid subvolumes)
     `((content
        (filesystem
         (name ,name) (device ,device) (format (quote ,format))
         ,@(optional-clause 'mountpoint mountpoint)
         ,@(optional-clause 'uuid uuid)
         ,@(if (null? subvolumes)
               '()
               `((subvolumes
                  (list ,@(map (lambda (subvolume)
                                 (render-subvolume device subvolume))
                               subvolumes)))))))))
    (('swap name device uuid priority discard)
     `((content
        (swap (name ,name) (device ,device)
              ,@(optional-clause 'uuid uuid)
              ,@(optional-clause 'priority priority)
              ,@(if discard
                    `((discard-policy (quote ,discard)))
                    '())))))))

(define (render-geometry geometry)
  (match geometry
    (('size 'remaining _) '((size (quote remaining))))
    (('size mebibytes) `((size (quote (,mebibytes . MiB)))))
    (('sectors start end) `((start-sector ,start) (end-sector ,end)))))

(define (render-partition partition)
  (match partition
    (('partition name number geometry type-name flags content)
     `(partition
       (name ,name) (number ,number)
       ,@(render-geometry geometry)
       (filesystem-type-name ,type-name)
       ,@(if (null? flags) '() `((flags (quote ,flags))))
       ,@(render-content content)))))

(define (render-disk disk)
  (match disk
    (('disk name device mode gpt-size partitions)
     `(disk
       (name ,name) (device ,device)
       (content
        (gpt
         (name ,(string-append name "-gpt")) (device ,device)
         ,@(optional-clause 'size gpt-size)
         (partitions (list ,@(map render-partition partitions)))))))))

(define (layout-model->source model)
  "Return the layout source, an s-expression, of MODEL, a list of disks
drawn by @code{choose-layout-model}."
  `(layout (disks (list ,@(map render-disk model)))))

(define choose-layout-source
  (generator-lift layout-model->source choose-layout-model))
