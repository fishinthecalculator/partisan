;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests schema fields)
  #:use-module (partisan errors)
  #:use-module (partisan schema fields)
  #:use-module (ice-9 exceptions)
  #:use-module (srfi srfi-64))

(test-begin "schema-types")

(test-group "%symbol"
  (test-eq "accepts a symbol"
    'foo
    (apply-sanitiser %symbol 'foo))
  (test-error "rejects a string" &field-type-violation
    (apply-sanitiser %symbol "foo"))
  (test-error "rejects an integer" &field-type-violation
    (apply-sanitiser %symbol 0)))

(test-group "%string"
  (test-equal "accepts a string"
    "x"
    (apply-sanitiser %string "x"))
  (test-error "rejects a symbol" &field-type-violation
    (apply-sanitiser %string 'x))
  (test-error "rejects a boolean" &field-type-violation
    (apply-sanitiser %string #t))
  (test-equal "accepts strings in any script unchanged"
    '("تفاح"                            ; Arabic, apple (tuffah)
      "苹果"                            ; Chinese, apple (pingguo)
      "マンゴー"                        ; Japanese, mango (mangoo)
      "ვაშლი"                           ; Georgian, apple (vashli)
      "яблоко"                          ; Russian, apple (yabloko)
      "केला")                           ; Hindi, banana (kela)
    (map (lambda (value) (apply-sanitiser %string value))
         '("تفاح" "苹果" "マンゴー" "ვაშლი" "яблоко" "केला")))
  (test-equal "normalizes to NFC"
    "p\u00eache"                       ; French, peach, precomposed ê (NFC)
    (apply-sanitiser %string "pe\u0302che")) ; French, peach, decomposed ê
                                             ; (NFD)
  (test-equal "normalizes non-Latin text to NFC"
    "\u3076\u3069\u3046"              ; Japanese, grape (budou), precomposed
                                        ; ぶ
    (apply-sanitiser %string "\u3075\u3099\u3069\u3046"))) ; Japanese, grape
                                                         ; (budou), ふ and a
                                                         ; combining dakuten

(test-group "%absolute-file-name"
  (test-equal "accepts an absolute file name"
    "/dev/sda"
    (apply-sanitiser %absolute-file-name "/dev/sda"))
  (test-equal "accepts non-Latin components unchanged"
    "/mnt/яблоко/苹果"                  ; Russian, apple (yabloko); Chinese,
                                        ; apple (pingguo)
    (apply-sanitiser %absolute-file-name "/mnt/яблоко/苹果"))
  (test-error "rejects a relative non-Latin file name" &field-type-violation
    (apply-sanitiser %absolute-file-name "تفاح/ვაშლი")) ; Arabic, apple
                                                         ; (tuffah); Georgian,
                                                         ; apple (vashli)
  (test-error "rejects the empty string" &field-type-violation
    (apply-sanitiser %absolute-file-name ""))
  (test-error "rejects a symbol" &field-type-violation
    (apply-sanitiser %absolute-file-name '/dev/sda)))

(test-group "%relative-file-name"
  (test-equal "accepts a relative file name"
    "@home"
    (apply-sanitiser %relative-file-name "@home"))
  (test-equal "keeps a decomposed file name as written"
    "@pe\u0302che"                     ; French, peach, decomposed ê (NFD)
    (apply-sanitiser %relative-file-name "@pe\u0302che"))
  (test-equal "accepts non-Latin components unchanged"
    "@苹果/ვაშლი"                       ; Chinese, apple (pingguo); Georgian,
                                        ; apple (vashli)
    (apply-sanitiser %relative-file-name "@苹果/ვაშლი"))
  (test-error "rejects an absolute file name" &field-type-violation
    (apply-sanitiser %relative-file-name "/@home"))
  (test-error "rejects the empty string" &field-type-violation
    (apply-sanitiser %relative-file-name ""))
  (test-error "rejects a symbol" &field-type-violation
    (apply-sanitiser %relative-file-name '@home)))

(test-group "%argument"
  (test-equal "keeps a decomposed argument as written"
    "subvol=@pe\u0302che"              ; French, peach, decomposed ê (NFD)
    (apply-sanitiser %argument "subvol=@pe\u0302che"))
  (test-equal "accepts non-Latin text unchanged"
    "LABEL=تفاح"                        ; Arabic, apple (tuffah)
    (apply-sanitiser %argument "LABEL=تفاح"))
  (test-error "rejects a symbol" &field-type-violation
    (apply-sanitiser %argument 'noatime)))

(test-group "%boolean"
  (test-equal "accepts #t"
    #t
    (apply-sanitiser %boolean #t))
  (test-equal "accepts #f"
    #f
    (apply-sanitiser %boolean #f))
  (test-error "rejects a non-boolean" &field-type-violation
    (apply-sanitiser %boolean 'true)))

(test-group "%integer"
  (test-equal "accepts an integer"
    42
    (apply-sanitiser %integer 42))
  (test-error "rejects a string" &field-type-violation
    (apply-sanitiser %integer "42"))
  (test-error "rejects an inexact" &field-type-violation
    (apply-sanitiser %integer 1.5)))

(test-group "enumeration"
  (define %lvm-kind (enumeration mirror raid0 raid1))

  (test-equal "accepts an allowed symbol"
    'raid1
    (apply-sanitiser %lvm-kind 'raid1))

  (test-error "rejects a symbol outside the set" &field-type-violation
    (apply-sanitiser %lvm-kind 'raid5))

  (test-error "rejects a non-symbol" &field-type-violation
    (apply-sanitiser %lvm-kind "mirror")))

(test-group "maybe"
  (define %maybe-string (maybe %string))

  (test-equal "accepts %unset"
    %unset
    (apply-sanitiser %maybe-string %unset))
  (test-equal "accepts the inner type"
    "x"
    (apply-sanitiser %maybe-string "x"))
  (test-error "rejects what the inner type rejects" &field-type-violation
    (apply-sanitiser %maybe-string 'not-a-string)))

(test-group "list-of"
  (define %list-of-integer (list-of %integer))

  (test-equal "accepts a list of inner type values"
    '(1 2 3)
    (apply-sanitiser %list-of-integer '(1 2 3)))

  (test-equal "accepts the empty list"
    '()
    (apply-sanitiser %list-of-integer '()))

  (test-error "rejects a non list" &field-type-violation
    (apply-sanitiser %list-of-integer 1))

  (test-error "rejects a list with a bad element" &field-type-violation
    (apply-sanitiser %list-of-integer '(1 "two" 3))))

(test-group "field type violation"
  (define caught
    (guard (exn ((field-type-violation? exn) exn))
      (apply-sanitiser %integer "not-an-int")
      #f))

  (test-assert "raised violation is a partisan-error"
    (guard (exn ((partisan-error? exn) #t))
      (apply-sanitiser %integer "not-an-int")
      #f))

  (test-equal "value field"
    "not-an-int"
    (field-type-violation-value caught))

  (test-eq "field-type field points back to the rejecting type"
    %integer
    (field-type-violation-field-type caught)))

(test-end "schema-types")
