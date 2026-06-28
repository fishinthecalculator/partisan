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
    (apply-sanitiser %string #t)))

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
