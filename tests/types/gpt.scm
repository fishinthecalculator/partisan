;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests types gpt)
  #:use-module (partisan runtime)
  #:use-module (partisan storage)
  #:use-module (partisan types gpt)
  #:use-module (partisan types partition)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-64))

;;; Drives the create-side idempotency probe of (partisan types gpt),
;;; the only consumer of its lsblk-JSON parsing.  The parsing now goes
;;; through define-json-type records (scm->lsblk-report /
;;; scm->block-device) rather than hand-walked guile-json alists, so
;;; these tests double as the regression harness for that rewrite: a
;;; matching probe must be parsed field-for-field well enough that
;;; gpt-create recognises the on-disk table and skips the destructive
;;; commit.  The lsblk output is injected through the mock-runtime's
;;; capture, so no test reads a real block device.

(define* (build-gpt #:key (device "/dev/sda") (name "main-gpt")
                    (esp-name "esp") (root-name "root"))
  ;; Two explicit-sector partitions; the resolved <partition-spec>
  ;; tuples are (1 ESP-NAME 2048 22527) and (2 ROOT-NAME 22528 480127).
  (gpt (name name) (device device)
       (partitions
        (list
         (partition (name esp-name) (number 1)
                    (start-sector 2048) (end-sector 22527)
                    (filesystem-type-name "fat32"))
         (partition (name root-name) (number 2)
                    (start-sector 22528) (end-sector 480127)
                    (filesystem-type-name "ext4"))))))

;; lsblk --json --bytes output whose two partitions reproduce build-gpt's
;; tuples exactly: START counts 512-byte units, SIZE is bytes, so a
;; 20480-sector ESP is 10485760 bytes and a 457600-sector root is
;; 234291200 bytes.  PARTLABEL is null on the disk itself, as lsblk
;; renders an absent column.
(define %matching-json
  "{\"blockdevices\":[{\"path\":\"/dev/sda\",\"type\":\"disk\",\"pttype\":\"gpt\",\"partlabel\":null,\"partn\":null,\"start\":null,\"size\":512000000,\"log-sec\":512,\"children\":[{\"path\":\"/dev/sda1\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"esp\",\"partn\":1,\"start\":2048,\"size\":10485760,\"log-sec\":512},{\"path\":\"/dev/sda2\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"root\",\"partn\":2,\"start\":22528,\"size\":234291200,\"log-sec\":512}]}]}")

;; Same disk but carrying a single partition: a count mismatch against
;; build-gpt's two, so the table does not match.
(define %mismatching-json
  "{\"blockdevices\":[{\"path\":\"/dev/sda\",\"type\":\"disk\",\"pttype\":\"gpt\",\"partlabel\":null,\"partn\":null,\"start\":null,\"size\":512000000,\"log-sec\":512,\"children\":[{\"path\":\"/dev/sda1\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"esp\",\"partn\":1,\"start\":2048,\"size\":10485760,\"log-sec\":512}]}]}")

;; %matching-json with the esp label written decomposed (NFD) by
;; another tool: French, peach (pêche).
(define %decomposed-label-json
  "{\"blockdevices\":[{\"path\":\"/dev/sda\",\"type\":\"disk\",\"pttype\":\"gpt\",\"partlabel\":null,\"partn\":null,\"start\":null,\"size\":512000000,\"log-sec\":512,\"children\":[{\"path\":\"/dev/sda1\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"pe\u0302che\",\"partn\":1,\"start\":2048,\"size\":10485760,\"log-sec\":512},{\"path\":\"/dev/sda2\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"root\",\"partn\":2,\"start\":22528,\"size\":234291200,\"log-sec\":512}]}]}")

;; A destroy? runtime whose capture serves JSON for every command — the
;; lsblk probe gpt-create issues before deciding whether to commit.
(define (probe-runtime state json)
  (runtime
   (inherit (mock-runtime state
                          #:capture-returns (lambda _ (values 0 json ""))))
   (destroy? #t)))

(define %fruit-device "/dev/disk/by-id/バナナ")  ; Japanese, banana (banana)

;; %matching-json with non-Latin partition labels and device paths, as
;; lsblk --json prints them: raw UTF-8, not escaped.
(define %fruit-matching-json
  "{\"blockdevices\":[{\"path\":\"/dev/disk/by-id/バナナ\",\"type\":\"disk\",\"pttype\":\"gpt\",\"partlabel\":null,\"partn\":null,\"start\":null,\"size\":512000000,\"log-sec\":512,\"children\":[{\"path\":\"/dev/disk/by-id/バナナ1\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"ვაშლი\",\"partn\":1,\"start\":2048,\"size\":10485760,\"log-sec\":512},{\"path\":\"/dev/disk/by-id/バナナ2\",\"type\":\"part\",\"pttype\":\"gpt\",\"partlabel\":\"تفاح\",\"partn\":2,\"start\":22528,\"size\":234291200,\"log-sec\":512}]}]}")

(define (build-fruit-gpt)
  (build-gpt #:device %fruit-device
             #:name "яблоко"            ; Russian, apple (yabloko)
             #:esp-name "ვაშლი"         ; Georgian, apple (vashli)
             #:root-name "تفاح"))       ; Arabic, apple (tuffah)

(define %probe-command
  (list "lsblk" "--json" "--bytes" "--paths" "--output"
        "PATH,TYPE,PTTYPE,PARTLABEL,PARTN,START,SIZE,LOG-SEC" "/dev/sda"))

(test-begin "types/gpt")

(test-group "create-side idempotency"
  (test-equal "a matching on-disk table is skipped: only the probe runs"
    (list %probe-command)
    (receive (state) (mock-state)
      (parameterize ((current-warning-port (open-output-string)))
        ((storage-actions-ref gpt-storage 'create)
         (build-gpt) (probe-runtime state %matching-json)))
      ;; Skip means no libparted commit — the probe is the only call.
      (mock-state-replay state)))

  (test-assert "the skip warning names the device"
    (receive (state) (mock-state)
      (define warnings (open-output-string))
      (parameterize ((current-warning-port warnings))
        ((storage-actions-ref gpt-storage 'create)
         (build-gpt) (probe-runtime state %matching-json)))
      (string-contains (get-output-string warnings) "/dev/sda")))

  (test-assert "a differing on-disk table is not skipped"
    ;; A one-partition probe against the two-partition layout must fail
    ;; the match, so gpt-create proceeds to commit.  The device does not
    ;; exist, so the commit raises rather than touching anything; what
    ;; the test asserts is only that the skip warning did NOT fire.
    (receive (state) (mock-state)
      (define warnings (open-output-string))
      (parameterize ((current-warning-port warnings))
        (guard (exn (#t #t))
          ((storage-actions-ref gpt-storage 'create)
           (build-gpt #:device "/dev/partisan-nonexistent-test")
           (probe-runtime state %mismatching-json))))
      (not (string-contains (get-output-string warnings)
                            "already matches"))))

  (test-equal "non-Latin labels and device reach the probe and match"
    (list (list "lsblk" "--json" "--bytes" "--paths" "--output"
                "PATH,TYPE,PTTYPE,PARTLABEL,PARTN,START,SIZE,LOG-SEC"
                %fruit-device)
          #t)
    (receive (state) (mock-state)
      (define warnings (open-output-string))
      (parameterize ((current-warning-port warnings))
        ((storage-actions-ref gpt-storage 'create)
         (build-fruit-gpt) (probe-runtime state %fruit-matching-json)))
      (list (car (mock-state-replay state))
            (and (string-contains (get-output-string warnings)
                                  %fruit-device)
                 #t))))

  (test-equal "a decomposed label on disk matches its precomposed declaration"
    (list %probe-command)
    (receive (state) (mock-state)
      (parameterize ((current-warning-port (open-output-string)))
        ((storage-actions-ref gpt-storage 'create)
         (build-gpt #:esp-name "p\u00eache") ; French, peach, precomposed ê
                                             ; (NFC)
         (probe-runtime state %decomposed-label-json)))
      ;; Skip means no libparted commit — the probe is the only call.
      (mock-state-replay state)))

  (test-equal "the record keeps its non-Latin name"
    "яблоко"                            ; Russian, apple (yabloko)
    (gpt-name (build-fruit-gpt))))

(test-end "types/gpt")
