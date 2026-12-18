;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests log-writes)
  #:use-module (partisan tests log-writes)
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-64))

;;; These tests check the reader and the replay against logs written here.

(define %sector-size 512)

;; The process ID keeps test files run in parallel from sharing a name.
(define (scratch-file suffix)
  (string-append (or (getenv "TMPDIR") "/tmp")
                 "/partisan-log-writes-" (number->string (getpid)) "-"
                 suffix))

;; Return a bytevector of one sector holding the 64-bit little-endian
;; integers of FIELDS, then the bytes of TAIL.
(define (header-sector fields tail)
  (define bytes (make-bytevector %sector-size 0))
  (for-each (lambda (value index)
              (bytevector-u64-set! bytes (* 8 index) value
                                   (endianness little)))
            fields (iota (length fields)))
  (bytevector-copy! tail 0 bytes (* 8 (length fields))
                    (bytevector-length tail))
  bytes)

;; Write to FILE a log of ENTRIES, each (write SECTOR BYTE COUNT) for COUNT
;; sectors filled with BYTE, (flush), (discard SECTOR COUNT) or (mark
;; TEXT).
(define (write-log file entries)
  (call-with-output-file file
    (lambda (port)
      (define super (make-bytevector %sector-size 0))
      (bytevector-u64-set! super 0 %log-writes-magic (endianness little))
      (bytevector-u64-set! super 8 1 (endianness little))
      (bytevector-u64-set! super 16 (length entries) (endianness little))
      (bytevector-u32-set! super 24 %sector-size (endianness little))
      (put-bytevector port super)
      (for-each
       (match-lambda
         (('write sector byte count)
          (put-bytevector port (header-sector (list sector count 0 0)
                                              #vu8()))
          (put-bytevector port (make-bytevector (* count %sector-size)
                                                byte)))
         (('flush)
          (put-bytevector port (header-sector (list 0 0 %log-flush-flag 0)
                                              #vu8())))
         (('discard sector count)
          (put-bytevector port (header-sector
                                (list sector count %log-discard-flag 0)
                                #vu8())))
         (('mark text)
          (define bytes (string->utf8 text))
          (put-bytevector port (header-sector
                                (list 0 0 %log-mark-flag
                                      (bytevector-length bytes))
                                bytes))))
       entries))
    #:binary #t))

;; Return the first byte of each sector of IMAGE.
(define (first-bytes image)
  (define bytes (call-with-input-file image get-bytevector-all
                  #:binary #t))
  (map (lambda (sector) (bytevector-u8-ref bytes (* sector %sector-size)))
       (iota (quotient (bytevector-length bytes) %sector-size))))

;; Replay the first COUNT entries of the log of ENTRIES on an image of four
;; zeroed sectors, and return the first byte of each sector.
(define (replayed entries count)
  (define log (scratch-file "log"))
  (define image (scratch-file "image"))
  (write-log log entries)
  (call-with-output-file image
    (lambda (port) (put-bytevector port (make-bytevector (* 4 %sector-size) 0)))
    #:binary #t)
  (receive (sector-size read-entries) (read-log-writes log)
    (replay-log-writes log sector-size (list-head read-entries count) image))
  (define result (first-bytes image))
  (delete-file log)
  (delete-file image)
  result)

(define %entries
  ;; Japanese, banana (banana).
  '((mark "バナナ")
    (write 0 #xaa 2)
    (flush)
    (write 2 #xbb 1)
    (discard 1 1)
    (write 3 #xcc 1)))

(test-begin "log-writes")

(test-equal "entries read back with their sectors, flags and marks"
  `((0 0 ,%log-mark-flag "バナナ")
    (0 2 0 #f)
    (0 0 ,%log-flush-flag #f)
    (2 1 0 #f)
    (1 1 ,%log-discard-flag #f)
    (3 1 0 #f))
  (let ((log (scratch-file "read")))
    (write-log log %entries)
    (receive (sector-size entries) (read-log-writes log)
      (delete-file log)
      (map (lambda (entry)
             (list (log-entry-sector entry) (log-entry-sector-count entry)
                   (log-entry-flags entry) (log-entry-mark entry)))
           entries))))

(test-equal "each prefix of the log replays in order"
  '((0 0 0 0)
    (0 0 0 0)
    (#xaa #xaa 0 0)
    (#xaa #xaa 0 0)
    (#xaa #xaa #xbb 0)
    (#xaa 0 #xbb 0)
    (#xaa 0 #xbb #xcc))
  (map (lambda (count) (replayed %entries count)) (iota 7)))

(test-equal "crash points are the ends, the durable points and the spread"
  '(0 1 3 6)
  (let ((log (scratch-file "points")))
    (write-log log %entries)
    (receive (sector-size entries) (read-log-writes log)
      (delete-file log)
      (crash-points entries #:extra 1))))

(test-assert "a file that is not a log is refused"
  (let ((file (scratch-file "not-a-log")))
    (call-with-output-file file
      (lambda (port) (put-bytevector port (make-bytevector 1024 0)))
      #:binary #t)
    (guard (exception ((error? exception) (delete-file file) #t))
      (read-log-writes file)
      #f)))

(test-end "log-writes")
