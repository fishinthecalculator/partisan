;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

;;; Read and replay the log the dm-log-writes device-mapper target writes,
;;; so that a test can rebuild the state of a disk after any prefix of the
;;; writes it received, as a crash would leave it.
;;;
;;; This replaces the replay-log tool of
;;; <https://github.com/josefbacik/log-writes>
;;; We follow its format, as copied from src/log-writes/log-writes.h and
;;; replay-log.c of xfstests 2026.03.20:
;;;   - sector 0 holds the super block: the magic, the version and the
;;;     number of entries as little-endian 64-bit integers, then the sector
;;;     size as a 32-bit one.
;;;   - each entry takes one sector, its header first: the sector written,
;;;     the number of sectors, the flags and the length of the inline data,
;;;     as little-endian 64-bit integers, then the inline data, the text of
;;;     a mark;
;;;   - the sectors written follow their entry, except for discards.
;;; The target logs writes once they reached stable storage, at the next
;;; flush or as FUA writes:
;;;   <https://docs.kernel.org/admin-guide/device-mapper/log-writes.html>
;;; Every prefix of the log is then a state the disk could be in after a
;;; power loss, which is how CrashMonkey uses it (OSDI '18):
;;;   <https://www.usenix.org/conference/osdi18/presentation/mohan>
;;;
;;; The module has no dependency on Guix so that the guest of a system test
;;; can load it.

(define-module (partisan tests log-writes)
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (%log-writes-magic
            %log-flush-flag
            %log-fua-flag
            %log-discard-flag
            %log-mark-flag

            log-entry
            log-entry?
            log-entry-sector
            log-entry-sector-count
            log-entry-flags
            log-entry-mark
            log-entry-data-offset
            log-entry-durable?

            read-log-writes
            replay-log-writes
            crash-points))

(define %log-writes-magic #x6a736677736872)
(define %log-writes-version 1)

(define %log-flush-flag 1)
(define %log-fua-flag 2)
(define %log-discard-flag 4)
(define %log-mark-flag 8)

;; Bytes of the fixed part of an entry header.
(define %entry-header-bytes 32)

;; An entry of the log.  SECTOR and SECTOR-COUNT are in sectors of the
;; log's sector size; DATA-OFFSET is where the sectors written start in the
;; log file.  MARK is the text of a mark, or #f.
(define-record-type <log-entry>
  (log-entry sector sector-count flags mark data-offset)
  log-entry?
  (sector log-entry-sector)
  (sector-count log-entry-sector-count)
  (flags log-entry-flags)
  (mark log-entry-mark)
  (data-offset log-entry-data-offset))

(define (flag? entry flag)
  (not (zero? (logand flag (log-entry-flags entry)))))

(define (log-entry-durable? entry)
  "Return #t when ENTRY is a flush, a FUA write or a mark: a point where
everything logged before it is on stable storage."
  (or (flag? entry %log-flush-flag)
      (flag? entry %log-fua-flag)
      (flag? entry %log-mark-flag)))

(define (malformed-log file reason)
  (make-exception
   (make-error)
   (make-exception-with-message
    (format #f "~a: not a dm-log-writes log: ~a" file reason))))

;; Return the bytevector of COUNT bytes at OFFSET of PORT, or raise.
(define (read-at port file offset count)
  (seek port offset SEEK_SET)
  (match (get-bytevector-n port count)
    ((? eof-object?) (raise-exception (malformed-log file "truncated")))
    (bytes
     (unless (= count (bytevector-length bytes))
       (raise-exception (malformed-log file "truncated")))
     bytes)))

(define (u64-at bytes index)
  (bytevector-u64-ref bytes index (endianness little)))

;; Return the entry whose header is at POSITION of PORT, reading FILE whose
;; sectors are SECTOR-SIZE bytes, and the position of the next entry.
(define (read-entry port file position sector-size)
  (define header (read-at port file position %entry-header-bytes))
  (define flags (u64-at header 16))
  (define (set? flag) (not (zero? (logand flags flag))))
  (define sector-count (u64-at header 8))
  (define data-offset (+ position sector-size))
  (values (log-entry (u64-at header 0) sector-count flags
                     (and (set? %log-mark-flag)
                          (utf8->string
                           (read-at port file
                                    (+ position %entry-header-bytes)
                                    (u64-at header 24))))
                     data-offset)
          (if (set? %log-discard-flag)
              data-offset
              (+ data-offset (* sector-count sector-size)))))

(define (read-log-writes file)
  "Return two values: the sector size of the dm-log-writes log in FILE and
the list of its entries, in the order the target logged them."
  (call-with-input-file file
    (lambda (port)
      (define super (read-at port file 0 28))
      (unless (= %log-writes-magic (u64-at super 0))
        (raise-exception (malformed-log file "bad magic")))
      (unless (= %log-writes-version (u64-at super 8))
        (raise-exception (malformed-log file "unknown version")))
      (define sector-size
        (bytevector-u32-ref super 24 (endianness little)))
      (define (entries remaining position result)
        (if (zero? remaining)
            (reverse result)
            (receive (entry next)
                (read-entry port file position sector-size)
              (entries (- remaining 1) next (cons entry result)))))
      (values sector-size (entries (u64-at super 16) sector-size '())))
    #:binary #t))

(define (replay-log-writes file sector-size entries image)
  "Write to IMAGE, a file, what ENTRIES of the dm-log-writes log in FILE
wrote, in order.  Discarded sectors are written with zeros, as replay-log
does on devices that can't discard."
  (call-with-input-file file
    (lambda (log)
      (define output (open-file image "r+b"))
      (for-each
       (lambda (entry)
         (define offset (* sector-size (log-entry-sector entry)))
         (define bytes (* sector-size (log-entry-sector-count entry)))
         (unless (zero? bytes)
           (seek output offset SEEK_SET)
           (put-bytevector
            output
            (if (flag? entry %log-discard-flag)
                (make-bytevector bytes 0)
                (read-at log file (log-entry-data-offset entry) bytes)))))
       entries)
      (close-port output))
    #:binary #t))

(define* (crash-points entries #:key (extra 8))
  "Return the lengths of the prefixes of ENTRIES to replay as crash states,
in increasing order: none, every durable point, EXTRA prefixes spread
evenly between, and all of them."
  (define total (length entries))
  (define durable
    (filter-map (lambda (entry length)
                  (and (log-entry-durable? entry) length))
                entries
                (iota total 1)))
  (define spread
    (map (lambda (k) (quotient (* k total) (+ extra 1)))
         (iota extra 1)))
  (sort (delete-duplicates (append (list 0 total) durable spread)) <))
