;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan types swap)
  #:use-module (partisan errors)
  #:use-module (partisan introspection)
  #:use-module (partisan log)
  #:use-module (partisan runtime)
  #:use-module (partisan schema)
  #:use-module (partisan schema fields)
  #:use-module (partisan schema summary)
  #:use-module (partisan storage)
  #:use-module ((partisan utils) #:select (read-file))
  #:use-module ((partisan tools util-linux)
                #:select (blkid-fields mkswap! swapon! swapoff!))
  #:use-module ((partisan types filesystem)
                #:select (%uuid-string canonical-uuid))
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:export (swap
            swap?
            swap-schema
            swap-name
            swap-device
            swap-priority
            swap-discard-policy
            swap-uuid

            procfs-swap-active?

            swap-storage

            &destructive-mkswap-refused
            make-destructive-mkswap-refused
            destructive-mkswap-refused?
            destructive-mkswap-refused-device))

(define-exception-type &destructive-mkswap-refused &partisan-error
  make-destructive-mkswap-refused destructive-mkswap-refused?
  (device destructive-mkswap-refused-device))

(define (destructive-mkswap-error device)
  (make-exception
   (make-destructive-mkswap-refused device)
   (make-exception-with-message
    (format #f "refusing to mkswap ~a: \
runtime not authorised for destructive operations"
            device))
   (make-exception-with-origin 'partisan)))

(define-schema <swap> swap
  make-swap swap?

  swap-schema
  #:summary swap-summary
  (name swap-name %string
        "Name of the swap node.")
  (device swap-device %absolute-file-name
          "Absolute file name of the block device the swap area is
created on.")
  (priority swap-priority (maybe %integer)
            "Swap priority forwarded to @command{swapon --priority}."
            (default %unset))
  (discard-policy swap-discard-policy
                  (maybe (enumeration once pages both))
                  "Discard policy forwarded to @command{swapon --discard}."
                  (default %unset))
  (uuid swap-uuid (maybe %uuid-string)
        "UUID passed to @command{mkswap}.  When unset, @command{mkswap}
generates a random one."
        (default %unset)))

;; Return the cells 'parti explain' prints on SELF's heading line.
(define (swap-summary self)
  (list (summary-text '(device) (swap-device self))))

;;;
;;; Actions.
;;;

;; Return @code{#t} when SELF's device already carries a swap signature
;; and, when @code{uuid} is set, the declared UUID.  When the device is
;; unformatted or there is a mismatch return @code{#f}.
(define (swap-matches? self runtime)
  (define fields (blkid-fields runtime (swap-device self)))
  (define declared-uuid (swap-uuid self))
  (define (field name) (assoc-ref fields name))
  (and fields
       (equal? (field "TYPE") "swap")
       (or (unset? declared-uuid)
           (and (field "UUID")
                (string=? (canonical-uuid (field "UUID"))
                          (canonical-uuid declared-uuid))))))

;; Run 'mkswap' on SELF's device, skipping it with a warning when it is
;; already the declared swap area, unless forced.
(define (swap-create self runtime)
  (define device (swap-device self))
  (define uuid (swap-uuid self))
  (unless (runtime-destroy? runtime)
    (raise-exception (destructive-mkswap-error device)))
  (if (and (not (runtime-dry-run? runtime)) ;so plan can keep working
           (not (runtime-force? runtime))
           (swap-matches? self runtime))
      (begin
        (warn "skipping mkswap on ~a: already a swap area as declared"
              device)
        *unspecified*)
      (mkswap! runtime device #:uuid (if (unset? uuid) #f uuid))))

(define* (procfs-swap-active? device #:optional (path "/proc/swaps"))
  "Return @code{#t} when DEVICE is an active swap area according to PATH,
a @file{/proc/swaps} file."
  (define text (read-file path))
  (define (source-column? column)
    (and (positive? (string-length column))
         (eqv? (string-ref column 0) #\/)
         (string=? column device)))
  (define (lists-device? line)
    (match (filter (lambda (column)
                     (not (string-null? column)))
                   (string-split line #\space))
      (((? source-column?) . _) #t)
      (_ #f)))
  (and text
       (any lists-device? (string-split text #\newline))))

;; Activate SELF's swap area with @code{swapon}, idempotently.  Skips
;; the call when the device already appears in @file{/proc/swaps}.
(define (swap-mount self runtime)
  (define device (swap-device self))
  (define priority (swap-priority self))
  (define discard (swap-discard-policy self))
  (if (procfs-swap-active? device)
      *unspecified*
      (swapon! runtime device
               #:priority (if (unset? priority) #f priority)
               #:discard (if (unset? discard) #f discard))))

;; Deactivate SELF's swap area with @code{swapoff}.
(define (swap-unmount self runtime)
  (swapoff! runtime (swap-device self)))

;;;
;;; Introspection
;;;

;; Claim FACTS when the kernel probes it as swap.  Priority and discard
;; policy cannot be probed from the signature and stay unset.
(define (swap-introspect facts runtime)
  (define filesystem-type (block-device-facts-filesystem-type facts))
  (and filesystem-type
       (string=? filesystem-type "swap")
       (swap
        (name (string-append (block-device-reference-name facts)
                             "-swap"))
        (device (block-device-facts-device facts)))))

(define swap-storage
  (storage
   (schema swap-schema)
   (actions (list (storage-action 'create swap-create)
                  (storage-action 'mount swap-mount)
                  (storage-action 'unmount swap-unmount)))
   (specs (list (storage-spec 'introspect swap-introspect)))
   (tools (list (cons 'create '("mkswap" "blkid"))
                (cons 'mount '("swapon"))
                (cons 'unmount '("swapoff"))))))
