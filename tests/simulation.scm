;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests simulation)
  #:use-module (partisan errors)
  #:use-module (partisan load)
  #:use-module (partisan parted)
  #:use-module (partisan plan)
  #:use-module (partisan runtime)
  #:use-module ((partisan storage)
                #:select (%partisan-storage-path
                          %storage-registry
                          discover-storages))
  #:use-module (partisan topology)
  #:use-module (quickcheck generator)
  #:use-module (quickcheck property)
  #:use-module ((tests helpers files) #:select (with-temp-layout))
  #:use-module (tests helpers generators)
  #:use-module (tests helpers quickcheck)
  #:use-module (tests helpers simulator)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-64))

;;;
;;; Properties of 'apply' on a simulated machine, see (tests helpers
;;; simulator):
;;;
;;;  - applying a plan and planning again plans nothing;
;;;  - after a crash or a power loss at any command of a run, planning
;;;    again destroys nothing, and applying that plan converges;
;;;  - foreign data is never destroyed without consent;
;;;  - a mounted device is never written over;
;;;  - what can change in place, such as a partition name, is updated, not
;;;    destroyed.
;;;
;;; Checking that a run converges after a crash at each point is the idea
;;; of CrashMonkey's bounded black-box crash testing:
;;;   <https://www.usenix.org/conference/osdi18/presentation/mohan>
;;;

(define (source->layout source)
  (with-temp-layout source "simulation"
    (lambda (path)
      (define layout (load-layout path))
      (validate-layout layout)
      layout)))

;; A simulation of LAYOUT: procedures to plan and apply on a machine that
;; starts as a history leaves it, each returning the history after it.
(define (simulation layout)
  (define partitions (layout-partition-devices layout))
  (define disks (layout-disk-devices layout))
  (define* (runtime-for state history #:key crash-after)
    (simulated-runtime state #:history history #:partitions partitions
                       #:disks disks #:crash-after crash-after))
  (define (plan history)
    (plan-layout layout (runtime-for (mock-state) history)))
  (define* (run steps history #:key crash-after allow-destroy?)
    (define state (mock-state))
    (apply-plan steps (runtime-for state history #:crash-after crash-after)
                #:allow-destroy? allow-destroy?)
    (simulation-history state history))
  (define* (run-crashing steps history crash-after torn?)
    (define state (mock-state))
    (guard (exception ((simulated-crash? exception)
                       (post-crash-history state history torn?)))
      (apply-plan steps (runtime-for state history #:crash-after crash-after))
      (simulation-history state history)))
  (values plan run run-crashing))

(define (kinds steps)
  (map step-kind steps))

(define (converges? source)
  (define layout (source->layout source))
  (receive (plan run run-crashing) (simulation layout)
    (define steps (plan '()))
    (and (null? (destructive-steps steps))
         (null? (plan (run steps '()))))))

(define (converges-after-crash? source crash-after torn?)
  (define layout (source->layout source))
  (receive (plan run run-crashing) (simulation layout)
    (define crashed (run-crashing (plan '()) '() crash-after torn?))
    (define recovery (plan crashed))
    (and (null? (destructive-steps recovery))
         (null? (plan (run recovery crashed))))))

;; Return #t when the plan of a layout whose first disk holds FOREIGN
;; destroys, and applying it without consent raises before running any
;; command that changes the machine.
(define (refuses-to-destroy? source foreign)
  (define layout (source->layout source))
  (define history `((content ,(first (layout-disk-devices layout)) ,foreign)))
  (receive (plan run run-crashing) (simulation layout)
    (define steps (plan history))
    (and (pair? (destructive-steps steps))
         (guard (exception ((destructive-plan-refused? exception) #t))
           (run steps history)
           #f))))

;; Return #t when, after applying the layout, renaming its first partition
;; plans an update and nothing else.
(define (updates-in-place? source)
  (define layout (source->layout source))
  (define disk (first (layout-disk-devices layout)))
  (receive (plan run run-crashing) (simulation layout)
    (define applied (run (plan '()) '()))
    (define renamed
      (append applied
              `(("libparted" "commit" ,disk "name 1 \"renamed\""))))
    (equal? '(update) (kinds (plan renamed)))))

;; Return #t when, after applying the layout, a foreign file system mounted
;; on the device of a partition's content makes the next plan raise
;; &device-in-use instead of planning to format over it, or when the layout
;; has no such device.
(define (refuses-in-use? source)
  (define layout (source->layout source))
  (define (in-use-history applied device)
    (append applied
            `((content ,device (fs "foreign" "11111111-2222-4333-8444-777777777777"))
              ("mount" "-t" "foreign" "-o" "defaults" ,device "/foreign"))))
  (receive (plan run run-crashing) (simulation layout)
    (match (layout-partition-devices layout)
      (() #t)
      (((device . _) . _)
       (define history (in-use-history (run (plan '()) '()) device))
       (guard (exception ((device-in-use-error? exception)
                          (string=? device (device-in-use-device exception))))
         (plan history)
         #f)))))

(define choose-foreign-content
  (choose-element '(data
                    (fs "ext4" "11111111-2222-4333-8444-555555555555")
                    (swap "11111111-2222-4333-8444-666666666666"))))

(define (explain-steps arguments)
  (match (assq-ref arguments 'source)
    (#f *unspecified*)
    (source
     (receive (plan run run-crashing) (simulation (source->layout source))
       (display-plan (plan '()))))))

(test-begin "simulation")

;; Discover the storage types once for every case.
(parameterize ((%storage-registry
                (discover-storages (%partisan-storage-path))))
  (test-assert "applying a plan, then planning again, plans nothing"
    (property-holds? 'apply-converges
                     (property ((source choose-layout-source))
                       (converges? source))
                     #:explain explain-steps))

  (test-assert "after a crash anywhere, the next plan destroys nothing and converges"
    (property-holds? 'crash-converges
                     (property ((source choose-layout-source)
                                (crash-after (choose-integer 0 40))
                                (torn? choose-boolean))
                       (converges-after-crash? source crash-after torn?))
                     #:explain explain-steps))

  (test-assert "foreign data is not destroyed without consent"
    (property-holds? 'destroy-refused
                     (property ((source choose-layout-source)
                                (foreign choose-foreign-content))
                       (refuses-to-destroy? source foreign))))

  (test-assert "a device in use is not written over"
    (property-holds? 'in-use-refused
                     (property ((source choose-layout-source))
                       (refuses-in-use? source))
                     #:explain explain-steps))

  (test-assert "a renamed partition is updated in place"
    (property-holds? 'update-in-place
                     (property ((source choose-layout-source))
                       (updates-in-place? source)))))

(test-end "simulation")
