;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (tests helpers simulator)
  #:use-module (partisan errors)
  #:use-module (partisan parted)
  #:use-module ((partisan parted errors) #:select (make-parted-error))
  #:use-module (partisan runtime)
  #:use-module (partisan schema fields)
  #:use-module (partisan topology)
  #:use-module (partisan types disk)
  #:use-module (partisan types gpt)
  #:use-module (partisan types partition)
  #:use-module (guix-lib guix records)
  #:use-module (json)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:export (layout-partition-devices
            layout-disk-devices

            simulated-runtime
            simulation-history
            post-crash-history
            history-machine

            machine?
            machine-table
            machine-content
            machine-subvolumes
            machine-mounts
            machine-swaps

            &simulated-crash
            simulated-crash?
            simulated-crash-command

            effectful-command?))

;;;
;;; A deterministic simulation of the machine partisan acts on, in the
;;; spirit of FoundationDB's simulation testing:
;;;   <https://www.foundationdb.org/files/fdb-paper.pdf>
;;;
;;; The state of the simulated machine is a fold over the history of the
;;; commands the runtime ran, as a mock runtime records them, so it holds
;;; no mutable state of its own.  The history may start with setup events:
;;;
;;;   (content DEVICE-OR-FILE CONTENT)   put CONTENT there
;;;   (torn COMMAND)                     COMMAND was cut by a power loss
;;;   (reboot)                           the machine restarted: nothing is
;;;                                      mounted nor used as swap
;;;
;;; CONTENT is 'zero, 'data (bytes with no signature), (fs TYPE UUID) or
;;; (swap UUID).  Files are keyed by (DEVICE . PATH), PATH relative to the
;;; root of the file system on DEVICE.
;;;
;;; A crash is injected by raising '&simulated-crash' instead of running the
;;; Nth effectful command.  The machine after the crash is the fold of the
;;; history before it, plus a 'torn' event when the command was cut while
;;; writing, which is how CrashMonkey's ACE explores crash states:
;;;   <https://www.usenix.org/conference/osdi18/presentation/mohan>
;;;

(define-exception-type &simulated-crash &exception
  make-simulated-crash simulated-crash?
  (command simulated-crash-command))

;;;
;;; Layout helpers.
;;;

(define (layout-partition-devices layout)
  "Return the alist mapping the content device of each partition of
LAYOUT to the pair (DISK . NUMBER)."
  (append-map
   (lambda (node)
     (filter-map
      (lambda (partition)
        (define content (partition-content partition))
        (define device
          (and (not (unset? content))
               (false-if-exception
                ((record-accessor (record-type-descriptor content) 'device)
                 content))))
        (and device
             (cons device (cons (gpt-device node)
                                (partition-number partition)))))
      (gpt-partitions node)))
   (filter gpt? (collect-nodes layout))))

(define (layout-disk-devices layout)
  "Return the devices of the disks of LAYOUT."
  (map disk-device (filter disk? (collect-nodes layout))))

;;;
;;; The machine.
;;;

(define-record-type* <machine> sim-machine
  make-machine machine?
  ;; Alist: disk -> table-observation.
  (tables machine-tables (default '()))
  ;; Alist: device, file key -> content. The first entry wins.
  (contents machine-contents (default '()))
  ;; Alist: device -> list of subvolume paths.
  (subvolumes machine-subvolumes-alist (default '()))
  ;; Alist: directory -> (device type options).
  (mounts machine-mounts (default '()))
  ;; List of active swap areas.
  (swaps machine-swaps (default '()))
  ;; Number of temporary directories made so far.
  (temporaries machine-temporaries (default 0))
  ;; Number of commands run so far, the seed of generated UUIDs.
  (clock machine-clock (default 0)))

(define (machine-table machine disk)
  (assoc-ref (machine-tables machine) disk))

(define (machine-content machine key)
  (assoc-ref (machine-contents machine) key))

(define (machine-subvolumes machine device)
  (or (assoc-ref (machine-subvolumes-alist machine) device) '()))

(define (with-content machine key content)
  (sim-machine (inherit machine)
           (contents (acons key content (machine-contents machine)))))

;; Return MACHINE where nothing is left of the files and subvolumes of
;; the file system on DEVICE.
(define (forget-file-system machine device)
  (sim-machine
   (inherit machine)
   (contents (remove (match-lambda
                       (((? pair? key) . _) (equal? (car key) device))
                       (_ #f))
                     (machine-contents machine)))
   (subvolumes (alist-delete device (machine-subvolumes-alist machine)))))

;;;
;;; The configuration of a simulation: which devices exist.
;;;

(define-record-type* <world> world
  make-world world?
  ;; Alist: partition device -> (DISK . NUMBER).
  (partitions world-partitions (default '()))
  (disks world-disks (default '())))

(define (partition-of world device)
  (assoc-ref (world-partitions world) device))

;; Return #t when DEVICE exists on MACHINE.
(define (device-exists? world machine device)
  (or (member device (world-disks world))
      (match (partition-of world device)
        ((disk . number)
         (and=> (machine-table machine disk)
                (lambda (table)
                  (any (lambda (partition)
                         (= number (observed-partition-number partition)))
                       (table-observation-partitions table)))))
        (#f #f))))

;; Return the content of DEVICE, a disk or partition, on MACHINE.
(define (device-content world machine device)
  (or (machine-content machine device)
      (if (member device (world-disks world)) 'zero 'data)))

;;;
;;; Paths: files live on mounted file systems.
;;;

;; Return (DEVICE . RELATIVE-PATH OPTIONS) for PATH, a file under a mount
;; of MACHINE, or #f.
(define (resolve-path machine path)
  (any (match-lambda
         ((directory device type options)
          (define prefix (string-append directory "/"))
          (and (string-prefix? prefix path)
               (list device
                     (string-append "/" (substring path (string-length prefix)))
                     options))))
       (machine-mounts machine)))

(define (read-only-options? options)
  (member "ro" (string-split options #\,)))

;;;
;;; Partition tables.
;;;

;; Return the table edit EDIT-TEXT, as 'table-edit->string' renders it,
;; reads back as, with 'add' giving (add NUMBER START END TYPE FLAGS).
(define (text->edit text)
  (define (read-tokens port tokens)
    (match (read port)
      ((? eof-object?) (reverse tokens))
      (token (read-tokens port (cons token tokens)))))
  (define tokens
    (call-with-input-string text (lambda (port) (read-tokens port '()))))
  (define (flag token)
    (string->symbol (substring (symbol->string token) (string-length "set:"))))
  (match tokens
    (('mklabel 'gpt) '(label))
    (('rm number) `(delete ,number))
    (('mkpart number name type start end . flags)
     `(add ,number ,start ,end ,type ,(map flag flags)))
    (('name number name) `(set-name ,number ,name))
    (('set number flag 'on) `(set-flag ,number ,flag))
    (('disk_set 'pmbr_boot on) `(set-pmbr-boot ,(eq? on 'on)))))

;; Libparted reports an 'esp' or 'boot' GPT partition with both flags, and
;; a "linux-swap(v1)" one with 'swap'.
(define (normalize-flags flags)
  (sort (delete-duplicates
         (append-map (lambda (flag)
                       (if (memq flag '(boot esp)) '(boot esp) (list flag)))
                     flags))
        (lambda (left right)
          (string<? (symbol->string left) (symbol->string right)))))

(define (renumber table partitions)
  (table-observation
   (inherit table)
   (partitions (sort partitions
                     (lambda (left right)
                       (< (observed-partition-number left)
                          (observed-partition-number right)))))))

;; Return TABLE after EDIT, or #f when libparted would refuse it.
(define (edit-table table edit)
  (define partitions (table-observation-partitions table))
  (define (numbered number)
    (find (lambda (partition) (= number (observed-partition-number partition)))
          partitions))
  (define (replace number procedure)
    (and (numbered number)
         (renumber table
                   (map (lambda (partition)
                          (if (= number (observed-partition-number partition))
                              (procedure partition)
                              partition))
                        partitions))))
  (define (lowest-free)
    (find (lambda (slot) (not (numbered slot)))
          (iota (+ 1 (length partitions)) 1)))
  (define (overlaps? start end)
    (any (lambda (partition)
           (not (or (< end (observed-partition-start-sector partition))
                    (> start (observed-partition-end-sector partition)))))
         partitions))
  (match edit
    (('label) (table-observation (inherit table) (label "gpt")
                                 (partitions '()) (pmbr-boot? #f)))
    (('delete number)
     (and (numbered number)
          (renumber table
                    (remove (lambda (partition)
                              (= number (observed-partition-number partition)))
                            partitions))))
    (('add number start end type flags)
     (and (= number (lowest-free))
          (not (overlaps? start end))
          (renumber table
                    (cons (observed-partition
                           (number number)
                           (name (pending-partition-name number))
                           (start-sector start)
                           (end-sector end)
                           (flags (normalize-flags
                                   (if (string-prefix? "linux-swap" type)
                                       (cons 'swap flags)
                                       flags))))
                          partitions))))
    (('set-name number name)
     (replace number (lambda (partition)
                       (observed-partition (inherit partition) (name name)))))
    (('set-flag number flag)
     (replace number (lambda (partition)
                       (observed-partition
                        (inherit partition)
                        (flags (normalize-flags
                                (cons flag
                                      (observed-partition-flags partition))))))))
    (('set-pmbr-boot on?)
     (table-observation (inherit table) (pmbr-boot? on?)))))

;; Return MACHINE after committing EDIT-TEXTS to DISK, or #f when
;; libparted would refuse them; a refused commit changes nothing.
(define (commit-table world machine disk edit-texts)
  (define edits (map text->edit edit-texts))
  (define start
    (match edits
      ((('label) . _) (table-observation (device disk) (label "gpt")))
      (_ (machine-table machine disk))))
  (define edited
    (and start
         (equal? "gpt" (table-observation-label start))
         (fold (lambda (edit table) (and table (edit-table table edit)))
               start
               edits)))
  (define (added-numbers)
    (filter-map (match-lambda (('add number . _) number) (_ #f)) edits))
  (define (deleted-numbers)
    (filter-map (match-lambda (('delete number) number) (_ #f)) edits))
  (define (touched? device)
    (match (partition-of world device)
      ((d . number) (and (string=? d disk)
                         (or (memv number (added-numbers))
                             (memv number (deleted-numbers))
                             (member '(label) edits))))
      (#f #f)))
  (and edited
       ;; New partitions hold whatever was on the disk before: stale data.
       (fold (lambda (device machine)
               (with-content (forget-file-system machine device) device 'data))
             (sim-machine (inherit machine)
                      (tables (acons disk edited
                                     (alist-delete disk
                                                   (machine-tables machine)))))
             (filter touched? (map car (world-partitions world))))))

;;;
;;; Probes.
;;;

(define (content->blkid content)
  (match content
    (('fs type uuid) (format #f "TYPE=~a~%UUID=~a~%" type uuid))
    (('swap uuid) (format #f "TYPE=swap~%UUID=~a~%" uuid))
    (_ #f)))

;; Return the content KEY, a device or a file path, holds, or #f when there
;; is no such device or file.
(define (probe-content world machine target)
  (cond
   ((resolve-path machine target)
    => (match-lambda
         ((device path options)
          (machine-content machine (cons device path)))))
   ((device-exists? world machine target)
    (match (and (member target (world-disks world))
                (machine-table machine target))
      (#f (device-content world machine target))
      (table 'table)))
   (else #f)))

(define (blkid world machine target)
  (match (probe-content world machine target)
    ('table (values 0 "PTTYPE=gpt\n" ""))
    (content (match (content->blkid content)
               (#f (values 2 "" ""))
               (text (values 0 text ""))))))

(define (proc-mounts machine)
  (string-concatenate
   (map (match-lambda
          ((directory device type options)
           (format #f "~a ~a ~a ~a 0 0~%" device directory type options)))
        (reverse (machine-mounts machine)))))

;; Return the /proc/self/mountinfo of MACHINE, as proc_pid_mountinfo(5)
;; documents it: the root of a btrfs mount is its subvol= option, and the
;; superblock is read-only when the mount options say so.
(define (proc-mountinfo machine)
  (define (option-value options name)
    (any (lambda (option)
           (and (string-prefix? name option)
                (substring option (string-length name))))
         (string-split options #\,)))
  (define (root options)
    (match (option-value options "subvol=")
      (#f "/")
      (subvolume (string-append "/" (string-trim subvolume #\/)))))
  (define (super-options options)
    (if (member "ro" (string-split options #\,)) "ro" "rw"))
  (define mounts (reverse (machine-mounts machine)))
  (define ids (iota (length mounts) 100))
  ;; A mount's parent is the latest earlier mount holding its directory;
  ;; the root mount, 1, is the parent of the others.
  (define (parent directory earlier)
    (match (filter-map (lambda (mount id)
                         (match mount
                           ((other . _)
                            (and (or (string=? other "/")
                                     (string=? other directory)
                                     (string-prefix? (string-append other "/")
                                                     directory))
                                 id))))
                       earlier
                       (list-head ids (length earlier)))
      (() 1)
      (candidates (last candidates))))
  (string-concatenate
   (map (lambda (mount id index)
          (match mount
            ((directory device type options)
             (format #f "~a ~a 0:~a ~a ~a ~a - ~a ~a ~a~%"
                     id (parent directory (list-head mounts index))
                     id (root options) directory options
                     type device (super-options options)))))
        mounts ids (iota (length mounts)))))

(define (proc-swaps machine)
  (string-concatenate
   (cons "Filename Type Size Used Priority\n"
         (map (lambda (swap) (format #f "~a partition 0 0 -2~%" swap))
              (reverse (machine-swaps machine))))))

;; Return the 'lsblk --json' report of DEVICES, or of every disk, on
;; MACHINE: each device with its path, its mountpoints, "[SWAP]" when it is
;; an active swap area, and its partitions as children.  As lsblk(8) from
;; util-linux 2.42.2 does, a device mounted nowhere has the mountpoints
;; [null].  Every requested column is reported the same way.
(define (lsblk world machine devices)
  (define (mountpoints device)
    (define directories
      (filter-map (match-lambda
                    ((directory (? (lambda (d) (string=? d device))) . _)
                     directory)
                    (_ #f))
                  (reverse (machine-mounts machine))))
    (match (append directories
                   (if (member device (machine-swaps machine)) '("[SWAP]") '()))
      (() #(null))
      (points (list->vector points))))
  (define (partitions disk)
    (map car
         (sort (filter (match-lambda
                         ((device d . number)
                          (and (string=? d disk)
                               (device-exists? world machine device))))
                       (world-partitions world))
               (lambda (left right) (< (cddr left) (cddr right))))))
  (define (entry device)
    `(("path" . ,device)
      ("mountpoints" . ,(mountpoints device))
      ,@(match (if (member device (world-disks world)) (partitions device) '())
          (() '())
          (children `(("children" . ,(list->vector (map entry children))))))))
  (scm->json-string
   `(("blockdevices"
      . ,(list->vector
          (map entry
               (filter (lambda (device) (device-exists? world machine device))
                       (match devices
                         (() (world-disks world))
                         (_ devices)))))))))

;;;
;;; Commands.
;;;

(define (generated-uuid machine)
  (format #f "00000000-0000-4000-8000-~12,'0d" (machine-clock machine)))

;; Return the UUID ARGUMENTS of a mkfs or mkswap command pin, or #f.
(define (pinned-uuid arguments)
  (match arguments
    (() #f)
    (((or "-U" "-i" "--uuid") uuid . _) uuid)
    (("-m" (? (lambda (option) (string-prefix? "uuid=" option)) option) . _)
     (substring option (string-length "uuid=")))
    ((_ . rest) (pinned-uuid rest))))

(define (file-system-type command)
  (match command
    ("mkfs.ext4" "ext4")
    ("mkfs.xfs" "xfs")
    ("mkfs.btrfs" "btrfs")
    ("mkfs.vfat" "vfat")))

(define (effectful-command? command)
  "Return #t when COMMAND, as recorded, changes the simulated machine."
  (match command
    (((or "wipefs" "mkfs.ext4" "mkfs.xfs" "mkfs.btrfs" "mkfs.vfat" "mkswap"
          "mount" "umount" "swapon" "swapoff") . _) #t)
    (("btrfs" "subvolume" "create" . _) #t)
    (("libparted" "commit" . _) #t)
    (_ #f)))

;; Return the machine KEY, a device or file path, can be written on, as
;; the content key, or #f when it is on a read-only mount or does not
;; exist.
(define (writable-key world machine target)
  (match (resolve-path machine target)
    ((device path options)
     (and (not (read-only-options? options)) (cons device path)))
    (#f (and (device-exists? world machine target)
             (not (assoc target (map (match-lambda
                                       ((directory device . _)
                                        (cons device directory)))
                                     (machine-mounts machine))))
             target))))

;; Return the status and output of COMMAND on MACHINE, and the machine
;; after it.
(define (run-command world machine command)
  (define (ok machine) (values 0 "" machine))
  (define (fail) (values 1 "" machine))
  (define (with-key target procedure)
    (match (writable-key world machine target)
      (#f (fail))
      (key (procedure key))))
  (define (make-content target content)
    (with-key target
      (lambda (key)
        (ok (with-content
             (sim-machine
              (inherit (if (string? key) (forget-file-system machine key)
                           machine))
              (tables (if (string? key)
                          (alist-delete key (machine-tables machine))
                          (machine-tables machine))))
             key content)))))
  (match command
    (("libparted" "commit" disk . edits)
     (match (commit-table world machine disk edits)
       (#f (fail))
       (machine* (ok machine*))))
    (("blkid" "-p" "-o" "export" target)
     (receive (status output errors) (blkid world machine target)
       (values status output machine)))
    (("cmp" "-s" "-n" _ target "/dev/zero")
     (values (match (probe-content world machine target)
               (#f 2)
               ('zero 0)
               (_ 1))
             "" machine))
    (("lsblk" "--json" "--bytes" "--paths" "--tree=PATH" "--output" columns
      . devices)
     (values 0 (lsblk world machine devices) machine))
    (("wipefs" "-a" target)
     (match (probe-content world machine target)
       ((or 'zero 'data) (ok machine))
       (_ (make-content target 'data))))
    (((and mkfs (or "mkfs.ext4" "mkfs.xfs" "mkfs.btrfs" "mkfs.vfat"))
      arguments ... target)
     (make-content target
                   `(fs ,(file-system-type mkfs)
                        ,(or (pinned-uuid arguments)
                             (generated-uuid machine)))))
    (("mkswap" arguments ... target)
     (match (probe-content world machine target)
       (#f (fail))
       (_ (make-content target
                        `(swap ,(or (pinned-uuid arguments)
                                    (generated-uuid machine)))))))
    (("mktemp" "-d")
     (values 0 (format #f "/tmp/simulated.~a~%" (machine-temporaries machine))
             (sim-machine (inherit machine)
                      (temporaries (+ 1 (machine-temporaries machine))))))
    (("mount" "-t" type "-o" options device directory)
     (match (and (device-exists? world machine device)
                 (device-content world machine device))
       (('fs (? (lambda (actual) (string=? actual type))) _)
        (ok (sim-machine (inherit machine)
                     (mounts (cons (list directory device type options)
                                   (machine-mounts machine))))))
       (_ (values 32 "" machine))))
    (("umount" directory)
     (if (assoc directory (machine-mounts machine))
         (ok (sim-machine (inherit machine)
                      (mounts (alist-delete directory
                                            (machine-mounts machine)))))
         (values 32 "" machine)))
    (("btrfs" "subvolume" "show" path)
     (match (resolve-path machine path)
       ((device relative options)
        (values (if (member (substring relative 1)
                            (machine-subvolumes machine device))
                    0 1)
                "" machine))
       (#f (fail))))
    (("btrfs" "subvolume" "create" path)
     (match (resolve-path machine path)
       ((device relative (? read-only-options?)) (fail))
       ((device relative options)
        (define existing (machine-subvolumes machine device))
        (if (member (substring relative 1) existing)
            (fail)
            (ok (sim-machine (inherit machine)
                         (subvolumes
                          (acons device (cons (substring relative 1) existing)
                                 (machine-subvolumes-alist machine)))))))
       (#f (fail))))
    (("test" "-e" path)
     (values (if (probe-content world machine path) 0 1) "" machine))
    (("swapon" arguments ... target)
     (match (probe-content world machine target)
       (('swap _) (ok (sim-machine (inherit machine)
                               (swaps (cons target (machine-swaps machine))))))
       (_ (fail))))
    (("swapoff" target)
     (ok (sim-machine (inherit machine)
                  (swaps (delete target (machine-swaps machine))))))
    (((or "mkdir" "rmdir" "chmod" "sync" "blockdev" "udevadm") . _)
     (ok machine))
    (_ (error "the simulator does not know this command:" command))))

;; Return the machine after EVENT.
(define (apply-event world machine event)
  (define ticked (sim-machine (inherit machine)
                          (clock (+ 1 (machine-clock machine)))))
  (match event
    (('content key content) (with-content ticked key content))
    (('reboot) (sim-machine (inherit ticked) (mounts '()) (swaps '())))
    (('torn command)
     (match command
       ;; A table commit is cut before the new table is complete:
       ;; libparted's old table stays.
       (("libparted" "commit" . _) ticked)
       (((or "wipefs" "mkfs.ext4" "mkfs.xfs" "mkfs.btrfs" "mkfs.vfat"
             "mkswap") arguments ... target)
        (match (writable-key world ticked target)
          (#f ticked)
          (key (with-content ticked key 'data))))
       (_ ticked)))
    (("libparted" "read" _) ticked)
    ((? list? command)
     (receive (status output machine*) (run-command world ticked command)
       machine*))))

(define* (history-machine history #:key (partitions '()) (disks '()))
  "Return the machine the events of HISTORY leave behind, where the
partition devices are PARTITIONS, an alist as
@code{layout-partition-devices} returns, and the disks are DISKS."
  (define world* (world (partitions partitions) (disks disks)))
  (fold (lambda (event machine) (apply-event world* machine event))
        (sim-machine)
        history))

;;;
;;; The runtime.
;;;

(define (simulation-history state history)
  "Return the history of a simulation that started from HISTORY and
recorded its commands into STATE."
  (append history (mock-state-replay state)))

(define (post-crash-history state history torn?)
  "Return the history of the machine after a crash raised by a simulated
runtime that recorded into STATE, starting from HISTORY: without the
command it did not run, or, when TORN?, with that command cut while it
wrote.  The machine then reboots."
  (define replay (mock-state-replay state))
  (define crashed (last replay))
  (append history
          (drop-right replay 1)
          (if torn? (list (list 'torn crashed)) '())
          '((reboot))))

(define* (simulated-runtime state #:key (history '()) (partitions '())
                            (disks '()) crash-after (root-mount "/mnt"))
  "Return a runtime acting on a simulated machine that starts as HISTORY
leaves it, recording the commands it runs into STATE.  PARTITIONS and DISKS
are as for @code{history-machine}.  When CRASH-AFTER is an integer, raise
@code{&simulated-crash} instead of running the effectful command that
comes after CRASH-AFTER of them."
  (define world* (world (partitions partitions) (disks disks)))
  ;; The mock records the command before calling us, so the current
  ;; machine is the fold of everything but the last recorded call.
  (define (current-machine)
    (fold (lambda (event machine) (apply-event world* machine event))
          (sim-machine)
          (append history (drop-right (mock-state-replay state) 1))))
  (define (maybe-crash command)
    (when (and crash-after
               (effectful-command? command)
               (> (count effectful-command? (mock-state-replay state))
                  crash-after))
      (raise-exception (make-simulated-crash command))))
  (define (run command)
    (maybe-crash command)
    (receive (status output machine)
        (run-command world* (current-machine) command)
      (values status output)))
  (runtime
   (inherit
    (mock-runtime
     state
     #:exec-returns (lambda (command)
                      (receive (status output) (run command) status))
     #:capture-returns (lambda (command)
                         (receive (status output) (run command)
                           (values status output "")))
     #:read-table-returns
     (lambda (device)
       (or (machine-table
            (fold (lambda (event machine) (apply-event world* machine event))
                  (sim-machine)
                  (append history (mock-state-replay state)))
            device)
           (table-observation (device device))))
     #:commit-table-returns
     (lambda (device edits)
       (define command (table-edits->command device edits))
       (maybe-crash command)
       (receive (status output machine)
           (run-command world* (current-machine) command)
         (unless (zero? status)
           (raise-exception
            (make-exception
             (make-parted-error)
             (make-exception-with-message
              (format #f "simulated libparted refused: ~s" command))
             (make-exception-with-origin 'partisan))))))
     #:read-file-returns
     (lambda (file)
       (define machine
         (fold (lambda (event machine) (apply-event world* machine event))
               (sim-machine)
               (append history (mock-state-replay state))))
       (match file
         ("/proc/mounts" (proc-mounts machine))
         ("/proc/self/mountinfo" (proc-mountinfo machine))
         ("/proc/swaps" (proc-swaps machine))
         (_ #f)))))
   (root-mount root-mount)))
