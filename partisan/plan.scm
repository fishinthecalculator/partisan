;;; SPDX-License-Identifier: GPL-3.0-or-later
;;; Copyright © 2026 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (partisan plan)
  #:use-module (partisan errors)
  #:use-module (partisan parted)
  #:use-module (partisan runtime)
  #:use-module (partisan storage)
  #:use-module (partisan topology)
  #:use-module ((partisan utils) #:select (unescape-procfs-field))
  #:use-module ((partisan tools coreutils)
                #:select (make-temporary-directory!))
  #:use-module ((partisan tools util-linux)
                #:select (lsblk-devices
                          block-device-mountpoints
                          block-device-child-list
                          mount!
                          umount!))
  #:use-module (guix-lib guix records)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 receive)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:export (step
            step?
            step-kind
            step-device
            step-summary
            step-run

            plan-context
            plan-context?
            context-fresh?
            context-mark-fresh
            context-add-partition
            context-partition
            context-defer-rename

            probe-signature
            zeroed?
            blank-device?
            device-in-use?
            call-with-observation-mount
            call-with-scratch-mount
            plan-content

            plan-layout
            apply-plan
            display-plan
            destructive-steps
            step-commands
            strict-runtime

            &destructive-plan-refused
            make-destructive-plan-refused
            destructive-plan-refused?
            destructive-plan-refused-steps
            destructive-plan-error

            &device-in-use
            make-device-in-use
            device-in-use-error?
            device-in-use-device
            device-in-use-error

            &command-failed
            make-command-failed
            command-failed?
            command-failed-command
            command-failed-status))

;;;
;;; Plans.
;;;
;;; partisan first observes the disks, then computes a plan. A plan is the list of
;;; steps that turn what it observed into the layout.  A step creates what
;;; is missing, updates what can change in place (a partition name, a
;;; flag), or destroys data (writing over a foreign partition table,
;;; removing or moving a partition, formatting over a signature).  Applying
;;; the plan of a layout then planning it again yields no steps.
;;;
;;; As Ignition and systemd-repart do, partisan reuses what already matches
;;; and refuses to destroy anything unless the user allows it:
;;;   <https://coreos.github.io/ignition/operator-notes/>
;;;   <https://www.freedesktop.org/software/systemd/man/latest/systemd-repart.html>
;;;
;;; New partitions, and partitions whose content partisan is about to make,
;;; are written with a pending name (see 'pending-partition-name') that the
;;; last step of the plan replaces with the declared one, once the content
;;; is complete and flushed.  A run interrupted by a crash or a power loss
;;; leaves pending partitions behind, and the next plan redoes their content
;;; instead of treating it as foreign data.  The final renames come after a
;;; sync because file systems may reorder writes that the program did not
;;; order with a flush, as CrashMonkey and ALICE showed:
;;;   <https://www.usenix.org/conference/osdi18/presentation/mohan>
;;;   <https://www.usenix.org/conference/osdi14/technical-sessions/presentation/pillai>
;;;

;;;
;;; Steps.
;;;

;; One change of a plan.  KIND is 'create, 'update or 'destroy.  DEVICE is
;; the disk, partition or file the step changes, SUMMARY describes it, and
;; RUN, a procedure taking a runtime, carries it out.  Defined before its
;; first use, as its accessors are macros.  Field clauses see the fields
;; before them, so RUN can't refer to a variable named like one.
(define-record-type* <step> step
  make-step step?
  (kind step-kind)
  (device step-device)
  (summary step-summary)
  (run step-run))

;;;
;;; Typed exceptions.
;;;

(define-exception-type &destructive-plan-refused &partisan-error
  make-destructive-plan-refused destructive-plan-refused?
  (steps destructive-plan-refused-steps))

(define (destructive-plan-error steps)
  "Return the exception for a plan whose destructive STEPS the user did
not allow."
  (make-exception
   (make-destructive-plan-refused steps)
   (make-exception-with-message
    (format #f "refusing to destroy data without --allow-destroy:~{~%  ~a~}"
            (map step-summary steps)))
   (make-exception-with-origin 'partisan)))

(define-exception-type &device-in-use &partisan-error
  make-device-in-use device-in-use-error?
  (device device-in-use-device))

(define (device-in-use-error device what)
  "Return the exception for WHAT, a text, that can't happen while DEVICE
or one of its partitions is mounted or used as swap."
  (make-exception
   (make-device-in-use device)
   (make-exception-with-message
    (format #f "~a is in use: can't ~a" device what))
   (make-exception-with-origin 'partisan)))

(define-exception-type &command-failed &partisan-error
  make-command-failed command-failed?
  (command command-failed-command)
  (status command-failed-status))

(define (command-failed-error command status)
  (make-exception
   (make-command-failed command status)
   (make-exception-with-message
    (format #f "command failed with status ~a: ~a"
            status (string-join command " ")))
   (make-exception-with-origin 'partisan)))

(define (destructive-steps steps)
  "Return the steps among STEPS that destroy data."
  (filter (lambda (step) (eq? 'destroy (step-kind step))) steps))

(define (step-commands step)
  "Return the commands STEP runs, as lists of strings, without running
them."
  (define state (mock-state))
  ((step-run step) (dry-run-runtime state))
  (mock-state-replay state))

(define (strict-runtime base)
  "Return a runtime that runs commands through BASE and raises
@code{&command-failed} when one exits with a nonzero status."
  (runtime
   (inherit base)
   (exec (lambda command
           (define status (apply (runtime-exec base) command))
           (unless (eqv? 0 status)
             (raise-exception (command-failed-error command status)))
           status))))

;;;
;;; The context a plan is computed in, passed from node to node.
;;;

(define-record-type* <plan-context> plan-context
  make-plan-context plan-context?
  ;; Devices whose content are made by the plan from scratch: new partitions,
  ;; partitions it moves, pending partitions and content it formats.
  (fresh plan-context-fresh (default '()))
  ;; Alist mapping the device of a partition's content to the list
  ;; (DISK NUMBER NAME) of the partition.
  (partitions plan-context-partitions (default '()))
  ;; List of (DISK NUMBER NAME): the partitions the last step renames.
  (renames plan-context-renames (default '())))

(define (context-fresh? context device)
  "Return @code{#t} when the plan of CONTEXT makes the content of DEVICE
from scratch."
  (member device (plan-context-fresh context)))

(define (context-mark-fresh context device)
  "Return CONTEXT where the content of DEVICE is made from scratch."
  (if (context-fresh? context device)
      context
      (plan-context
       (inherit context)
       (fresh (cons device (plan-context-fresh context))))))

(define (context-add-partition context device disk number name)
  "Return a new plan-context, inheritig CONTEXT, and knowing that
DEVICE is partition NUMBER, named NAME, of DISK."
  (plan-context
   (inherit context)
   (partitions (acons device (list disk number name)
                      (plan-context-partitions context)))))

(define (context-partition context device)
  "Return the list (DISK NUMBER NAME) of the DEVICE partition, or
@code{#f} if the partition is unkown to CONTEXT."
  (assoc-ref (plan-context-partitions context) device))

(define (context-defer-rename context disk number name)
  "Return CONTEXT where the last step renames partition NUMBER of DISK to
NAME."
  (define rename (list disk number name))
  (if (member rename (plan-context-renames context))
      context
      (plan-context
       (inherit context)
       (renames (cons rename (plan-context-renames context))))))

(define (probe-signature runtime device)
  "Return what @command{blkid -p} finds on DEVICE: @code{'none} for no
signature, @code{'ambivalent} for several, or the alist of the fields it
reports.  Raise @code{&unreadable-device} when blkid can't read DEVICE."
  (define (field line)
    (match (string-index line #\=)
      (#f #f)
      (index (cons (substring line 0 index)
                   (substring line (+ index 1))))))
  (receive (status output errors)
      ((runtime-capture runtime) "blkid" "-p" "-o" "export" device)
    ;; blkid(8), util-linux 2.42.2: 2 when nothing is found or the device
    ;; can't be read, 8 for an ambivalent low-level probe.  Only a device
    ;; it can't read makes it print to standard error, such as "blkid:
    ;; error: /dev/sda: Permission denied": taking that for no signature
    ;; would plan over data that was never looked at.
    (match status
      (0 (match (filter-map field (string-split (or output "") #\newline))
           (() 'none)
           (fields fields)))
      (2 (if (string-null? (or errors ""))
             'none
             (raise-exception (unreadable-device-error device))))
      (8 'ambivalent)
      (_ 'none))))

;; The number of bytes of a device that must be zero for it to count as
;; blank. It corresponds to the area holding the partition tables and the
;; superblocks of the file systems partisan makes.
;; Erasing signatures with wipefs -a does not zero it btw.
(define %blank-bytes (* 1024 1024))

(define (zeroed? runtime device)
  "Return @code{#t} when the first mebibyte of DEVICE reads back as
zeroes."
  ;; cmp(1), GNU diffutils 3.12: 0 when the inputs are the same, 1 when
  ;; they differ or one ends first, 2 on trouble.
  (eqv? 0 ((runtime-exec runtime)
           "cmp" "-s" "-n" (number->string %blank-bytes)
           device "/dev/zero")))

(define (blank-device? runtime device)
  "Return @code{#t} when DEVICE carries no signature and its first
mebibyte is zeroed."
  (and (eq? 'none (probe-signature runtime device))
       (zeroed? runtime device)))

;; Return the mountpoints lsblk reports for BLOCK-DEVICE. swap areas
;; show as "[SWAP]".
(define (block-device-mountpoint-list block-device)
  (match (block-device-mountpoints block-device)
    ((? vector? mountpoints) (filter string? (vector->list mountpoints)))
    ((? list? mountpoints) (filter string? mountpoints))
    (_ '())))

(define (used-block-devices runtime device)
  (receive (status errors devices)
      (lsblk-devices runtime "PATH,MOUNTPOINTS" (list device))
    (define (used? block-device)
      (pair? (block-device-mountpoint-list block-device)))
    (define (descendants block-device)
      (cons block-device
            (append-map descendants (block-device-child-list block-device))))
    (filter used? (append-map descendants devices))))

(define (device-in-use? runtime device)
  "Return @code{#t} when DEVICE, or a device on it such as one of its
partitions, is mounted or used as swap."
  (pair? (used-block-devices runtime device)))

(define (scratch-directory runtime device)
  (if (runtime-dry-run? runtime)
      "/tmp/partisan-scratch"
      (or (make-temporary-directory! runtime)
          (raise-exception
           (command-failed-error '("mktemp" "-d") #f)))))

(define* (call-with-scratch-mount runtime device type proc
                                  #:key (options "defaults"))
  "Mount DEVICE, a file system of TYPE, with OPTIONS on a new directory,
call PROC with the directory, then unmount and remove it."
  (define directory (scratch-directory runtime device))
  (define status
    (mount! runtime device directory #:type type #:options options))
  ;; Calling PROC on the empty directory would observe nothing there.
  (unless (eqv? 0 status)
    ((runtime-exec runtime) "rmdir" directory)
    (raise-exception
     (command-failed-error
      (list "mount" "-t" type "-o" options device directory)
      status)))
  (dynamic-wind
    (const #t)
    (lambda () (proc directory))
    (lambda ()
      (umount! runtime directory)
      ((runtime-exec runtime) "rmdir" directory))))

;; Options to mount a file system without writing to it, not even to
;; replay its journal: 'noload' for ext4 and 'norecovery' for XFS, from
;; <https://docs.kernel.org/admin-guide/ext4.html> and
;; <https://docs.kernel.org/admin-guide/xfs.html>.  btrfs replays its tree
;; log "even read-only" unless given 'nologreplay', and mounts its top
;; level, subvolume 5, so that every subvolume shows (btrfs(5), btrfs-progs
;; 7.1).
(define (read-only-mount-options type)
  (match type
    ("ext4" "ro,noload")
    ("xfs" "ro,norecovery")
    ("btrfs" "ro,nologreplay,subvolid=5")
    (_ "ro")))

;; Options to mount a file system that is already mounted read-write
;; elsewhere: the new mount shares its superblock.
(define (shared-mount-options type)
  (match type
    ("btrfs" "subvolid=5")
    (_ "defaults")))

;; A line of /proc/self/mountinfo. See proc_pid_mountinfo(5):
;;   <https://man7.org/linux/man-pages/man5/proc_pid_mountinfo.5.html>
;;
;; ID and PARENT are mount identifiers.  ROOT is the
;; directory of the file system shown at MOUNTPOINT: "/" when the whole
;; file system shows or "/home" for a btrfs mount of, say, the subvolume home.
;; READ-WRITE? comes from the superblock options, which a second mount of
;; the same file system shares.
(define-record-type <mount-entry>
  (make-mount-entry id parent root mountpoint source read-write?)
  mount-entry?
  (id mount-entry-id)
  (parent mount-entry-parent)
  (root mount-entry-root)
  (mountpoint mount-entry-mountpoint)
  (source mount-entry-source)
  (read-write? mount-entry-read-write?))

(define (line->mount-entry line)
  (match (string-tokenize line char-set:graphic)
    ((id parent _ root mountpoint . rest)
     (match (member "-" rest)
       (("-" _ source super-options . _)
        (make-mount-entry id parent
                          (unescape-procfs-field root)
                          (unescape-procfs-field mountpoint)
                          (unescape-procfs-field source)
                          (and (member "rw" (string-split super-options #\,))
                               #t)))
       (_ #f)))
    (_ #f)))

;; Return the mounts of RUNTIME's machine.
(define (mount-table runtime)
  (match ((runtime-read-file runtime) "/proc/self/mountinfo")
    (#f '())
    (text (filter-map line->mount-entry (string-split text #\newline)))))

;; Return the mounts of TABLE whose source is DEVICE.  Both sides are
;; resolved, since layouts name devices by links and the kernel by their
;; names.
(define (device-mounts runtime table device)
  (define resolve (runtime-resolve-path runtime))
  (define target (resolve device))
  (filter (lambda (entry)
            (string=? target (resolve (mount-entry-source entry))))
          table))

;; Return #t when OTHER is mounted on ENTRY, directly or through other
;; mounts of TABLE.  The walk up the parents stops after as many steps
;; as TABLE has mounts, in case the table changed while it was read.
(define (mounted-on? table other entry)
  (define (parent-of mount)
    (find (lambda (candidate)
            (string=? (mount-entry-id candidate) (mount-entry-parent mount)))
          table))
  (define (climb mount steps)
    (and (> steps 0)
         (not (string=? (mount-entry-id mount) (mount-entry-parent mount)))
         (or (string=? (mount-entry-parent mount) (mount-entry-id entry))
             (match (parent-of mount)
               (#f #f)
               (parent (climb parent (- steps 1)))))))
  (climb other (length table)))

;; Return #t when FILE, an absolute file name, is DIRECTORY or lies below
;; it.
(define (file-under? file directory)
  (or (string=? file directory)
      (string-prefix? (if (string-suffix? "/" directory)
                          directory
                          (string-append directory "/"))
                      file)))

;; Return FILE, an absolute file name inside a file system, where the file
;; system is mounted at DIRECTORY.
(define (file-in-mount directory file)
  (match (list directory file)
    (("/" _) file)
    ((_ "/") directory)
    (_ (string-append directory file))))

(define (visible-mountpoint table mounts file)
 (define (visible? entry)
   (define shown (file-in-mount (mount-entry-mountpoint entry) file))
   (define (hides? other)
     (and (mounted-on? table other entry)
          (file-under? shown (mount-entry-mountpoint other))))
   (and (string=? "/" (mount-entry-root entry))
        (not (any hides? table))))

 (match (find visible? mounts)
   (#f #f)
   (entry (mount-entry-mountpoint entry))))

(define (call-with-observation-mount runtime device type file proc)
  "Give PROC a place to look inside the file system on DEVICE, and
return what PROC returns.

DEVICE is a block device holding a file system of TYPE, a string such
as @code{\"btrfs\"}.  FILE is the absolute file name, from the root of
that file system, of what PROC wants to see, such as @code{\"/@@home\"}.
PROC is called with one argument, DIRECTORY, where the root of the file
system is mounted, so that FILE is at @code{DIRECTORY/FILE}.  PROC must
only read below DIRECTORY.  It must return primitive data, such as
symbols, because it may run in a child process.

The directory is the first of:
@enumerate
@item an existing mount point of the root of the file system, unless
something mounted below it hides FILE;
@item when DEVICE is already mounted read-write somewhere, a new read-write
mount of it, in a private mount namespace that no other process sees,
because the kernel refuses a read-only mount of a file system already
mounted read-write;
@item otherwise, a new read-only mount of it.
@end enumerate
A new mount is undone once PROC returns.  Raise @code{&command-failed}
when the mount fails."
  ;; systemd-growfs resolves the mount point and works on it, never
  ;; mounting anything itself (src/partition/growfs.c, systemd v257).
  ;; disko mounts the top level of a btrfs device again, read-write, on a
  ;; temporary directory (lib/types/btrfs.nix).
  ;; The kernel refuses a read-only mount of a superblock mounted
  ;; read-write with EBUSY, in get_tree_bdev_flags (fs/super.c, Linux 6.12).
  (define table (mount-table runtime))
  (define mounts (device-mounts runtime table device))
  (match (visible-mountpoint table mounts file)
    (#f
     (if (any mount-entry-read-write? mounts)
         ((runtime-isolate runtime)
          (lambda ()
            (call-with-scratch-mount runtime device type proc
                                     #:options (shared-mount-options type))))
         (call-with-scratch-mount runtime device type proc
                                  #:options (read-only-mount-options
                                             type))))
    (directory (proc directory))))

;;;
;;; File systems and swap areas.
;;;

(define (signature-text fields)
  (match (assoc-ref fields "TYPE")
    (#f (match (assoc-ref fields "PTTYPE")
          (#f "an unknown signature")
          (table (format #f "a ~a partition table" table))))
    (type (format #f "a ~a signature" type))))

(define (bracket-with-pending-name context device run)
  (match (and (not (context-fresh? context device))
              (context-partition context device))
    ((disk number name)
     (values (lambda (runtime)
               ((runtime-commit-partition-table runtime)
                disk `((set-name ,number ,(pending-partition-name number))))
               (run runtime))
             (context-defer-rename context disk number name)))
    (_ (values run context))))

(define* (plan-content context runtime
                       #:key device what matches? make)
  "Plan the content of DEVICE, such as a file system or a swap area, and
return two values: the steps that make it, and CONTEXT updated by them.

WHAT is the name of the content in step summaries, such as @code{\"ext4\"}.
MAKE is a procedure taking a runtime that makes the content, such as by
running @command{mkfs.ext4}. The step erases the signatures on DEVICE
with @command{wipefs -a} before calling it.  MATCHES? is called with the
alist of fields @command{blkid -p} reports for DEVICE, and returns true
when they show the declared content.

The step returned depends on DEVICE:
@itemize
@item DEVICE already holds the declared content, as MATCHES? says: no
step.
@item An earlier step of this plan makes DEVICE, such as a new
partition: a @code{create} step.  DEVICE is not probed, as it may not
exist yet.
@item DEVICE looks empty: blkid finds no signature on it and its first
mebibyte is zeroes.  A @code{create} step.
@item DEVICE holds anything else: a @code{destroy} step, since making
the content erases what is there.  That covers other content, such as
changing filesystems, and data in which blkid finds no signature.
@end itemize

When DEVICE is a partition that existed before the plan, its step
first renames it to its pending name, see
@code{pending-partition-name}, and the last step of the plan renames it
back to its declared name.  A crash between the two leaves the pending
name on disk.  The next plan then counts the partition among those it
makes, as in the second case above, and makes its content again with a
@code{create} step instead of a @code{destroy} step.

Raise @code{&device-in-use} when an existing DEVICE needs a step but is
mounted or used as swap, and @code{&unreadable-device} when blkid can't
read it."
  (define (make-from-scratch runtime)
    ((runtime-exec runtime) "wipefs" "-a" device)
    (make runtime))
  (define (content-step kind summary)
    (when (device-in-use? runtime device)
      (raise-exception (device-in-use-error device summary)))
    (receive (run context*)
        (bracket-with-pending-name context device make-from-scratch)
      (values (list (step (kind kind)
                          (device device)
                          (summary summary)
                          (run run)))
              (context-mark-fresh context* device))))
  (if (context-fresh? context device)
      (values (list (step (kind 'create)
                          (device device)
                          (summary (format #f "make ~a on ~a" what device))
                          (run make-from-scratch)))
              context)
      (match (probe-signature runtime device)
        ('none
         (if (zeroed? runtime device)
             (content-step 'create (format #f "make ~a on ~a" what device))
             (content-step 'destroy
                           (format #f "make ~a on ~a, over data with no \
recognised signature" what device))))
        ('ambivalent
         (content-step 'destroy
                       (format #f "make ~a on ~a, over several signatures"
                               what device)))
        (fields
         (if (matches? fields)
             (values '() context)
             (content-step 'destroy
                           (format #f "make ~a on ~a, over ~a"
                                   what device (signature-text fields))))))))

;;;
;;; Planning and applying a layout.
;;;

;; Return the steps of NODE and the context after them.
(define (plan-node node context runtime)
  (match (storage-specs-ref (find-storage-for-record node) 'plan)
    (#f (values '() context))
    (plan (plan node context runtime))))

;; Return the steps renaming the partitions of CONTEXT to their declared names,
;; one commit per disk, after flushing what the plan wrote.
(define (rename-steps context)
  (define renames (reverse (plan-context-renames context)))
  (define disks (delete-duplicates (map first renames)))
  (map (lambda (disk)
         (define edits
           (filter-map (match-lambda
                         ((d number name)
                          (and (string=? d disk)
                               `(set-name ,number ,name))))
                       renames))
         (step (kind 'create)
               (device disk)
               (summary (format #f "name the new partitions of ~a" disk))
               (run (lambda (runtime)
                      ((runtime-exec runtime) "sync")
                      ((runtime-commit-partition-table runtime)
                       disk edits)))))
       disks))

(define (plan-layout layout runtime)
  "Visit the devices of LAYOUT through RUNTIME and return the list of
steps that make them match LAYOUT, in the order to apply them."
  (define (plan-nodes nodes steps context)
    (match nodes
      (() (append steps (rename-steps context)))
      ((node . rest)
       (receive (node-steps context*) (plan-node node context runtime)
         (plan-nodes rest (append steps node-steps) context*)))))
  (plan-nodes (topo-sort (collect-nodes layout)) '() (plan-context)))

(define* (apply-plan steps runtime #:key allow-destroy?)
  "Run STEPS through RUNTIME, stopping at the first command that fails.
Raise @code{&destructive-plan-refused} before running anything when STEPS
destroy data and ALLOW-DESTROY? is false."
  (define destructive (destructive-steps steps))
  (unless (or allow-destroy? (null? destructive))
    (raise-exception (destructive-plan-error destructive)))
  (define strict (strict-runtime runtime))
  (for-each (lambda (step) ((step-run step) strict)) steps))

(define* (display-plan steps #:optional (output (current-output-port)))
  "Print STEPS on OUTPUT, each with its kind, its summary and the commands
it runs, then how many steps of each kind there are."
  (define (count kind)
    (length (filter (lambda (step) (eq? kind (step-kind step))) steps)))
  (match steps
    (()
     (format output "Nothing to do: the devices match the layout.~%"))
    (_
     (for-each (lambda (step)
                 (format output "~a: ~a~%" (step-kind step) (step-summary step))
                 (for-each (lambda (command)
                             (format output "  $ ~a~%" (string-join command " ")))
                           (step-commands step)))
               steps)
     (format output "Plan: ~a to create, ~a to update, ~a to destroy.~%"
             (count 'create) (count 'update) (count 'destroy)))))
