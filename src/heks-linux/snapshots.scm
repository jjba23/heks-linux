;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The schedule of the snapshots a machine keeps of itself, and the tree that
;; installs it.
;;
;; The program itself is @code{(heks-linux snapshot)}: the verbs, the policy a
;; cleanup keeps to, and the way back to one.  What is here is the half a schedule
;; needs - the files that take the daily snapshot on either init system - and the
;; render that writes them beside the launcher for that program.
;;
;; What differs between the two targets is the schedule, not the program.  Void
;; runs runit, which has no cron: the schedule there is a service that runs in the
;; foreground and sleeps between snapshots, and runsv restarts it if it dies.
;; Debian runs systemd, where the schedule is a oneshot service and a timer that
;; asks for it - and a timer catches up on a day the machine was off, which the
;; sleep cannot.  `snapshot-schedule` is the one place that decides, so the
;; program a person types and the commands `maak gc-snapshots' runs are the same
;; on both.

;;; Code:

(define-module (heks-linux snapshots)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux services)
  #:use-module (heks-linux snapshot)
  #:export (snapshot-filename
            snapshot-dir
            snapshot-keep
            snapshot-program-dir
            snapshot-script
            snapshot-runit-service
            snapshot-systemd-service
            snapshot-systemd-timer
            snapshot-schedule
            snapshot-enable-link
            render-snapshots))

;; ===========================================
;; What it is called, and where it writes
;; ===========================================

(define snapshot-filename
  (make-parameter "heks-snapshot"))

;; The subvolume the installer mounts and every command writes into, and how many
;; snapshots a cleanup keeps.  Both are `(heks-linux snapshot)`'s defaults: the
;; program is told them by its launcher and the schedule below spells them into
;; the units, so a machine that moved either cannot end up with a program and a
;; schedule that disagree.
(define snapshot-dir
  (make-parameter snapshot-default-dir))

(define snapshot-keep
  (make-parameter snapshot-default-keep))

;; Where the program goes.  The services below name it by this path, so a
;; machine that moved it is a machine whose schedule has to move too.
(define snapshot-program-dir
  (make-parameter "/usr/local/bin"))

;; ===========================================
;; The program
;; ===========================================

(define (snapshot-script)
  "Return @code{heks-snapshot}: the launcher of the program that takes snapshots.

The program is @code{(heks-linux snapshot)}'s - five verbs, the keep-N policy as a
function, and the restore refusal as another - and this is the file a machine runs.
The subvolume and the count travel in the launcher expression, because the program
that runs on the machine cannot read this module's settings.

A machine installed from a medium has the payload this launcher looks in first; a
machine whose layout was made by hand has the checkout @code{maak
install-snapshots} ran from, which is the second place it looks."
  (machine-launcher (snapshot-filename) "heks-linux snapshot"
                    #:form (format #f
                                   "(snapshot-main (command-line) #:dir ~s #:keep ~a)"
                                   (snapshot-dir)
                                   (snapshot-keep))))

;; ===========================================
;; The schedule, on either init system
;; ===========================================

(define (snapshot-runit-service)
  "Return the runit service that takes the daily snapshot and cleans up after it.

runit has no cron, so the schedule is a service that runs in the foreground and
sleeps between snapshots - runsv restarts it if it ever dies.  The first snapshot
is taken as soon as the machine starts, which is what makes the state a fresh
install booted into one a rollback can return to, and the cleanup runs straight
after it, so a machine that is never looked at still keeps only the newest ones."
  (format #f "#!/bin/sh
# ====== Heks-Linux snapshots, once a day ======
#
# auto-generated file, DO NOT EDIT!

exec 2>&1

while :; do
    ~a/~a create daily || echo '~a: the daily snapshot failed'
    ~a/~a cleanup || echo '~a: the cleanup failed'
    sleep 86400
done
"
          (snapshot-program-dir) (snapshot-filename) (snapshot-filename)
          (snapshot-program-dir) (snapshot-filename) (snapshot-filename)))

(define (snapshot-systemd-service)
  "Return the systemd unit that takes one snapshot and cleans up after it.

A oneshot rather than a loop: the timer is what decides when, and a unit that
ended between two runs is one whose failures systemd can report.  Two
@code{ExecStart} lines rather than a script, because systemd already runs the
commands in order and stops at the first that fails.

@code{RequiresMountsFor} is what the runit service spells as
@command{mountpoint}: @file{/.snapshots} is a mount of its own, and a snapshot
written because it happened to be there is a snapshot inside @code{@@}."
  (format #f "[Unit]
Description=Heks GNU/Linux: a snapshot of the root subvolume
RequiresMountsFor=~a

[Service]
Type=oneshot
ExecStart=~a/~a create daily
ExecStart=~a/~a cleanup
"
          (snapshot-dir)
          (snapshot-program-dir) (snapshot-filename)
          (snapshot-program-dir) (snapshot-filename)))

(define (snapshot-systemd-timer)
  "Return the systemd timer that asks for the daily snapshot.

@code{OnBootSec} takes the first one shortly after the machine starts - a fresh
install booted into a snapshot is a state a rollback can return to - and
@code{OnUnitActiveSec} counts the day from the last run rather than from
midnight, so a laptop that is asleep at three in the morning still gets one.
@code{Persistent} is the part the runit loop cannot do: a day the machine was off
is caught up on the next boot."
  (format #f "[Unit]
Description=Heks GNU/Linux: a snapshot of the root subvolume, once a day

[Timer]
OnBootSec=5min
OnUnitActiveSec=1d
Persistent=true

[Install]
WantedBy=timers.target
"))

(define (snapshot-schedule)
  "Return the files that take the daily snapshot here, as @code{(PATH . CONTENTS)}.

One question, two answers: runit runs the loop service and its log service,
systemd runs the oneshot unit and the timer that asks for it.  The paths are
where each manager reads them, so the caller installs the list as it stands."
  (case (init-system)
    [(runit)
     (list (cons (format #f "/etc/sv/~a/run" (snapshot-filename))
                 (snapshot-runit-service))
           (cons (format #f "/etc/sv/~a/log/run" (snapshot-filename))
                 (log-service (snapshot-filename))))]
    [(systemd)
     (list (cons (format #f "/etc/systemd/system/~a.service"
                         (snapshot-filename))
                 (snapshot-systemd-service))
           (cons (format #f "/etc/systemd/system/~a.timer"
                         (snapshot-filename))
                 (snapshot-systemd-timer)))]
    [else
      (error "snapshot-schedule: unknown init system:" (init-system))]))

(define (snapshot-enable-link)
  "Return the symlink that starts the schedule at boot, as @code{(PATH . TARGET)}.

Both managers enable something by pointing at it, and both are written here
rather than run: a link is data, and a task that installed a schedule by asking
the manager to enable it would need a command the manager may not have yet.
Under runit the link is into the supervisor's set, which is where
@code{service-enable-command} puts every service of this tree; under systemd it
is the @code{wants} directory of the target that starts timers, which is exactly
what @command{systemctl enable} writes."
  (case (init-system)
    [(runit)
     (cons (format #f "/etc/runit/runsvdir/default/~a" (snapshot-filename))
           (format #f "/etc/sv/~a" (snapshot-filename)))]
    [(systemd)
     (cons (format #f "/etc/systemd/system/timers.target.wants/~a.timer"
                   (snapshot-filename))
           (format #f "/etc/systemd/system/~a.timer" (snapshot-filename)))]
    [else
      (error "snapshot-enable-link: unknown init system:" (init-system))]))

;; ===========================================
;; Installing it on a machine the medium did not build
;; ===========================================

(define (snapshot-program? contents)
  "Return whether @var{contents}, one file of the schedule, is a program.

The runit schedule is two shell scripts and the systemd one is two unit files,
and the two managers read different modes: a unit file marked executable is a
unit file systemd warns about.  A file that starts with its @code{#!} line is
what a shell runs; everything else is data."
  (string-prefix? "#!" contents))

(define* (render-snapshots #:key (dir "dist/snapshots"))
  "Render the program and the schedule for this machine into @var{dir}.

What is written is the tree that goes onto the machine, at the paths the machine
reads: @file{bin/heks-snapshot} is the program, and @file{etc/} holds the files
of @code{snapshot-schedule} and the link of @code{snapshot-enable-link}.  The
task that installs it copies the two subtrees where they belong, so this is a
render like every other one here - nothing needs root, and what would be
installed can be read first.

A render that is wrong is a machine whose snapshots stop, so the tree is emptied
before it is written: a schedule this tree stops rendering is a file the next
install would otherwise carry."
  (remove-directory-tree! dir)
  (ensure-directory-tree! dir)
  (install-config-file! #:name (snapshot-filename)
                        #:dir (format #f "~a/bin" dir)
                        #:contents (snapshot-script)
                        #:perms #o755)
  (for-each (lambda (entry)
              (install-config-file!
               #:name (basename (car entry))
               #:dir (format #f "~a~a" dir (dirname (car entry)))
               #:contents (cdr entry)
               #:perms (if (snapshot-program? (cdr entry)) #o755 #o644)))
            (snapshot-schedule))
  (let* ((link (snapshot-enable-link))
         (path (format #f "~a~a" dir (car link))))
    (unless (dry-run?)
      (ensure-directory-tree! (dirname path))
      (catch 'system-error
             (lambda () (delete-file path))
             (lambda arguments #f))
      (symlink (cdr link) path))))

;;; snapshots.scm ends here
