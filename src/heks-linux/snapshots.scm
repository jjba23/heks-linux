;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The snapshots a machine keeps of itself: which ones there are, one more by
;; hand, one fewer, and the way back to one.
;;
;; A snapshot here is a BTRFS subvolume snapshot, and the layout the program
;; assumes is the one this tree installs on both of its targets: @code{@@}
;; mounted at /, @code{@@home} at /home and @code{@@snapshots} at /.snapshots.
;; The three are subvolumes rather than directories for two reasons that belong
;; together: a snapshot of the system is then a snapshot without anybody's home
;; directory in it, and it is stored outside the subvolume it copies - a snapshot
;; kept inside the thing it snapshots is a snapshot a rollback takes with it.
;;
;; What differs between the two targets is the schedule, not the program.  Void
;; runs runit, which has no cron: the schedule there is a service that runs in the
;; foreground and sleeps between snapshots, and runsv restarts it if it dies.
;; Debian runs systemd, where the schedule is a oneshot service and a timer that
;; asks for it - and a timer catches up on a day the machine was off, which the
;; sleep cannot.  `snapshot-schedule` is the one place that decides, so the
;; program a person types and the commands `maak gc-snapshots' runs are the same
;; on both.
;;
;; Nothing here replaces a root subvolume from the machine that is running out of
;; it: that is a rename of a subvolume in use, which the kernel refuses.  So
;; `restore` is written for the medium - it takes the top level of the filesystem
;; as an argument, refuses when that top level is the one this machine booted
;; from, and does the swap, the snapshot of what it replaces, and the cleanup of
;; the staging name in one command.
;;
;;; Code:

(define-module (heks-linux snapshots)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux services)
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

;; The subvolume the installer mounts and every command writes into.  It is a
;; subvolume of its own rather than a directory in @code{@@} - see the
;; commentary - and the installer is what makes it one.
(define snapshot-dir
  (make-parameter "/.snapshots"))

;; How many daily snapshots are kept.  A fortnight is long enough to notice that
;; something broke a week ago and short enough that an idle machine's snapshots
;; do not grow without end; a snapshot is cheap, but a thousand of them are a
;; disk somebody has to clear by hand.
(define snapshot-keep
  (make-parameter 14))

;; Where the program goes.  The services below name it by this path, so a
;; machine that moved it is a machine whose schedule has to move too.
(define snapshot-program-dir
  (make-parameter "/usr/local/bin"))

;; ===========================================
;; The program
;; ===========================================

(define (snapshot-script)
  "Return @code{heks-snapshot}: the snapshots, the way back, and the cleanup.

Five commands and no daemon: @code{create} takes a read-only snapshot of the
root subvolume, @code{list} shows what is there, @code{delete} throws the named
ones away, @code{cleanup} deletes the oldest and keeps the newest few, and
@code{restore} makes one of them the root again.  The schedule beside it is what
calls the first and the fourth once a day; a machine whose schedule is off - or a
person who wants a snapshot before an upgrade - runs the same two by hand."
  (format #f "#!/bin/bash
# ====== Heks-Linux snapshots ======
#
# auto-generated file, DO NOT EDIT!
#
# A snapshot of the root subvolume, the cleanup that keeps them from filling the
# disk, and the way back to one.  The root is `@`, so a snapshot of it is the
# system as it was, without anybody's home directory: `@home` is a subvolume of
# its own and is not part of it.  The snapshots live in `@snapshots`, mounted at
# `~a`, which is outside the subvolume being snapshotted - a snapshot stored
# inside the thing it copies is a snapshot a rollback takes with it.
#
# `restore` is the one command that runs somewhere else: replacing `@` is a
# rename of the subvolume the machine is running from, and the kernel will not
# rename one that is in use.  That is what the medium is for.

set -euo pipefail

snapshots=~a
keep=~a

log() { printf '[heks-snapshot] %s\\n' \"$*\"; }
die() {
    log \"FAILED: $*\" >&2
    exit 1
}

usage() {
    cat >&2 <<'HEKS_USAGE'
usage: heks-snapshot create [DESCRIPTION]
       heks-snapshot list
       heks-snapshot delete NAME...
       heks-snapshot cleanup [KEEP]
       heks-snapshot restore NAME --top=MOUNT

create      one read-only snapshot of /, named by the time it was taken and by
            DESCRIPTION - the daily service calls it with 'daily'
list        the snapshots there, oldest first
delete      delete the snapshots named, and nothing else
cleanup     delete the oldest, keeping the newest KEEP (~a by default)
restore     make the snapshot NAME the root subvolume again.  MOUNT is the top
            level of the filesystem (mount -o subvolid=5 DEV MOUNT), and this
            runs from a live system: a machine cannot replace the root it is
            running from
HEKS_USAGE
    exit 2
}

# Every command that reads or writes a snapshot works inside the subvolume the
# installer mounted at ~a.  A directory that is not a mount is part of @ - the
# fstab line is missing, or the mount failed - and a snapshot in there would be
# inside the thing it copies.
require_snapshots() {
    [ -d \"$snapshots\" ] \\
        || die \"no $snapshots: this root is not the BTRFS layout - docs/snapshots.org\"
    mountpoint -q \"$snapshots\" \\
        || die \"$snapshots is not a mounted subvolume: check /etc/fstab, then mount it\"
}

# A name read from the command line is one path component and not an option: a
# slash would be a path somewhere else in the filesystem, and a leading dash
# would be read as a flag by the command it is handed to.
check_name() {
    case \"$1\" in
        ''|-*|.|..|*/*) die \"not a snapshot name: '$1'\" ;;
    esac
}

# create [DESCRIPTION]: one read-only snapshot, named by the time it was taken.
create() {
    local description=\"${1:-manual}\" stamp name
    require_snapshots
    stamp=\"$(date +%Y-%m-%dT%H%M%S)\"
    # The description becomes part of a name that is sorted and deleted by, so
    # it is reduced to what a directory name can hold: anything else - a slash, a
    # space, a quote - would be a path or a word where one is expected.
    description=\"$(printf '%s' \"$description\" \\
        | tr -c '[:alnum:]' '-' | sed 's/--*/-/g; s/^-//; s/-$//')\"
    name=\"$stamp${description:+-$description}\"
    btrfs subvolume snapshot -r / \"$snapshots/$name\"
    log \"created $snapshots/$name\"
}

# list: what is there, oldest first, which is how the names sort.
list() {
    require_snapshots
    ls -1 \"$snapshots\"
}

# delete NAME...: the snapshots named, and nothing else.
delete() {
    [ \"$#\" -gt 0 ] \\
        || die 'delete takes the name of a snapshot: heks-snapshot list shows them'
    local name
    require_snapshots
    for name in \"$@\"; do
        check_name \"$name\"
        [ -d \"$snapshots/$name\" ] \\
            || die \"no snapshot named $name in $snapshots: heks-snapshot list shows them\"
        btrfs subvolume delete \"$snapshots/$name\"
        log \"deleted $snapshots/$name\"
    done
}

# cleanup [KEEP]: delete the oldest, keep the newest KEEP.
cleanup() {
    local wanted=\"${1:-$keep}\" total deleted=0 snapshot
    case \"$wanted\" in
        ''|*[!0-9]*) die \"cleanup takes a number - how many to keep - not '$wanted'\" ;;
    esac
    [ \"$wanted\" -ge 1 ] \\
        || die 'keep at least one snapshot: deleting the newest leaves nothing to roll back to'
    require_snapshots
    total=\"$(ls -1 \"$snapshots\" | wc -l)\"
    # The names begin with the time they were taken, so the oldest are the first
    # lines and `head -n -KEEP' is everything but the newest KEEP.
    for snapshot in $(ls -1 \"$snapshots\" | head -n \"-$wanted\"); do
        btrfs subvolume delete \"$snapshots/$snapshot\"
        deleted=$((deleted + 1))
    done
    log \"kept the newest $wanted, deleted $deleted of $total\"
}

# restore NAME --top=MOUNT: the snapshot becomes @ again.
restore() {
    local name='' top='' argument stamp kept root snapshot
    local running_root running_device top_device
    for argument in \"$@\"; do
        case \"$argument\" in
            --top=*) top=\"${argument#--top=}\" ;;
            -*) die \"restore does not take '$argument'\" ;;
            *)
                [ -z \"$name\" ] || die 'restore takes one snapshot at a time'
                name=\"$argument\"
                ;;
        esac
    done
    [ -n \"$name\" ] \\
        || die 'restore needs the name of a snapshot: heks-snapshot list shows them'
    [ -n \"$top\" ] \\
        || die 'restore needs --top=MOUNT - the top level of the filesystem'
    check_name \"$name\"
    top=\"${top%/}\"
    root=\"$top/@\"
    snapshot=\"$top/@snapshots/$name\"
    [ -d \"$snapshot\" ] \\
        || die \"no snapshot named $name under $top/@snapshots\"
    command -v findmnt >/dev/null 2>&1 \\
        || die 'restore reads findmnt to see which subvolume / is: install util-linux'
    # The rename below is the one thing a machine cannot do to itself.  The same
    # path on another device is another disk, which is exactly what a live medium
    # restoring a machine's root is.
    running_root=\"$(findmnt -no FSROOT / 2>/dev/null)\"
    running_device=\"$(findmnt -no MAJ:MIN / 2>/dev/null)\"
    top_device=\"$(findmnt -no MAJ:MIN \"$top\" 2>/dev/null)\"
    if [ \"$running_root\" = /@ ] && [ \"$running_device\" = \"$top_device\" ]; then
        die \"this machine is running from $root: run this from the medium\"
    fi
    btrfs subvolume show \"$root\" >/dev/null 2>&1 \\
        || die \"$root is not a subvolume: $top is the top level, not a directory in it\"
    stamp=\"$(date +%Y-%m-%dT%H%M%S)\"
    kept=\"$top/@restore-$stamp\"
    # The system that is there now is kept as a read-only snapshot beside the
    # others, so the cleanup bounds it and a second restore is how this one is
    # undone.
    btrfs subvolume snapshot -r \"$root\" \"$top/@snapshots/$stamp-before-restore\"
    mv \"$root\" \"$kept\" \\
        || die \"could not move $root aside: nothing was changed\"
    btrfs subvolume snapshot \"$snapshot\" \"$root\" \\
        || die \"could not make $root from $name: the system is in $kept\"
    btrfs property set -ts \"$root\" ro false
    # A snapshot is read-only and a root cannot be, so the new root is a
    # writable copy; and the old root is a snapshot of its own now, which makes
    # the name it was moved to a second name for the same data.
    btrfs subvolume delete \"$kept\"
    log \"restored $name into $root\"
    log \"the system that was there is $top/@snapshots/$stamp-before-restore\"
    log 'restore that name to undo this one'
    log 'unmount the top level, and reboot'
}

[ \"$(id -un)\" = root ] || die 'snapshots belong to root: run this with sudo'

command=\"${1:-}\"
if [ \"$#\" -gt 0 ]; then
    shift
fi
case \"$command\" in
    create) create \"$@\" ;;
    list) list ;;
    delete) delete \"$@\" ;;
    cleanup) cleanup \"$@\" ;;
    restore) restore \"$@\" ;;
    *) usage ;;
esac
"
          (snapshot-dir) (snapshot-dir) (snapshot-keep) (snapshot-keep)
          (snapshot-dir)))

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
written because it happened to be there is a snapshot inside @."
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
