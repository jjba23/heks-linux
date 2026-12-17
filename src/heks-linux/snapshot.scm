;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-snapshot}: the snapshots this machine keeps of itself, the cleanup
;; that stops them filling the disk, and the way back to one.
;;
;; A snapshot here is a BTRFS subvolume snapshot, and the layout the program
;; assumes is the one this tree installs on both of its targets: @code{@@} mounted
;; at /, @code{@@home} at /home and @code{@@snapshots} at @file{/.snapshots}.  The
;; three are subvolumes rather than directories for two reasons that belong
;; together: a snapshot of the system is then a snapshot without anybody's home
;; directory in it, and it is stored outside the subvolume it copies - a snapshot
;; kept inside the thing it snapshots is a snapshot a rollback takes with it.
;;
;; This is the riskiest program in the tree, and it was the last large script
;; left in a module: about 310 lines of shell whose verbs were `printf's and whose
;; policy lived in `head -n -KEEP' and in two `[ ... ]' tests.  One of its verbs
;; *restores* a subvolume, where a wrong implementation loses a home, and the only
;; test that could reach it was a harness that shadowed the shell commands.
;;
;; So the parts a machine is awkward to ask are pure functions here - which
;; snapshots a cleanup keeps, whether a restore may run at all, and the name a
;; snapshot gets - and each verb is an argument vector a case can read or a run
;; against stubs that record what they were handed.
;;
;; Nothing here replaces the subvolume a machine is running out of: that is a
;; rename of a subvolume in use, which the kernel refuses.  So @code{restore} is
;; written for the medium - it takes the top level of the filesystem as an
;; argument, refuses when that top level is the one this machine booted from, and
;; does the swap, the snapshot of what it replaces, and the cleanup of the
;; staging name in that order.
;;
;; The module is free of this tree's own libraries on purpose: a medium has
;; @command{guile} and the payload's modules, and the payload is where this one
;; lives.

;;; Code:

(define-module (heks-linux snapshot)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (snapshot-default-dir
            snapshot-default-keep
            snapshot-running-as-root?
            snapshot-message-port
            snapshot-name?
            snapshot-slug
            snapshot-name
            snapshot-keep-number
            snapshot-names
            snapshot-cleanup-plan
            snapshot-restore-refusal
            snapshot-create-argv
            snapshot-delete-argv
            snapshot-show-argv
            snapshot-writable-argv
            snapshot-create
            snapshot-list
            snapshot-delete
            snapshot-cleanup
            snapshot-restore
            snapshot-main))

;; The subvolume the installer mounts and every command writes into.  It is a
;; subvolume of its own rather than a directory in @code{@@} - see the commentary -
;; and the installer is what makes it one.  The renderer in
;; @code{(heks-linux snapshots)} reads these as the defaults of its own
;; parameters, so the schedule it writes and the program it calls cannot disagree.
(define snapshot-default-dir "/.snapshots")

;; How many daily snapshots are kept.  A fortnight is long enough to notice that
;; something broke a week ago and short enough that an idle machine's snapshots do
;; not grow without end; a snapshot is cheap, but a thousand of them are a disk
;; somebody has to clear by hand.
(define snapshot-default-keep 14)

;; Every verb belongs to the filesystem, so a snapshot taken as somebody who is
;; not root is one the kernel refuses after the cleanup has already run.  The
;; question is a parameter because a case plays a machine that is root: the
;; alternative is a suite nobody can run.
(define snapshot-running-as-root?
  (make-parameter (zero? (getuid))))

(define snapshot-message-port
  (make-parameter (current-output-port)))

;; ===========================================
;; Saying what happened
;; ===========================================

(define (snapshot-log template . arguments)
  "Write one line of what this program did, and return nothing.

It is not the collection's logger: that one arrives through
@code{(heks-linux prelude)} and @code{(scriba scriba)}, and this program runs from
the payload, where neither is installed."
  (apply format (snapshot-message-port)
         (string-append "[heks-snapshot] " template "~%")
         arguments))

(define (snapshot-die template . arguments)
  "Say why a verb refused, on standard error, and exit 1.

A refusal is the program's answer and not a crash: a name that is a path, a root
that is not the layout, and a restore asked for on the machine it would replace
all end here, before anything was written."
  (apply format (current-error-port)
         (string-append "[heks-snapshot] FAILED: " template "~%")
         arguments)
  (exit 1))

;; ===========================================
;; What a snapshot is called
;; ===========================================

(define (snapshot-word-character? character)
  "Return whether @var{character} may appear in a snapshot's name.

Letters and digits of the ASCII alphabet, which is what the shell's
@code{tr -c '[:alnum:]'} meant in the C locale it ran in.  A name is sorted and
deleted by, so it is kept to what every filesystem and every tool sorts the same
way."
  (or (char<=? #\a character #\z)
    (char<=? #\A character #\Z)
    (char<=? #\0 character #\9)))

(define (snapshot-slug description)
  "Return @var{description} reduced to what one directory name can hold.

Anything that is not a letter or a digit becomes a dash, runs of dashes become
one, and a leading or trailing dash goes: a space, a slash or a quote would
otherwise be a path or a word where a name is expected.

@example
(snapshot-slug \"before update\")
@result{} \"before-update\"
@end example"
  (let loop ((characters (string->list (or description "")))
             (kept '())
             (dash? #t))
    (cond
      [(null? characters)
       ;; `kept' is reversed, so its head is the last character written: a name
       ;; never ends in the dash that stood for the space before it.
       (list->string (reverse (if (and (pair? kept) (char=? (car kept) #\-))
                                (cdr kept)
                                kept)))]
      [(snapshot-word-character? (car characters))
       (loop (cdr characters) (cons (car characters) kept) #f)]
      [dash? (loop (cdr characters) kept #t)]
      [else (loop (cdr characters) (cons #\- kept) #t)])))

(define (snapshot-name description stamp)
  "Return the name a snapshot taken at @var{stamp} carries.

The time comes first because the names are sorted and the oldest are deleted
first, and the description follows it so a person reading @code{list} can tell a
daily snapshot from the one taken before an upgrade.

@example
(snapshot-name \"before update\" \"2026-01-02T030405\")
@result{} \"2026-01-02T030405-before-update\"
@end example"
  (let ((slug (snapshot-slug description)))
    (if (string-null? slug)
      stamp
      (format #f "~a-~a" stamp slug))))

(define (snapshot-name? name)
  "Return whether @var{name} is one snapshot's name, and not a path or an option.

A name arrives from a command line, so it is checked at the edge: a slash would
be a path somewhere else in the filesystem, a leading dash would be read as a flag
by the command it is handed to, and @code{.} and @code{..} are the two names a
directory has that must never be deleted.

@example
(snapshot-name? \"2026-01-02T030405-daily\")
@result{} #t
@end example"
  (and (string? name)
    (not (string-null? name))
    (not (string-prefix? "-" name))
    (not (string=? "." name))
    (not (string=? ".." name))
    (not (string-contains name "/"))))

(define (snapshot-keep-number text)
  "Return @var{text} as a round count, or @code{#f} when it is not one.

@example
(snapshot-keep-number \"3\")
@result{} 3
@end example"
  (and (string? text)
    (not (string-null? text))
    (string-every char-numeric? text)
    (string->number text)))

;; ===========================================
;; What there is
;; ===========================================

(define (snapshot-names directory)
  "Return the snapshots in @var{directory}, oldest first.

The names begin with the time they were taken, so the directory's own sort is the
order they were taken in - which is what makes the oldest the ones a cleanup
takes.

@example
(snapshot-names \"~a/.snapshots\")
@end example"
  (if (file-exists? directory)
    (catch #t
           (lambda ()
             (scandir directory
                      (lambda (name) (not (member name '("." ".."))))))
           (lambda arguments '()))
    '()))

(define (snapshot-cleanup-plan names keep)
  "Return which of @var{names} a cleanup keeps and which it deletes, given @var{keep}.

The answer is @code{(@var{delete} . @var{keep})}, both oldest first: the names
before the last @var{keep} are the ones nobody is going to roll back to.  A
machine that has fewer than @var{keep} deletes nothing, and @var{keep} itself is
checked by the caller - this is the policy, not the refusal.

@example
(snapshot-cleanup-plan '(\"c\" \"a\" \"b\" \"d\") 2)
@result{} ((\"a\" \"b\") \"c\" \"d\")
@end example"
  (let* ((sorted (sort (list-copy names) string<?))
         (excess (max 0 (- (length sorted) keep))))
    (cons (take sorted excess) (drop sorted excess))))

;; ===========================================
;; The way back
;; ===========================================

(define (snapshot-restore-refusal root running-root running-device top-device)
  "Return why @var{root} must not be replaced here, or @code{#f} when it may.

The rename a restore does is the one thing a machine cannot do to itself: the
kernel refuses to rename a subvolume that is in use.  The same path on another
device is another disk, which is exactly what a live medium restoring a machine's
root is - so the question is both where @file{/} sits inside its filesystem and
which device that filesystem is on.

@example
(snapshot-restore-refusal \"/mnt/@@\" \"/@@\" \"0:43\" \"0:43\")
@result{} \"this machine is running from /mnt/@@: run this from the medium\"
@end example"
  (and (string=? running-root "/@")
    (string=? running-device top-device)
    (format #f "this machine is running from ~a: run this from the medium" root)))

;; ===========================================
;; The commands
;; ===========================================

(define (snapshot-create-argv name directory)
  "Return the command that takes a read-only snapshot of / as @var{name}.

@example
(snapshot-create-argv \"2026-01-02T030405-daily\" \"/.snapshots\")
@result{} (\"btrfs\" \"subvolume\" \"snapshot\" \"-r\" \"/\" \".../2026-01-02T030405-daily\")
@end example"
  (list "btrfs" "subvolume" "snapshot" "-r" "/"
        (format #f "~a/~a" directory name)))

(define (snapshot-delete-argv path)
  "Return the command that deletes the subvolume at @var{path}.

@example
(snapshot-delete-argv \"/.snapshots/2026-01-02T030405-daily\")
@end example"
  (list "btrfs" "subvolume" "delete" path))

(define (snapshot-show-argv path)
  "Return the command that answers whether @var{path} is a subvolume.

It is the question a restore asks of the root it is about to move, before it
moves it."
  (list "btrfs" "subvolume" "show" path))

(define (snapshot-writable-argv path)
  "Return the command that clears the read-only property @var{path} carries.

A snapshot is read-only and a root cannot be, so the copy the restore makes is
made writable before anything boots from it."
  (list "btrfs" "property" "set" "-ts" path "ro" "false"))

;; ===========================================
;; Running one
;; ===========================================

(define (snapshot-require-snapshots directory)
  "Refuse to go on unless @var{directory} is the subvolume the layout mounted.

A directory that is not a mount is part of @code{@@} - the fstab line is missing,
or the mount failed - and a snapshot in there would be stored inside the thing it
copies, so a rollback would take it too."
  (unless (file-exists? directory)
    (snapshot-die "no ~a: this root is not the BTRFS layout - docs/snapshots.org"
                  directory))
  (unless (zero? (command-run (list "mountpoint" "-q" directory)))
    (snapshot-die "~a is not a mounted subvolume: check /etc/fstab, then mount it"
                  directory)))

(define (snapshot-clock)
  "Return the time a snapshot is named by, as @code{date} spells it."
  (or (command-output '("date" "+%Y-%m-%dT%H%M%S"))
    (snapshot-die "cannot read the clock: install coreutils")))

(define* (snapshot-create directory #:key (description "manual"))
  "Take one read-only snapshot of /, named by the time and @var{description}."
  (snapshot-require-snapshots directory)
  (let* ((name (snapshot-name description (snapshot-clock)))
         (argv (snapshot-create-argv name directory)))
    (unless (zero? (command-run argv))
      (snapshot-die "btrfs could not snapshot / into ~a/~a" directory name))
    (snapshot-log "created ~a/~a" directory name)))

(define (snapshot-list directory)
  "Print the snapshots in @var{directory}, oldest first, and return the count."
  (snapshot-require-snapshots directory)
  (let ((port (snapshot-message-port))
        (names (snapshot-names directory)))
    (for-each (lambda (name) (format port "~a~%" name)) names)
    (length names)))

(define (snapshot-delete directory names)
  "Delete the snapshots named @var{names}, and nothing else.

A name that is not there stops the run before the rest are deleted: half a delete
is a state nobody asked for, and @code{heks-snapshot list} is one command away."
  (when (null? names)
    (snapshot-die
     "delete takes the name of a snapshot: heks-snapshot list shows them"))
  (snapshot-require-snapshots directory)
  (for-each (lambda (name)
              (unless (snapshot-name? name)
                (snapshot-die "not a snapshot name: '~a'" name))
              (let ((path (format #f "~a/~a" directory name)))
                (unless (file-exists? path)
                  (snapshot-die
                   "no snapshot named ~a in ~a: heks-snapshot list shows them"
                   name directory))
                (unless (zero? (command-run (snapshot-delete-argv path)))
                  (snapshot-die "btrfs could not delete ~a" path))
                (snapshot-log "deleted ~a" path)))
            names))

(define* (snapshot-cleanup directory #:key (keep snapshot-default-keep)
                           (argument #f))
  "Delete the oldest snapshots in @var{directory}, keeping the newest.

@var{keep} is the count the renderer configured, and @var{argument} is the one a
person typed, which wins when it is a number.  Keeping nothing is refused: a
cleanup that deleted the newest snapshot leaves nothing to roll back to."
  (let ((wanted (if argument
                  (or (snapshot-keep-number argument)
                    (snapshot-die
                     "cleanup takes a number - how many to keep - not '~a'"
                     argument))
                  keep)))
    (unless (and (number? wanted) (>= wanted 1))
      (snapshot-die
       "keep at least one snapshot: deleting the newest leaves nothing to roll back to"))
    (snapshot-require-snapshots directory)
    (let* ((plan (snapshot-cleanup-plan (snapshot-names directory) wanted))
           (deleted (first plan))
           (kept (cdr plan)))
      (for-each (lambda (name)
                  (let ((path (format #f "~a/~a" directory name)))
                    (unless (zero? (command-run (snapshot-delete-argv path)))
                      (snapshot-die "btrfs could not delete ~a" path))))
                deleted)
      (snapshot-log "kept the newest ~a, deleted ~a of ~a"
                    wanted (length deleted) (+ (length deleted) (length kept))))))

(define* (snapshot-restore-steps name top #:key (stamp (snapshot-clock)))
  "Return what restoring @var{name} at @var{top} would do, as argument vectors.

The steps are the ones @code{snapshot-restore} runs, in the order it runs them,
and the move is written @code{(rename ROOT KEPT)} because no program is asked
for it: the directory itself is renamed, and the vector is what a plan prints so
a person reads every step that touches the root before one of them runs."
  (let* ((top (string-trim-right top #\/))
         (root (format #f "~a/@" top))
         (snapshot (format #f "~a/@snapshots/~a" top name))
         (before (format #f "~a/@snapshots/~a-before-restore" top stamp))
         (kept (format #f "~a/@restore-~a" top stamp)))
    (list (snapshot-show-argv root)
          (list "btrfs" "subvolume" "snapshot" "-r" root before)
          (list "rename" root kept)
          (list "btrfs" "subvolume" "snapshot" snapshot root)
          (snapshot-writable-argv root)
          (snapshot-delete-argv kept))))

(define (snapshot-print-restore-plan name top)
  "Print what restoring @var{name} at @var{top} would run, and run nothing.

Each step is one line, written the way a person types it, so the plan is a
thing to read and to compare with the snapshot list before it is acted on."
  (format #t "heks-snapshot: restore ~a from ~a~%" name top)
  (for-each (lambda (step)
              (format #t "  ~a~%" (string-join step " ")))
            (snapshot-restore-steps name top)))

(define* (snapshot-restore name top #:key (stamp (snapshot-clock)))
  "Make the snapshot @var{name} the root subvolume of the filesystem at @var{top}.

@var{top} is the top level of the filesystem - what @code{mount -o subvolid=5}
gives a live medium - because the subvolume being replaced is the one a running
machine cannot rename.  The system that is there now is kept as a read-only
snapshot beside the others, so a second restore is how this one is undone."
  (let* ((top (string-trim-right top #\/))
         (root (format #f "~a/@" top))
         (snapshot (format #f "~a/@snapshots/~a" top name))
         (before (format #f "~a/@snapshots/~a-before-restore" top stamp))
         (kept (format #f "~a/@restore-~a" top stamp))
         (steps (snapshot-restore-steps name top #:stamp stamp))
         (show (first steps))
         (keep (second steps))
         (move (third steps))
         (make (fourth steps))
         (writable (fifth steps))
         (drop (sixth steps)))
    (unless (file-exists? snapshot)
      (snapshot-die "no snapshot named ~a under ~a/@snapshots" name top))
    (unless (command-on-path? "findmnt")
      (snapshot-die
       "restore reads findmnt to see which subvolume / is: install util-linux"))
    (let ((refusal (snapshot-restore-refusal
                    root
                    (or (command-output (list "findmnt" "-no" "FSROOT" "/")) "")
                    (or (command-output (list "findmnt" "-no" "MAJ:MIN" "/")) "")
                    (or (command-output (list "findmnt" "-no" "MAJ:MIN" top)) ""))))
      (when refusal (snapshot-die "~a" refusal)))
    (unless (zero? (command-run show))
      (snapshot-die "~a is not a subvolume: ~a is the top level, not a directory in it"
                    root top))
    (unless (zero? (command-run keep))
      (snapshot-die "could not keep ~a: nothing was changed" root))
    (catch #t
           (lambda () (rename-file (second move) (third move)))
           (lambda arguments
             (snapshot-die "could not move ~a aside: nothing was changed" root)))
    (unless (zero? (command-run make))
      (snapshot-die "could not make ~a from ~a: the system is in ~a"
                    root name kept))
    (unless (zero? (command-run writable))
      (snapshot-die
       "~a is still read-only: it is a copy of ~a and ~a holds the system that was there"
       root name kept))
    ;; A snapshot is read-only and a root cannot be, so the new root is a
    ;; writable copy; and the old root is a snapshot of its own now, which makes
    ;; the name it was moved to a second name for the same data.
    (unless (zero? (command-run drop))
      (snapshot-die
       "~a is the root again, and ~a still holds the system that was there"
       root kept))
    (snapshot-log "restored ~a into ~a" name root)
    (snapshot-log "the system that was there is ~a" before)
    (snapshot-log "restore that name to undo this one")
    (snapshot-log "unmount the top level, and reboot")))

;; ===========================================
;; What a person types
;; ===========================================

(define* (snapshot-usage #:key (directory snapshot-default-dir)
                         (keep snapshot-default-keep))
  "Print what the program takes, and exit 2 because it was asked nothing."
  (format (current-error-port)
          "usage: heks-snapshot create [DESCRIPTION]
       heks-snapshot list
       heks-snapshot delete NAME...
       heks-snapshot cleanup [KEEP]
       heks-snapshot restore NAME --top=MOUNT [--plan]

create      one read-only snapshot of /, named by the time it was taken and by
            DESCRIPTION - the daily service calls it with 'daily'
list        the snapshots there, oldest first
delete      delete the snapshots named, and nothing else
cleanup     delete the oldest, keeping the newest KEEP (~a by default)
restore     make the snapshot NAME the root subvolume again.  MOUNT is the top
            level of the filesystem (mount -o subvolid=5 DEV MOUNT), and this
            runs from a live system: a machine cannot replace the root it is
            running from.  --plan prints the steps and runs none of them

The snapshots are the subvolume mounted at ~a.
"
          keep directory)
  (exit 2))

(define (snapshot-restore-arguments arguments)
  "Return @code{(@var{name} @var{top} @var{plan?})} from a restore's arguments.

An argument that begins with a dash is refused rather than guessed at, and one
snapshot is restored at a time: a restore is a rename, and two renames of the same
root is not a thing a person meant to ask for.  @code{--plan} is the one flag
there is: the steps are printed and none of them runs."
  (let loop ((rest arguments) (name #f) (top #f) (plan? #f))
    (cond
      [(null? rest)
       (unless name
         (snapshot-die
          "restore needs the name of a snapshot: heks-snapshot list shows them"))
       (unless top
         (snapshot-die "restore needs --top=MOUNT - the top level of the filesystem"))
       (list name top plan?)]
      [(string-prefix? "--top=" (car rest))
       (loop (cdr rest) name (substring (car rest) (string-length "--top="))
             plan?)]
      [(string=? "--plan" (car rest))
       (loop (cdr rest) name top #t)]
      [(string-prefix? "-" (car rest))
       (snapshot-die "restore does not take '~a'" (car rest))]
      [name (snapshot-die "restore takes one snapshot at a time")]
      [(not (snapshot-name? (car rest)))
       (snapshot-die "not a snapshot name: '~a'" (car rest))]
      [else (loop (cdr rest) (car rest) top plan?)])))

(define* (snapshot-main args #:key (dir snapshot-default-dir)
                        (keep snapshot-default-keep))
  "Answer the verb @var{args} names, and exit with a status a caller can read.

@var{args} is @code{(command-line)}.  @var{dir} is the subvolume the snapshots
live in and @var{keep} is how many a cleanup keeps; both are rendered into the
launcher, because a machine that moved the subvolume or changed the count has said
so in one place and this program cannot read that place."
  (let ((command (and (pair? (cdr args)) (cadr args)))
        (rest (if (pair? (cdr args)) (cddr args) '())))
    (unless (snapshot-running-as-root?)
      (snapshot-die "snapshots belong to root: run this with sudo"))
    (cond
      [(not command) (snapshot-usage #:directory dir #:keep keep)]
      [(string=? command "create")
       (snapshot-create dir #:description (if (pair? rest) (first rest) "manual"))]
      [(string=? command "list") (snapshot-list dir)]
      [(string=? command "delete") (snapshot-delete dir rest)]
      [(string=? command "cleanup")
       (snapshot-cleanup dir #:keep keep #:argument (and (pair? rest) (first rest)))]
      [(string=? command "restore")
       (let ((arguments (snapshot-restore-arguments rest)))
         (if (third arguments)
           (snapshot-print-restore-plan (first arguments) (second arguments))
           (snapshot-restore (first arguments) (second arguments))))]
      [else (snapshot-usage #:directory dir #:keep keep)])
    (exit 0)))

;;; snapshot.scm ends here
