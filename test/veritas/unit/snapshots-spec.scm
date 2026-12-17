;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux snapshots).
;;
;; The program is a bash script, so most of these cases run it: every verb is
;; executed against a fake `btrfs' that writes its own arguments down, a
;; `mountpoint' that says yes and an `id' that says root.  What is asserted is
;; what a machine would have done - which subvolume was snapshotted, which was
;; deleted, and in which order - rather than what the text of the script looks
;; like.
;;
;; The restore cases are the ones worth having.  Making a snapshot the root again
;; is a rename of the subvolume the machine is running from, which the kernel
;; refuses, so the program has to refuse first: one that renamed @ while the
;; machine was running out of it and then failed to make the new one is a machine
;; that does not boot.
;;
;; The rest is the schedule: a loop service under runit and a oneshot service
;; with a timer under systemd, because the two distributions this tree installs
;; on do not have the same thing to write.

;;; Code:

(define-module (veritas unit snapshots-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux snapshot)
  #:use-module (heks-linux snapshots)
  #:use-module (heks-linux services)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; -------------------------------------------
;; A machine to take snapshots on
;; -------------------------------------------

(define machine-counter 0)

(define (make-directory path)
  "Create @var{path} and its parents when they are not there already."
  (unless (file-exists? path)
    (make-directory (dirname path))
    (catch 'system-error (lambda () (mkdir path #o700)) (lambda (key . args) #f))))

(define (write-executable path contents)
  "Write @var{contents} to @var{path} and make it executable."
  (make-directory (dirname path))
  (call-with-output-file path (lambda (port) (display contents port)))
  (chmod path #o755))

(define (fake-command name body)
  "Return a shell script that records a call to @var{name}, then runs @var{body}.

The record is one line of @code{$HEKS_FAKE_LOG}, so a case reads back the
commands the program ran, in the order it ran them.  Every argument is written
as it arrived, so a name with a space in it stays one argument in the record."
  (format #f "#!/bin/sh
printf '~a %s\\n' \"$*\" >> \"$HEKS_FAKE_LOG\"
~a
" name body))

(define (btrfs-fake)
  "Return a @command{btrfs} that does what the program asks, on plain directories.

A subvolume is a directory here: what a case asserts is which subvolume the
program asked to snapshot or delete, and making the directory is what lets it ask
the next question - a cleanup that deletes nothing is a cleanup a case cannot
see.  @code{subvolume show} answers that the path is a subvolume, which is the
question @code{restore} asks of the root it is about to move."
  (fake-command
   "btrfs"
   "case \"$1 $2\" in
    'subvolume delete') rm -rf \"$3\" ;;
    'subvolume snapshot')
        if [ \"$3\" = -r ]; then
            mkdir -p \"$5\"
        else
            mkdir -p \"$4\"
        fi
        ;;
esac
exit 0"))

(define (findmnt-fake)
  "Return a @command{findmnt} that answers the two questions a restore asks.

@code{FSROOT} is where inside the filesystem @file{/} is - @file{/} on a live
medium, @file{/@} on a machine that is running out of the subvolume a restore
would replace - and @code{MAJ:MIN} is the device, which says whether that
machine is the one the disk belongs to."
  "#!/bin/sh
printf 'findmnt %s\\n' \"$*\" >> \"$HEKS_FAKE_LOG\"
last=''
for argument in \"$@\"; do last=\"$argument\"; done
case \"$*\" in
    *FSROOT*) printf '%s\\n' \"${HEKS_FAKE_FSROOT:-/}\" ;;
    *MAJ:MIN*)
        if [ \"$last\" = \"${HEKS_FAKE_TOP:-}\" ]; then
            printf '%s\\n' \"${HEKS_FAKE_TOP_DEVICE:-0:43}\"
        else
            printf '%s\\n' \"${HEKS_FAKE_ROOT_DEVICE:-0:43}\"
        fi
        ;;
esac
")

(define (mountpoint-fake)
  "Return a @command{mountpoint} that says yes, but not for one named path.

Every path a snapshot is written into is a mount in these cases; the one path a
case names in @code{$HEKS_FAKE_NOT_A_MOUNT} is not, which is the machine whose
@file{/.snapshots} is a plain directory inside the thing it would copy."
  "#!/bin/sh
printf 'mountpoint %s\\n' \"$*\" >> \"$HEKS_FAKE_LOG\"
last=''
for argument in \"$@\"; do last=\"$argument\"; done
if [ -n \"${HEKS_FAKE_NOT_A_MOUNT:-}\" ] && [ \"$last\" = \"$HEKS_FAKE_NOT_A_MOUNT\" ]; then
    exit 1
fi
exit 0
")

(define (snapshot-driver machine)
  "Return a program that runs the snapshot program on @var{machine}.

It is what the launcher renders, without the search for a tree or for an
interpreter: the suite runs inside the pinned manifest shell, where @command{guile}
is on the @env{PATH} already.  Two things are bound here and nowhere else - the
subvolume is this case's own directory instead of @file{/.snapshots}, and the
program is told it is root.  A suite that needed both to test the one command that
can lose a home is a suite nobody runs.
  "
  (let* ((expression
          (string-append
           "(use-modules (heks-linux snapshot)) "
           "(parameterize ((snapshot-running-as-root? #t)) "
           "((@ (heks-linux snapshot) snapshot-main) (command-line) "
           (format #f "#:dir ~s #:keep ~a))"
                   (machine-path machine 'snapshots)
                   (snapshot-keep))))
         (path (format #f "~a/heks-snapshot" (machine-path machine 'root))))
    (write-executable path
                      (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                              (source-tree "heks-linux/snapshot")
                              expression))
    path))

(define (make-machine)
  "Return a machine to take snapshots on, as an alist of the paths a case wants."
  (set! machine-counter (+ machine-counter 1))
  (let* ((root (format #f "/tmp/heks-snapshots-spec-~a-~a"
                       (getpid)
                       machine-counter))
         (bin (format #f "~a/bin" root))
         (snapshots (format #f "~a/snapshots" root))
         (top (format #f "~a/top" root)))
    (make-directory root)
    (make-directory snapshots)
    (make-directory (format #f "~a/@snapshots" top))
    (make-directory (format #f "~a/@" top))
    (write-executable (format #f "~a/btrfs" bin) (btrfs-fake))
    (write-executable (format #f "~a/mountpoint" bin) (mountpoint-fake))
    (write-executable (format #f "~a/findmnt" bin) (findmnt-fake))
    ;; A clock that does not move: the snapshot names carry the time, so a case
    ;; that asserts on a whole command line needs one it can write down.
    (write-executable (format #f "~a/date" bin)
                      (fake-command "date" "echo 2026-01-02T030405"))
    (let ((machine (list (cons 'root root)
                         (cons 'bin bin)
                         (cons 'snapshots snapshots)
                         (cons 'top top)
                         (cons 'log (format #f "~a/commands.log" root)))))
      ;; The program is run the way a machine runs it, with the snapshots
      ;; subvolume in a directory of this case's own: a case that wrote into
      ;; /.snapshots would need root and would leave something behind.
      (append machine
              (list (cons 'script (snapshot-driver machine)))))))

(define (machine-path machine key)
  "Return the path @var{key} names on @var{machine}."
  (cdr (assoc key machine)))

(define (commands machine)
  "Return the commands @var{machine} has run since its last run, one per line."
  (let ((log (machine-path machine 'log)))
    (if (file-exists? log)
      (remove string-null?
              (string-split (call-with-input-file log get-string-all) #\newline))
      '())))

(define* (machine-environment machine log
                              #:key (fsroot "/") (top-device #f) (not-a-mount #f))
  "Return the environment the fake tools read, as @command{env} arguments.

It is handed to the child rather than set in this process: the suite runs its
cases in threads, and a @code{setenv} in one of them is a variable another case
is about to read.  @var{fsroot} is what @command{findmnt} answers about @file{/}
- @file{/} on a live medium, @file{/@} on the machine whose root subvolume a
restore would replace - @var{top-device} is the device @file{/} is on when it is
meant to be another disk's, and @var{not-a-mount} is a path @command{mountpoint}
says is not one."
  (list (format #f "PATH=~a:~a" (machine-path machine 'bin) (getenv "PATH"))
        (format #f "HEKS_FAKE_LOG=~a" log)
        (format #f "HEKS_FAKE_FSROOT=~a" fsroot)
        (format #f "HEKS_FAKE_TOP=~a" (machine-path machine 'top))
        (format #f "HEKS_FAKE_ROOT_DEVICE=~a" (or top-device "0:43"))
        "HEKS_FAKE_TOP_DEVICE=0:43"
        (format #f "HEKS_FAKE_NOT_A_MOUNT=~a" (or not-a-mount ""))))

(define* (run-command machine arguments
                      #:key (fsroot "/") (top-device #f) (not-a-mount #f))
  "Run the program on @var{machine} with @var{arguments}, returning (STATUS . COMMANDS)."
  (let ((log (machine-path machine 'log)))
    (when (file-exists? log)
      (delete-file log))
    (cons (status:exit-val
           (apply system*
                  (append (list "env")
                          (machine-environment machine log
                                               #:fsroot fsroot
                                               #:top-device top-device
                                               #:not-a-mount not-a-mount)
                          (list "bash" (machine-path machine 'script))
                          arguments)))
          (commands machine))))

(define* (run-status machine arguments #:key fsroot top-device not-a-mount)
  "Run the program on @var{machine} and return its exit status alone."
  (car (run-command machine arguments
                    #:fsroot (or fsroot "/")
                    #:top-device top-device
                    #:not-a-mount not-a-mount)))

(define* (run-output machine arguments
                     #:key (fsroot "/") (top-device #f) (not-a-mount #f))
  "Return what the program prints for @var{arguments} on @var{machine}.

The read end of a pipe is what a program's output arrives on: a port a case
invented would not be one the child process inherits, so @code{open-pipe*} hands
it an argument vector instead of a shell line."
  (let* ((log (machine-path machine 'log))
         (port (begin
                 (when (file-exists? log)
                   (delete-file log))
                 (apply open-pipe*
                        (append (list OPEN_READ "env")
                                (machine-environment machine log
                                                     #:fsroot fsroot
                                                     #:top-device top-device
                                                     #:not-a-mount not-a-mount)
                                (list "bash" "-c" "exec \"$@\" 2>&1" "sh"
                                      "bash"
                                      (machine-path machine 'script))
                                arguments))))
         (output (get-string-all port)))
    (close-pipe port)
    output))

(define (make-snapshot machine name)
  "Create a snapshot called @var{name} on @var{machine}, as a day's run would."
  (make-directory (format #f "~a/~a" (machine-path machine 'snapshots) name)))

(define (snapshots-of machine)
  "Return the snapshot names @var{machine} holds, sorted the way the names sort."
  (sort (scandir (machine-path machine 'snapshots)
                 (lambda (name) (not (member name '("." "..")))))
        string<?))

(define (top-level-of machine)
  "Return what is in the top level of @var{machine}'s filesystem, sorted."
  (sort (scandir (machine-path machine 'top)
                 (lambda (name) (not (member name '("." "..")))))
        string<?))

(define (btrfs . arguments)
  "Return the command line @var{arguments} as @command{btrfs} was called with it.

The program's calls are asserted as whole lines, and a line built with
@code{format} for each one is a line no reader can compare with the other."
  (string-join (cons "btrfs" arguments) " "))

(define (failed? status)
  "Return @code{#t} when @var{status} is not a success exit status."
  (not (eqv? status 0)))

(define (file-mode path)
  "Return the permission bits of @var{path}.

@code{stat:mode} answers with the whole mode word - the file's type in the high
bits - so a case that compares it with @code{#o755} is a case that fails on a
file that is right."
  (logand (stat:mode (stat path)) #o7777))

(define (found? haystack needle)
  "Return @code{#t} when @var{needle} is in @var{haystack}.

@code{string-contains} answers with the index it found it at, so a case that
compares its answer with @code{#t} is a case that fails on the files it was
written for."
  (and (string-contains haystack needle) #t))

(define (listed machine)
  "Return what the program's @command{list} prints on @var{machine}, as lines."
  (sort (remove string-null?
                (string-split (run-output machine '("list")) #\newline))
        string<?))

;; -------------------------------------------
;; The policy, before a machine is asked
;; -------------------------------------------

(define (policy-cases)
  (suite "The Policy, As Functions"
    (test "A Snapshot Is Named By The Time And One Word For The Description"
      ;; The break: a description with a space, a slash or a quote in it used to
      ;; be one name by way of `tr' and `sed', and that pipeline was where a name
      ;; that sorts and deletes correctly came from.
      (assert-equal #:expect "2026-01-02T030405-daily"
        #:got (snapshot-name "daily" "2026-01-02T030405")
        #:name "The time comes first, so the oldest sort first")
      (assert-equal #:expect "2026-01-02T030405-before-update"
        #:got (snapshot-name "before update" "2026-01-02T030405")
        #:name "A space becomes a dash")
      (assert-equal #:expect "2026-01-02T030405-a-b"
        #:got (snapshot-name "  a -  b! " "2026-01-02T030405")
        #:name "Runs of what is not a word become one dash, and the ends go")
      (assert-equal #:expect "2026-01-02T030405"
        #:got (snapshot-name "" "2026-01-02T030405")
        #:name "No description is no trailing dash")
      (assert-equal #:expect "before-update"
        #:got (snapshot-slug "before/update")
        #:name "A slash is not a path inside a name"))

    (test "A Name That Is A Path Or An Option Is Not A Snapshot"
      (assert-equal #:expect '(#t #f #f #f #f #f)
        #:got (map snapshot-name? '("2026-01-02T030405-daily" ".." "." "-rf"
                                    "/etc/shadow" ""))
        #:name "Only one path component, and not one that reads as a flag"))

    (test "A Cleanup Keeps The Newest And Deletes The Rest"
      (assert-equal #:expect '(("a" "b") "c" "d")
        #:got (snapshot-cleanup-plan '("c" "a" "b" "d") 2)
        #:name "The answer is what goes and what stays, oldest first")
      (assert-equal #:expect '(() "a" "b")
        #:got (snapshot-cleanup-plan '("b" "a") 2)
        #:name "A machine with no more than the count deletes nothing")
      (assert-equal #:expect '(("a" "b") "c")
        #:got (snapshot-cleanup-plan '("a" "c" "b") 1)
        #:name "One is the newest and nothing else")
      (assert-equal #:expect '(("a" "b"))
        #:got (snapshot-cleanup-plan '("a" "b") 0)
        #:name "A count of none deletes everything - which is why the program refuses one")
      (assert-equal #:expect '(() "a" "b" "c" "d")
        #:got (snapshot-cleanup-plan '("a" "b" "c" "d") 14)
        #:name "A young machine's cleanup is a no-op"))

    (test "A Cleanup Count Is A Number Or It Is Refused"
      (assert-equal #:expect 3
        #:got (snapshot-keep-number "3")
        #:name "Digits are a count")
      (assert-equal #:expect '(#f #f #f #f)
        #:got (map snapshot-keep-number '("nought" "" "-1" "2.5"))
        #:name "A word, an empty answer, a sign and a fraction are not"))

    (test "The Machine A Restore Would Replace Refuses First"
      ;; The kernel will not rename a subvolume in use, so the question is asked
      ;; as a function before any command runs - which is the case a machine
      ;; cannot provide without breaking itself.
      (assert-true (not (eq? #f (snapshot-restore-refusal "/mnt/@" "/@" "0:43" "0:43")))
        #:name "The root of this filesystem, on this disk, is the machine itself")
      (assert-equal #:expect #f
        #:got (snapshot-restore-refusal "/mnt/@" "/" "0:43" "0:43")
        #:name "A live medium runs from /, which is not the subvolume")
      (assert-equal #:expect #f
        #:got (snapshot-restore-refusal "/mnt/@" "/@" "0:43" "0:44")
        #:name "Another disk is another machine, and that is what a medium is")
      (assert-equal #:expect #f
        #:got (snapshot-restore-refusal "/mnt/@" "/@home" "0:43" "0:43")
        #:name "A machine running from another subvolume is not running from this one"))))

;; -------------------------------------------
;; The program
;; -------------------------------------------

(define (script-cases)
  (suite "The Snapshot Program"
    (test "Every Verb Is Named In The Usage"
      ;; The break: a verb added to the dispatch and left out of the usage, which
      ;; is the only answer a person gets for typing one the program does not know.
      (let* ((machine (make-machine))
             (usage (run-output machine '())))
        (assert-equal #:expect '()
          #:got (remove (lambda (verb) (string-contains usage verb))
                        '("create [DESCRIPTION]"
                          "list"
                          "delete NAME"
                          "cleanup [KEEP]"
                          "restore NAME --top=MOUNT"))
          #:name "What a person types is on the line that answers a wrong one")
        (assert-true (not (eq? #f (string-contains
                                   usage
                                   (machine-path machine 'snapshots))))
          #:name "And it names the subvolume the snapshots are in")))
    (test "A Snapshot Is Read-Only And Named By When It Was Taken"
      (let* ((machine (make-machine))
             (taken (run-command machine '("create" "daily"))))
        (assert-equal #:expect 0
          #:got (car taken)
          #:name "A machine whose subvolume is mounted takes one")
        (assert-equal #:expect 1
          #:got (length (filter (lambda (line)
                                  (and (string-prefix? "btrfs subvolume snapshot -r / " line)
                                    (string-suffix? "-daily" line)))
                                (cdr taken)))
          #:name "It is a read-only snapshot of /, and its name ends with the description")
        (assert-equal #:expect 1
          #:got (length (snapshots-of machine))
          #:name "One snapshot, in the subvolume the installer mounted")))
    (test "A Description With A Space In It Becomes One Name"
      (assert-equal #:expect 1
        #:got (length (filter (lambda (line) (string-suffix? "-before-update" line))
                              (cdr (run-command (make-machine)
                                                '("create" "before update")))))
        #:name "A name that is sorted and deleted by cannot hold a space"))
    (test "The Snapshots Are Listed Oldest First"
      (let ((machine (make-machine)))
        (make-snapshot machine "2026-01-02T030405-daily")
        (make-snapshot machine "2026-01-01T030405-daily")
        (assert-equal #:expect
          '("2026-01-01T030405-daily" "2026-01-02T030405-daily")
          #:got (listed machine)
          #:name "The names begin with the time, so the oldest sort first")))
    (test "Delete Takes One Snapshot Or Several"
      (let ((machine (make-machine)))
        (make-snapshot machine "2026-01-01T030405-daily")
        (make-snapshot machine "2026-01-02T030405-daily")
        (assert-equal #:expect 0
          #:got (run-status machine '("delete" "2026-01-01T030405-daily"))
          #:name "One name deletes one snapshot")
        (assert-equal #:expect '("2026-01-02T030405-daily")
          #:got (snapshots-of machine)
          #:name "And leaves the others alone")
        (run-status machine '("delete" "nothing-here" "2026-01-02T030405-daily"))
        (assert-equal #:expect '("2026-01-02T030405-daily")
          #:got (snapshots-of machine)
          #:name "A name that is not there stops the run before the rest are deleted")))
    (test "Delete Refuses A Name That Is A Path Or An Option"
      (let* ((machine (make-machine))
             (names '(".." "../etc" "/etc/shadow" "-rf" ""))
             (runs (map (lambda (name) (run-command machine (list "delete" name)))
                        names)))
        (assert-equal #:expect (map (lambda (name) #t) names)
          #:got (map (compose failed? car) runs)
          #:name "Every one of them is refused, and the program says so")
        (assert-equal #:expect '()
          #:got (filter (lambda (line) (string-prefix? "btrfs subvolume delete" line))
                        (append-map cdr runs))
          #:name "And nothing is deleted on the way to refusing")))
    (test "Cleanup Keeps The Newest And Deletes The Rest"
      (let ((machine (make-machine)))
        (for-each (lambda (name) (make-snapshot machine name))
                  '("2026-01-01T030405-daily"
                    "2026-01-02T030405-daily"
                    "2026-01-03T030405-daily"
                    "2026-01-04T030405-daily"))
        (assert-equal #:expect 0
          #:got (run-status machine '("cleanup" "2"))
          #:name "Two is a number")
        (assert-equal #:expect '("2026-01-03T030405-daily" "2026-01-04T030405-daily")
          #:got (snapshots-of machine)
          #:name "The oldest are the ones that go")
        (assert-equal #:expect '(#t #t)
          #:got (list (failed? (run-status machine '("cleanup" "nought")))
                      (failed? (run-status machine '("cleanup" "0"))))
          #:name "A word that is not a number is refused, and so is keeping nothing")))
    (test "A Root That Is Not The Layout Says So"
      (let ((machine (make-machine)))
        (assert-true (failed? (run-status machine '("create")
                                          #:not-a-mount (machine-path machine 'snapshots)))
          #:name "A plain directory is inside the thing it would copy")))))

;; -------------------------------------------
;; Restoring
;; -------------------------------------------

(define (restore-refusals)
  (suite "What A Restore Refuses"
    (test "The Top Level Of The Filesystem Is Named Or Nothing Happens"
      (let ((machine (make-machine)))
        (make-directory (format #f "~a/@snapshots/2026-01-01T030405-daily"
                                (machine-path machine 'top)))
        (assert-equal #:expect '(#t #t)
          #:got (list (failed? (run-status machine '("restore"
                                                     "2026-01-01T030405-daily")))
                      (failed? (run-status machine '("restore" "--top=/mnt"))))
          #:name "One argument names the snapshot, the other the top level")))
    (test "The Subvolume This Machine Is Running From Is Not Replaced"
      (let ((machine (make-machine)))
        (make-directory (format #f "~a/@snapshots/2026-01-01T030405-daily"
                                (machine-path machine 'top)))
        (assert-true (failed? (run-status machine
                                          (list "restore" "2026-01-01T030405-daily"
                                                (format #f "--top=~a"
                                                        (machine-path machine 'top)))
                                          #:fsroot "/@"))
          #:name "The kernel will not rename a subvolume in use, so the program refuses first")
        (assert-equal #:expect '()
          #:got (filter (lambda (line) (string-prefix? "btrfs" line))
                        (commands machine))
          #:name "And nothing is written on the way to refusing")
        (assert-equal #:expect '("@" "@snapshots")
          #:got (top-level-of machine)
          #:name "The root subvolume is where it was")))
    (test "A Snapshot That Is Not There Is Not Restored"
      (let ((machine (make-machine)))
        (assert-true (failed? (run-status machine
                                          (list "restore" "2026-01-01T030405-daily"
                                                (format #f "--top=~a"
                                                        (machine-path machine 'top)))
                                          #:fsroot "/"))
          #:name "The name is checked against the subvolume before anything moves")))
    (test "Another Disk Is Restored From A Live System"
      (let ((machine (make-machine)))
        (make-directory (format #f "~a/@snapshots/2026-01-01T030405-daily"
                                (machine-path machine 'top)))
        (assert-equal #:expect 0
          #:got (run-status machine
                            (list "restore" "2026-01-01T030405-daily"
                                  (format #f "--top=~a" (machine-path machine 'top)))
                            #:fsroot "/@" #:top-device "0:44")
          #:name "Another device is another disk, which is what a live medium is")))))

(define (restore-work)
  (suite "What A Restore Does"
    (test "The Snapshot Becomes The Root And The Old System Is Kept"
      (let* ((machine (make-machine))
             (top (machine-path machine 'top))
             (root (format #f "~a/@" top))
             (name "2026-01-01T030405-daily")
             (stamp "2026-01-02T030405"))
        (make-directory (format #f "~a/@snapshots/~a" top name))
        (let* ((run (run-command machine (list "restore" name
                                               (format #f "--top=~a" top))))
               (calls (filter (lambda (line) (string-prefix? "btrfs" line))
                              (cdr run))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "A machine that is not running from @ restores it")
          (assert-equal #:expect
            (list (btrfs "subvolume" "show" root)
                  (btrfs "subvolume" "snapshot" "-r" root
                         (format #f "~a/@snapshots/~a-before-restore" top stamp))
                  (btrfs "subvolume" "snapshot"
                         (format #f "~a/@snapshots/~a" top name) root)
                  (btrfs "property" "set" "-ts" root "ro" "false")
                  (btrfs "subvolume" "delete"
                         (format #f "~a/@restore-~a" top stamp)))
            #:got calls
            #:name "The old root is kept, then the name becomes @")
          (assert-equal #:expect '("@" "@snapshots")
            #:got (top-level-of machine)
            #:name "The snapshot is the root again and the staging name is gone"))))

    (test "A Plan Prints What A Restore Would Do And Runs Nothing"
      ;; A restore renames the root subvolume, and a verb that cannot be undone
      ;; says what it would run before it runs it.  `--plan' is that reading: the
      ;; snapshot it keeps, the rename, the name it deletes - printed, and not one
      ;; of them run.
      (let* ((machine (make-machine))
             (top (machine-path machine 'top))
             (root (format #f "~a/@" top))
             (name "2026-01-01T030405-daily")
             (stamp "2026-01-02T030405")
             (kept (format #f "~a/@snapshots/~a-before-restore" top stamp))
             (moved (format #f "~a/@restore-~a" top stamp))
             (text (begin
                     (make-directory (format #f "~a/@snapshots/~a" top name))
                     (run-output machine (list "restore" name
                                               (format #f "--top=~a" top)
                                               "--plan")))))
        (assert-true (found? text
                             (format #f "btrfs subvolume snapshot -r ~a ~a" root kept))
          #:name "The plan names the snapshot the restore keeps")
        (assert-true (found? text (format #f "rename ~a ~a" root moved))
          #:name "It names the rename, which no program runs")
        (assert-true (found? text (format #f "btrfs subvolume snapshot ~a/@snapshots/~a ~a"
                                          top name root))
          #:name "And the snapshot that becomes the root")
        (assert-true (found? text (format #f "btrfs subvolume delete ~a" moved))
          #:name "And the name it deletes")
        (assert-equal #:expect '()
          #:got (remove (lambda (line) (string-prefix? "date " line))
                        (commands machine))
          #:name "Nothing that touches the disk ran: the plan is a thing to read")
        (assert-equal #:expect '("@" "@snapshots")
          #:got (top-level-of machine)
          #:name "And the disk is where it was")))))

;; -------------------------------------------
;; The schedule
;; -------------------------------------------

(define (schedule-cases)
  (suite "The Daily Snapshot, On Either Init System"
    (test "Void Runs A Service That Sleeps A Day"
      (let ((files (parameterize ((init-system 'runit)) (snapshot-schedule))))
        (assert-equal #:expect
          '("/etc/sv/heks-snapshot/log/run" "/etc/sv/heks-snapshot/run")
          #:got (sort (map car files) string<?)
          #:name "A runit service is a directory with a run in it, and this one logs too")
        (let ((service (cdr (assoc "/etc/sv/heks-snapshot/run" files)))
              (log (cdr (assoc "/etc/sv/heks-snapshot/log/run" files))))
          (assert-equal #:expect '(#t #t #t #t)
            #:got (list (found? service "heks-snapshot create daily")
                        (found? service "heks-snapshot cleanup")
                        (found? service "sleep 86400")
                        (found? log "vlogger"))
            #:name
            "A day's work, and its news goes to the log and not to the console"))))
    (test "Debian Gets A Oneshot Service And A Timer"
      (let ((files (parameterize ((init-system 'systemd)) (snapshot-schedule))))
        (assert-equal #:expect
          '("/etc/systemd/system/heks-snapshot.service"
            "/etc/systemd/system/heks-snapshot.timer")
          #:got (sort (map car files) string<?)
          #:name "A service that does the work and a timer that asks for it")
        (let ((service (cdr (assoc "/etc/systemd/system/heks-snapshot.service" files)))
              (timer (cdr (assoc "/etc/systemd/system/heks-snapshot.timer" files))))
          (assert-equal #:expect '(#t #t #t #t #t #t)
            #:got (list (found? service "Type=oneshot")
                        (found? service
                                "ExecStart=/usr/local/bin/heks-snapshot create daily")
                        (found? service
                                "ExecStart=/usr/local/bin/heks-snapshot cleanup")
                        (found? service "RequiresMountsFor=/.snapshots")
                        (found? timer "Persistent=true")
                        (found? timer "WantedBy=timers.target"))
            #:name "The work ends, it waits for the subvolume, and a missed day is caught up")))
      (let ((timer (cdr (assoc "/etc/systemd/system/heks-snapshot.timer"
                               (parameterize ((init-system 'systemd))
                                 (snapshot-schedule))))))
        (assert-true (found? timer "OnUnitActiveSec=1d")
          #:name "Once a day, counted from the last time it ran")))
    (test "The Schedule Is Started By A Link, Not A Command"
      (assert-equal #:expect
        '("/etc/systemd/system/timers.target.wants/heks-snapshot.timer"
          .
          "/etc/systemd/system/heks-snapshot.timer")
        #:got (parameterize ((init-system 'systemd))
                (snapshot-enable-link))
        #:name "systemd starts a timer by a link in timers.target's wants directory")
      (assert-equal #:expect
        '("/etc/runit/runsvdir/default/heks-snapshot" . "/etc/sv/heks-snapshot")
        #:got (parameterize ((init-system 'runit))
                (snapshot-enable-link))
        #:name "Under runit the schedule is the service, so the loop is what is linked")
      (assert-error (lambda ()
                      (parameterize ((init-system 'openrc))
                        (snapshot-enable-link)))
        #:name "A manager this tree cannot answer for is not guessed at"))))

(define (render-cases)
  (suite "Rendering It For A Machine The Medium Did Not Build"
    (test "Void Gets The Program, The Service And The Link That Starts It"
      (let* ((dir (format #f "/tmp/heks-snapshots-render-~a-runit" (getpid)))
             (program (format #f "~a/bin/heks-snapshot" dir))
             (service (format #f "~a/etc/sv/heks-snapshot/run" dir))
             (link (format #f "~a/etc/runit/runsvdir/default/heks-snapshot" dir)))
        (parameterize ((init-system 'runit))
          (render-snapshots #:dir dir))
        (assert-equal #:expect '(#t #t #t)
          #:got (list (file-exists? program)
                      (file-exists? service)
                      (file-exists? (format #f "~a/log/run" (dirname service))))
          #:name "The program, the loop service and its log are in the tree that gets copied")
        (assert-equal #:expect 493
          #:got (file-mode program)
          #:name "The program is executable, which is what /usr/local/bin is for")
        (assert-equal #:expect "/etc/sv/heks-snapshot"
          #:got (readlink link)
          #:name "And the link is the one runit reads, pointing where the service goes")))
    (test "Debian Gets The Program, A Unit, A Timer And The Link"
      (let* ((dir (format #f "/tmp/heks-snapshots-render-~a-systemd" (getpid)))
             (unit (format #f "~a/etc/systemd/system/heks-snapshot.service" dir))
             (timer (format #f "~a/etc/systemd/system/heks-snapshot.timer" dir))
             (link (format #f "~a/etc/systemd/system/timers.target.wants/heks-snapshot.timer"
                           dir)))
        (parameterize ((init-system 'systemd))
          (render-snapshots #:dir dir))
        (assert-equal #:expect '(#t #t #t)
          #:got (list (file-exists? unit)
                      (file-exists? timer)
                      (file-exists? (format #f "~a/bin/heks-snapshot" dir)))
          #:name "Both units and the program are in the tree")
        (assert-equal #:expect 420
          #:got (file-mode timer)
          #:name "A unit file is data: an executable one is a unit systemd warns about")
        (assert-equal #:expect "/etc/systemd/system/heks-snapshot.timer"
          #:got (readlink link)
          #:name "And the timer is enabled by the link the manager reads")))))

(define (spec)
  ;; The daily schedule is a fact about a machine, and this suite describes both
  ;; of them: the init system is bound per case rather than inherited from the
  ;; host the suite runs on.
  (veritas-run (policy-cases)
    (script-cases)
    (restore-refusals)
    (restore-work)
    (schedule-cases)
    (render-cases)))
