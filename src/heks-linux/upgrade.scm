;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Upgrading the machine without anybody there to type it.
;;
;; The task runner already has one command per manager - `maak update-xbps',
;; `update-apt', `update-guix', `update-nix' - and `maak update' runs them one
;; after another.  What it has no answer for is a machine nobody types on: the
;; packages that carry fixes should arrive on their own, the pins this tree holds
;; should move when upstream moves, and the collection this repository packages
;; should be rebuilt and installed - and all of that should be one switch that a
;; machine can turn off.
;;
;; Two halves, because two accounts do the work and neither may do the other's:
;;
;; - @code{--system} runs the root halves: the distribution's own upgrade
;;   (@command{xbps-install -Suy}, @command{apt-get update} and
;;   @command{apt-get upgrade -y}) and the collection's archives installed from
;;   the directory this tree built them into.  It is what the runit service or the
;;   systemd timer runs, and what a person runs with @command{sudo}.
;; - @code{--user} runs the account's halves: the pins move (@command{heks-pins
;;   --update}), then Guix pulls the channels the pins name and upgrades the
;;   profile, Nix upgrades the profile the flake describes, Flatpak updates its
;;   applications, and the collection is rebuilt - because a build is a build and
;;   needs no root, while the install above is root's.  The session starts it at
;;   login, once a day.
;;
;; The split is not a preference: @command{guix pull} writes a per-account
;; profile, @command{nix profile upgrade} does the same, and `xbps-src' - which
;; builds the collection - refuses to run as root.  A single root service that
;; `su'd to the account for those would be a root service that has to guess the
;; account's PATH, and a service that guesses is a service that stops.
;;
;; Everything is data before it is a command: the plans below are argv lists, the
;; spec asserts on them, and the program is what runs them.  A manager the
;; settings leave out is a manager that is not run, and the machine's own file
;; overrides the defaults - see `upgrade-enabled?' and its neighbours.

;;; Code:

(define-module (heks-linux upgrade)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux services)
  #:use-module (heks-linux update)
  #:use-module (heks-linux user-settings)
  #:export (upgrade-filename
            upgrade-enabled?
            upgrade-hour
            upgrade-managers
            upgrade-pins?
            upgrade-collection?
            upgrade-collection-directory
            upgrade-program-dir
            upgrade-log-path
            upgrade-day
            upgrade-report-path
            upgrade-report
            upgrade-report-text
            upgrade-system-report-path
            upgrade-system-commands
            upgrade-user-commands
            upgrade-collection-files
            upgrade-collection-directory-name
            upgrade-collection-build-command
            upgrade-available-managers
            upgrade-manager
            upgrade-program
            upgrade-runit-service
            upgrade-systemd-service
            upgrade-systemd-timer
            upgrade-schedule
            upgrade-enable-link
            upgrade-due?
            upgrade-root-filesystem
            upgrade-live-medium?
            upgrade-refuses?
            render-upgrade
            upgrade-main))

;; ===========================================
;; What it is called, and whether it runs
;; ===========================================

(define upgrade-filename
  (make-parameter "heks-upgrade"))

;; On by default, and that is a decision worth naming: this is a desktop whose
;; packages come from four managers and whose pins are in a checkout, and a
;; machine that only upgrades when somebody remembers is a machine that is behind
;; by the time anybody does.  A machine that would rather decide runs
;; `(upgrade-enabled? #f)' in @file{upgrade-settings.scm}, and then the schedule
;; is not installed at all.
(define upgrade-enabled?
  (make-parameter #t))

;; The hour the root half runs at, in seconds from midnight - `(upgrade-hour 4)'
;; is the sleep the runit loop is built from, and the systemd timer counts from
;; the boot instead.  Four is after most machines are idle and before anybody
;; needs them.
(define upgrade-hour
  (make-parameter 4))

;; The managers the unattended run may use.  GNU Emacs is not among them: its
;; update is a twenty-minute rebuild from master, which is a thing to ask for and
;; not a thing to do at four in the morning on a battery.  `maak update-emacs' is
;; how a machine that wants it says so.
(define upgrade-managers
  (make-parameter '(xbps apt flatpak guix nix)))

;; Whether the pins move before the pulls.  `heks-pins --update' rewrites
;; @file{channels.scm} and hands the Nix inputs to `nix flake update', so this is
;; what makes the two declarative halves track upstream by themselves.
(define upgrade-pins?
  (make-parameter #t))

;; Whether this tree's own packages are rebuilt and installed.  The build is the
;; account's and the install is root's, so the switch covers both halves.
(define upgrade-collection?
  (make-parameter #t))

;; Where `maak xbps-build' (or `maak deb-build') leaves the archives, relative to
;; the checkout the schedule runs in.  A machine whose only manager is Debian's
;; gets `dist/deb', so a machine that runs Debian does not look for `.deb' files in
;; the directory the Void build writes; a machine that keeps its archives
;; somewhere else sets this.
(define upgrade-collection-directory
  (make-parameter #f))

(define upgrade-program-dir
  (make-parameter "/usr/local/bin"))

;; One log per half, because one half runs as root and the other cannot write
;; root's log.  The system one is a path under @file{/var/log} and the account's
;; is under the state directory the tree's other programs keep.
(define upgrade-log-path
  (make-parameter "/var/log/heks-upgrade.log"))

;; A day, and the only interval this feature has.
(define upgrade-day
  (* 24 60 60))

;; ===========================================
;; The plans
;; ===========================================

(define (upgrade-available-managers)
  "Return the managers this machine actually has on its @env{PATH}.

The settings name the managers a machine may use; a manager whose programs are
not installed is not one to run, and asking `apt' on Void is a failed command in a
log nobody reads until the morning."
  (filter (lambda (name)
            (let ((manager (upgrade-manager name)))
              (and manager (manager-available? manager))))
          (upgrade-managers)))

(define (upgrade-manager name)
  "Return the manager @var{name} from `(heks-linux update)', or @code{#f}."
  (find (lambda (candidate)
          (eq? (manager-name candidate) name))
        update-managers))

(define (upgrade-home)
  "Return the home directory this program is running for."
  (or (getenv "HOME") "/tmp"))

(define (upgrade-expand path)
  "Return @var{path} with a leading @file{~/} turned into the home directory.

The clone directory arrives with a literal tilde: the launcher is what expands
one, and this program is not always started by a launcher - the schedule runs it
by path, and a test runs it in a shell that never saw the setting."
  (if (and (string? path) (string-prefix? "~/" path))
    (format #f "~a/~a" (upgrade-home) (substring path 2))
    path))

(define (upgrade-collection-manager)
  "Return the manager the collection is packaged for on this machine."
  (cond
    [(command-on-path? "xbps-install") 'xbps]
    [(command-on-path? "apt-get") 'apt]
    [else #f]))

(define* (upgrade-collection-directory-name
          #:key (manager (upgrade-collection-manager)))
  "Return the directory, in the checkout, this machine's archives are in.

`dist/xbps' on Void and `dist/deb' on Debian, unless a machine said where its own
build writes."
  (or (upgrade-collection-directory)
    (if (eq? manager 'apt) "dist/deb" "dist/xbps")))

(define* (upgrade-collection-files #:key (manager (upgrade-collection-manager)))
  "Return the archives this tree built and a machine can install, as paths.

The directory is the one `maak xbps-build' (or `maak deb-build') writes - the
Void build's `dist/xbps' or the Debian build's `dist/deb', by the manager this
machine has - and a machine that never ran it has none, which is an empty list
rather than an error: nothing to install is not a failure."
  (let* ((dir (format #f "~a/~a" (upgrade-expand (heks-linux-clone-dir))
                      (upgrade-collection-directory-name #:manager manager)))
         (suffix (if (eq? manager 'apt) ".deb" ".xbps")))
    (if (file-exists? dir)
      (map (lambda (name) (format #f "~a/~a" dir name))
           ;; `scandir' answers #f for a directory that is not there, which the
           ;; guard above has already asked about.
           (filter (lambda (name) (string-suffix? suffix name))
                   (or (scandir dir) '())))
      '())))

(define (upgrade-collection-build-command)
  "Return the argv that builds the collection on this machine."
  (list "maak" (if (eq? (upgrade-collection-manager) 'apt)
                 "deb-build"
                 "xbps-build")))

(define* (upgrade-system-commands #:key (managers (upgrade-available-managers))
                                  (collection-files (upgrade-collection-files))
                                  (manager (upgrade-collection-manager)))
  "Return the argv a root run executes, in order.

The distribution's managers are the ones that need root, and only those: `xbps'
and `apt' upgrade the machine, and `guix', `nix' and `flatpak' belong to the
account whose profile they write.  The collection comes last, because a package
installed before its dependencies were upgraded is a package that might not
start.

@var{manager} is which packagings the collection is installed with, and it defaults
to the one this machine has; a test names it rather than depending on the
@env{PATH} of whatever is running the suite."
  (let* ((files (or collection-files (upgrade-collection-files #:manager manager)))
         (steps (append-map (lambda (name)
                              (let ((candidate (upgrade-manager name)))
                                (if (and candidate (manager-root? candidate))
                                  (manager-commands candidate)
                                  '())))
                            managers)))
    (append steps
            (if (or (null? files) (not manager))
              '()
              (list (case manager
                      [(xbps) (append (list "xbps-install" "--yes") files)]
                      [(apt) (append (list "apt-get" "install" "--yes") files)]))))))

(define* (upgrade-user-commands #:key (managers (upgrade-available-managers))
                                (pins? (upgrade-pins?))
                                (collection (and (upgrade-collection?)
                                              (upgrade-collection-build-command))))
  "Return the argv the account's half executes, in order.

The pins move first: `guix pull' reads @file{channels.scm} and `nix profile
upgrade' reads @file{flake.lock}, and pulling before the pins moved is a night
spent on last week's commits.  The collection is built last, and installed by the
root half - a build needs no root, and `xbps-src' refuses it."
  (append
   (if pins? (list (list "heks-pins" "--update")) '())
   (append-map (lambda (name)
                 (let ((manager (upgrade-manager name)))
                   (if (and manager (not (manager-root? manager)))
                     (manager-commands manager)
                     '())))
               managers)
   (if collection (list collection) '())))

;; ===========================================
;; The program and the schedule
;; ===========================================

(define (upgrade-program)
  "Return @file{heks-upgrade}: the launcher of the upgrade program.

The entry point is @code{upgrade-main}, not the launcher's default @code{main}:
a launcher that calls a procedure the module does not export answers
@samp{Unbound variable: main} and the schedule never runs."
  (machine-launcher (upgrade-filename) "heks-linux upgrade"
                    #:form "(upgrade-main (command-line))"))

(define (upgrade-runit-service)
  "Return the runit service that upgrades the machine once a day.

runit has no cron, so the schedule is a loop: the first run waits
`upgrade-hour' into the boot - long enough for the network to be up and for
somebody who just booted to notice the machine is busy - and the rest are a day
apart.  runsv restarts the loop if it ever dies, and the log goes to the service's
own log directory, which is what `(heks-linux logging)' builds for every service of
this tree."
  (format #f "#!/bin/sh
# ====== Heks-Linux upgrades, once a day ======
#
# auto-generated file, DO NOT EDIT!

exec 2>&1

# The first run waits until the hour the settings name, counted from the boot:
# a machine that starts at nine in the morning upgrades at four the next morning,
# not while the person who started it is working.
sleep ~a
while :; do
    ~a/~a --system || echo '~a: the system half failed'
    sleep ~a
done
"
          (* 3600 (upgrade-hour))
          (upgrade-program-dir) (upgrade-filename) (upgrade-filename)
          upgrade-day))

(define (upgrade-systemd-service)
  "Return the systemd unit that upgrades the machine once."
  (format #f "[Unit]
Description=Heks GNU/Linux: upgrade this machine
After=network-online.target
Wants=network-online.target

[Service]
Type=oneshot
ExecStart=~a/~a --system
"
          (upgrade-program-dir) (upgrade-filename)))

(define (upgrade-systemd-timer)
  "Return the systemd timer that asks for the upgrade once a day.

@code{OnBootSec} puts the first run `upgrade-hour' after the boot, and
@code{OnUnitActiveSec} counts the day from the last run rather than from
midnight, so a laptop that is asleep at four still gets one when it wakes.
@code{Persistent} is the part the runit loop cannot do: a day the machine was off
is caught up on the next boot."
  (format #f "[Unit]
Description=Heks GNU/Linux: upgrade this machine, once a day
# Not while the machine is running from a medium: the live system is the same
# rootfs as the machine installed from it, and this timer is what would upgrade
# a squashfs in RAM.  On a disk the condition is one the kernel never sets.
ConditionKernelCommandLine=!boot=live

[Timer]
OnBootSec=~amin
OnUnitActiveSec=1d
Persistent=true

[Install]
WantedBy=timers.target
"
          (* 60 (upgrade-hour))))

(define (upgrade-schedule)
  "Return the files that run the upgrade here, as @code{(PATH . CONTENTS)}.

One question, two answers, exactly as `(heks-linux snapshots)' answers it: runit
runs a loop service and its log service, systemd runs a oneshot unit and the timer
that asks for it."
  (case (init-system)
    [(runit)
     (list (cons (format #f "/etc/sv/~a/run" (upgrade-filename))
                 (upgrade-runit-service))
           (cons (format #f "/etc/sv/~a/log/run" (upgrade-filename))
                 (log-service (upgrade-filename))))]
    [(systemd)
     (list (cons (format #f "/etc/systemd/system/~a.service" (upgrade-filename))
                 (upgrade-systemd-service))
           (cons (format #f "/etc/systemd/system/~a.timer" (upgrade-filename))
                 (upgrade-systemd-timer)))]
    [else
      (error "upgrade-schedule: unknown init system:" (init-system))]))

(define (upgrade-enable-link)
  "Return the symlink that starts the schedule at boot, as @code{(PATH . TARGET)}."
  (case (init-system)
    [(runit)
     (cons (format #f "/etc/runit/runsvdir/default/~a" (upgrade-filename))
           (format #f "/etc/sv/~a" (upgrade-filename)))]
    [(systemd)
     (cons (format #f "/etc/systemd/system/timers.target.wants/~a.timer"
                   (upgrade-filename))
           (format #f "/etc/systemd/system/~a.timer" (upgrade-filename)))]
    [else
      (error "upgrade-enable-link: unknown init system:" (init-system))]))

;; ===========================================
;; Running it
;; ===========================================

(define* (upgrade-due? now last)
  "Return @code{#t} when an upgrade is due at @var{now}, given @var{last}.

@var{last} is the stamp the account's half leaves, or @code{#f} for a machine that
has never run it.  Seconds, because the arithmetic is the whole of the answer."
  (or (not last) (>= (- now last) upgrade-day)))

;; The filesystem the machine's root is on, as @command{stat} names it: the
;; question "is this a medium or a disk" is asked of the root and not of the
;; kernel command line, because the two media spell their own command lines
;; differently - Debian's live-boot says `boot=live' and void-mklive's dracut
;; module says `rd.overlayfs=1' - and both mount an overlay over a squashfs.
;; A machine on a disk answers with the filesystem it was installed on.
(define upgrade-root-filesystem
  (make-parameter (command-output (list "stat" "-f" "-c" "%T" "/"))))

;; What a medium's root is: the overlay both media mount, and the layers under
;; it named too, because a medium that mounted its squashfs read-only and put a
;; tmpfs over part of it is the same machine.
(define upgrade-live-filesystems
  '("overlay" "aufs" "squashfs" "tmpfs"))

(define (upgrade-live-medium?)
  "Return @code{#t} when this machine is running from a medium rather than a disk.

@code{#f} when the root filesystem could not be read: a machine whose root cannot
be named is not one to decide about from a failed probe, and the two media both
run this program on a root that answers."
  (let ((filesystem (upgrade-root-filesystem)))
    (and filesystem
      (not (eq? #f (member filesystem upgrade-live-filesystems))))))

(define (upgrade-refuses? port)
  "Return @code{#t} when this run must not upgrade anything, saying why on @var{port}.

An unattended upgrade on a live medium writes into an overlay in RAM: what it
installs is gone at the next boot, and on a stick with a small overlay a full
distribution upgrade is how the machine fills its memory.  Void's medium leaves
the service out for the same reason; Debian's shares its rootfs with the machine
installed from it, so the check is here - once, for both halves and for either
init system - rather than in a unit one of them does not have.

It is not a failure: the run did what it should have done, which is nothing."
  (if (upgrade-live-medium?)
    (begin
      (format port "heks-upgrade: this is a live medium: nothing it wrote would be there~%")
      (format port "at the next boot, so there is nothing here to upgrade~%")
      #t)
    #f))

(define (upgrade-stamp-path)
  "Return the file the account's half stamps the day it last ran."
  (let ((state (or (getenv "XDG_STATE_HOME")
                 (format #f "~a/.local/state" (or (getenv "HOME") "/tmp")))))
    (format #f "~a/heks-linux/upgrade/last" state)))

(define (upgrade-user-log-path)
  "Return the log the account's half writes, under the state directory."
  (format #f "~a.log" (upgrade-stamp-path)))

;; The way one command is run, as a parameter: the default captures both streams
;; so the report can parse the manager's own shape, and a case hands back a canned
;; answer without running a manager against the machine it is testing on.
(define upgrade-run-command
  (make-parameter
   (lambda (argv)
     (command-capture argv #:stderr "/dev/stdout"))))

(define (upgrade-program-name argv)
  "Return the program @var{argv} starts, without its directory."
  (let ((parts (string-split (car argv) #\/)))
    (car (reverse parts))))

(define (upgrade-command-manager argv)
  "Return the manager @var{argv} belongs to, as a symbol."
  (let ((program (upgrade-program-name argv)))
    (cond
      [(string=? program "xbps-install") 'xbps]
      [(string=? program "apt-get") 'apt]
      [(string=? program "guix") 'guix]
      [(string=? program "nix") 'nix]
      [(string=? program "flatpak") 'flatpak]
      [(string=? program "heks-pins") 'pins]
      [(string=? program "maak") 'collection]
      [else 'unknown])))

(define (upgrade-lines output)
  "Return @var{output}'s non-empty lines, trimmed."
  (remove string-null? (map string-trim-both (string-split output #\newline))))

(define (upgrade-parse-xbps output)
  "Return @code{(OUTCOME . CHANGES)} for @code{xbps-install}'s output.

xbps prints one line per package it moved, naming both versions - a line is
read as @samp{name-old_rev -> name-new_rev}.  A run that printed only its
repository header changed nothing; a shape nobody recognises is unknown."
  (let* ((lines (upgrade-lines output))
         (changes
          (filter-map
           (lambda (line)
             (let ((m (string-match
                       (string-append
                        "^([A-Za-z0-9._+-]+)-([0-9][^_ ]*)_[0-9]+ -> "
                        "[A-Za-z0-9._+-]+-([0-9][^_ ]*)_[0-9]+$")
                       line)))
               (and m
                 (format #f "~a ~a -> ~a"
                         (match:substring m 1)
                         (match:substring m 2)
                         (match:substring m 3)))))
           lines)))
    (cond
      [(pair? changes) (cons 'updated changes)]
      [(every (lambda (line)
                (or (string-prefix? "[*]" line)
                  (string-prefix? "Name" line)
                  (string-prefix? "---" line)))
              lines)
       (cons 'unchanged '())]
      [else (cons 'unknown '())])))

(define (upgrade-apt-package-names lines)
  "Return the package names apt lists under its upgrade heading.

apt indents the list one space and prints its summary unindented, so a line
that is not indented ends the list: the summary is not a package name."
  (let loop ((rest lines) (reading? #f) (names '()))
    (if (null? rest)
      names
      (let* ((raw (car rest))
             (line (string-trim-both raw)))
        (cond
          [(string-prefix? "The following packages will be upgraded:" line)
           (loop (cdr rest) #t names)]
          [(not reading?) (loop (cdr rest) #f names)]
          [(string-null? line) names]
          [(and (> (string-length raw) 0)
             (char-whitespace? (string-ref raw 0)))
           (loop (cdr rest) #t
                 (append names (string-split line #\space)))]
          [else names])))))

(define (upgrade-apt-count line)
  "Return how many packages @var{line} says @code{apt-get} upgraded, or @code{#f}."
  (let ((m (and line (string-match
                      "^([0-9]+) upgraded, ([0-9]+) newly installed, ([0-9]+) to remove"
                      line))))
    (and m (string->number (match:substring m 1)))))

(define (upgrade-parse-apt output)
  "Return @code{(OUTCOME . CHANGES)} for @code{apt-get}'s output.

The upgrade ends in one sentence naming how many packages moved and a list of
names above it; the index refresh (`apt-get update') has lines of its own and
moves no package."
  (let* ((raw (string-split output #\newline))
         (lines (remove string-null? (map string-trim-both raw)))
         (summary (find (lambda (line)
                          (string-match
                           "^([0-9]+) upgraded, ([0-9]+) newly installed, ([0-9]+) to remove"
                           line))
                        lines))
         (upgraded (upgrade-apt-count summary)))
    (cond
      [upgraded
        (if (zero? upgraded)
          (cons 'unchanged '())
          (let ((names (upgrade-apt-package-names raw)))
            (cons 'updated
                  (if (pair? names)
                    names
                    (list (format #f "~a packages upgraded" upgraded))))))]
      [(null? lines) (cons 'unchanged '())]
      [(every (lambda (line)
                (or (string-prefix? "Hit:" line)
                  (string-prefix? "Get:" line)
                  (string-prefix? "Reading package lists" line)
                  (string-prefix? "Building dependency tree" line)
                  (string-prefix? "Fetched" line)))
              lines)
       (cons 'unchanged '())]
      [else (cons 'unknown '())])))

(define (upgrade-parse-guix output)
  "Return @code{(OUTCOME . CHANGES)} for @code{guix pull}'s output.

The wall names the channel commits it built; that is what it moved to.  A wall
with no channel line and no version list is unknown."
  (let* ((lines (upgrade-lines output))
         (channels
          (filter-map
           (lambda (line)
             (let ((m (string-match
                       "^([A-Za-z0-9_-]+)[ \t]+[^ \t]+[ \t]+([0-9a-f]{7,40})$"
                       line)))
               (and m (format #f "~a ~a"
                              (match:substring m 1)
                              (match:substring m 2)))))
           lines)))
    (cond
      [(pair? channels) (cons 'updated channels)]
      [(null? lines) (cons 'unchanged '())]
      [(find (lambda (line) (string-contains line "already up to date")) lines)
       (cons 'unchanged '())]
      [else (cons 'unknown '())])))

(define (upgrade-parse-generic output)
  "Return @code{(OUTCOME . CHANGES)} for a manager with no parser of its own.

A manager whose output is empty changed nothing; anything else is unknown until
somebody writes its parser - a shape nobody recognises is not \"nothing changed\"."
  (let ((lines (upgrade-lines output)))
    (cond
      [(null? lines) (cons 'unchanged '())]
      [(find (lambda (line) (string-contains line "already up to date")) lines)
       (cons 'unchanged '())]
      [else (cons 'unknown '())])))

(define (upgrade-parse-command manager output)
  "Return @code{(OUTCOME . CHANGES)} for @var{manager}'s @var{output}."
  (cond
    [(eq? manager 'xbps) (upgrade-parse-xbps output)]
    [(eq? manager 'apt) (upgrade-parse-apt output)]
    [(eq? manager 'guix) (upgrade-parse-guix output)]
    [else (upgrade-parse-generic output)]))

(define* (upgrade-run commands #:key (log #f) (port (current-output-port)))
  "Run @var{commands} in order, and return one result row per command, in order.

Each command is named before it runs, in the log as well as on @var{port}: a
machine that upgraded itself at four in the morning is read about afterwards, and
a log that starts with the answers is a log nobody can follow.  Its output is
written to the log and to @var{port} after it returns, and kept in the result for
the report's parser.  A command that fails does not stop the ones after it - one
manager's failure is not the next one's - and the caller decides what the
statuses mean."
  (map (lambda (argv)
         (format port "==> ~a~%" (command-line-text argv))
         (when log
           (format log "==> ~a~%" (command-line-text argv))
           (force-output log))
         (let* ((answer ((upgrade-run-command) argv))
                (status (car answer))
                (output (cdr answer)))
           (when log
             (display output log)
             (force-output log))
           (display output port)
           (list (cons 'manager (upgrade-command-manager argv))
                 (cons 'command (command-line-text argv))
                 (cons 'status status)
                 (cons 'output output))))
       commands))

(define* (upgrade-system #:key (port (current-output-port)))
  "Run the root half, and return @code{#t} when every command worked.

A log that cannot be written is not a reason to refuse: the run still happens and
its commands still print, because a machine that upgrades itself and cannot say so
afterwards is better than one that does not upgrade."
  (if (upgrade-refuses? port)
    #t
    (upgrade-system-on-disk #:port port)))

(define* (upgrade-system-on-disk #:key (port (current-output-port)))
  "Run the root half on a machine that keeps what it writes."
  (let* ((commands (upgrade-system-commands))
         (log (catch #t
                     (lambda () (open-file (upgrade-log-path) "a"))
                     (lambda arguments #f))))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (if (null? commands)
          (begin
            (format port "no manager on this machine to upgrade it~%")
            (upgrade-write-report! (upgrade-system-report-path) 'system '()
                                   #:port port)
            #t)
          (let ((results (upgrade-run commands #:log log #:port port)))
            (upgrade-write-report! (upgrade-system-report-path) 'system results
                                   #:port port)
            (every (lambda (result)
                     (zero? (assq-ref result 'status)))
                   results))))
      (lambda () (when log (close-port log))))))

(define* (upgrade-user #:key (daily? #f) (port (current-output-port)))
  "Run the account half, and return @code{#t} when every command worked.

@var{daily?} is what the session asks for: the half runs once a day, stamped in
the state directory, so logging in four times is one upgrade and not four.  The
run happens in the checkout, because the pins it moves and the channels file Guix
is told to read are both relative to it."
  (if (upgrade-refuses? port)
    #t
    (upgrade-user-on-disk #:daily? daily? #:port port)))

(define* (upgrade-user-on-disk #:key (daily? #f) (port (current-output-port)))
  "Run the account half on a machine that keeps what it writes."
  (let ((stamp (upgrade-stamp-path)))
    (if (and daily?
          (not (upgrade-due? (current-time) (upgrade-stamp))))
      (begin
        (format port "the account's half already ran today~%")
        #t)
      (let ((commands (upgrade-user-commands))
            (log (catch #t
                        (lambda ()
                          (ensure-directory-tree! (dirname stamp))
                          (open-file (upgrade-user-log-path) "a"))
                        (lambda arguments #f))))
        (dynamic-wind
          (lambda () #t)
          (lambda ()
            (if (null? commands)
              (begin (format port "nothing to upgrade on this machine~%") #t)
              (let* ((previous (getcwd))
                     (results (dynamic-wind
                                (lambda ()
                                  (chdir (upgrade-expand (heks-linux-clone-dir))))
                                (lambda ()
                                  (upgrade-run commands #:log log #:port port))
                                (lambda () (chdir previous))))
                     (ok? (every (lambda (result)
                                   (zero? (assq-ref result 'status)))
                                 results)))
                (upgrade-write-report! (upgrade-report-path) 'user results
                                       #:port port)
                (when ok? (upgrade-stamp!))
                ok?)))
          (lambda () (when log (close-port log))))))))

(define (upgrade-stamp)
  "Return the time the account's half last ran, or @code{#f}."
  (let ((path (upgrade-stamp-path)))
    (and (file-exists? path)
      (catch #t
             (lambda ()
               (string->number
                (call-with-input-file
                 path
                 (compose string-trim-both get-string-all))))
             (lambda arguments #f)))))

(define (upgrade-stamp!)
  "Record that the account's half ran now."
  (let ((path (upgrade-stamp-path)))
    (catch #t
           (lambda ()
             (ensure-directory-tree! (dirname path))
             (call-with-output-file path
                                    (lambda (port) (format port "~a~%" (current-time))))
             #t)
           (lambda arguments #f))))

;;; ===========================================
;;; The report
;;; ===========================================

(define (upgrade-report-path)
  "Return the path of the account's last-run report, beside its stamp."
  (format #f "~a.report" (upgrade-stamp-path)))

(define upgrade-system-report-path
  (make-parameter "/var/log/heks-upgrade.report"))

(define (upgrade-report-row result)
  "Return one command's result as the row the report keeps."
  (let* ((manager (assq-ref result 'manager))
         (status (assq-ref result 'status))
         (parsed (upgrade-parse-command manager (assq-ref result 'output)))
         (outcome (if (zero? status) (car parsed) 'failed))
         (changes (cdr parsed)))
    (list (cons 'manager manager)
          (cons 'command (assq-ref result 'command))
          (cons 'status status)
          (cons 'outcome outcome)
          (cons 'changes changes))))

(define* (upgrade-write-report! path half results
                                #:key (port (current-output-port)))
  "Write the last-run report for @var{half} to @var{path}.

@var{results} is what @code{upgrade-run} returned.  Answers @code{#t} when the
file was written and @code{#f} after saying so on @var{port} when the state
directory is not there or not writable: a report of nothing is worse than no
report."
  (catch #t
         (lambda ()
           (ensure-directory-tree! (dirname path))
           (call-with-output-file
            path
            (lambda (out)
              (write (list (cons 'half half)
                           (cons 'generated (current-time))
                           (cons 'commands (map upgrade-report-row results)))
                     out)
              (newline out)))
           #t)
         (lambda (key . args)
           (format port
                   "heks-upgrade: no report was written: ~a is not a state directory~%"
                   (dirname path))
           #f)))

(define (upgrade-report)
  "Return the account's last-run report as a document, or @code{#f}.

The document is the alist @code{upgrade-write-report!} wrote: the half, when it
ran, and one row per command.  A missing or unreadable file is @code{#f} rather
than an error."
  (let ((path (upgrade-report-path)))
    (and (file-exists? path)
      (catch #t
             (lambda ()
               (call-with-input-file
                path
                (lambda (in)
                  (let ((document (read in)))
                    (and (pair? document)
                      (assoc-ref document 'commands)
                      document)))))
             (lambda arguments #f)))))

(define (upgrade-report-text-lines document)
  "Return @var{document} as the lines a person reads."
  (let* ((half (assoc-ref document 'half))
         (generated (assoc-ref document 'generated))
         (commands (assoc-ref document 'commands))
         (stamp (if generated
                  (strftime "%Y-%m-%d %H:%M:%S" (localtime generated))
                  "time unknown"))
         (header (format #f "heks-upgrade: last run of the ~a half (~a)"
                         half stamp))
         (rows (map (lambda (row)
                      (let ((manager (assq-ref row 'manager))
                            (command (assq-ref row 'command))
                            (status (assq-ref row 'status))
                            (outcome (assq-ref row 'outcome))
                            (changes (assq-ref row 'changes)))
                        (string-append
                         (format #f "  ~a ~a: ~a (exit ~a)"
                                 manager outcome command status)
                         (if (pair? changes)
                           (format #f "~%    ~a" (string-join changes ", "))
                           ""))))
                    commands)))
    (string-append (string-join (cons header rows) "\n") "\n")))

(define* (upgrade-report-text #:optional (path (upgrade-report-path)))
  "Return the last-run report at @var{path} as text for a person to read."
  (let ((directory (dirname path)))
    (cond
      [(not (file-exists? directory))
       (format #f "heks-upgrade: no state directory at ~a: no report to read~%"
               directory)]
      [(not (file-exists? path))
       "heks-upgrade: no report yet: the account's half has not run\n"]
      [else
        (let ((document (catch #t
                               (lambda () (call-with-input-file path read))
                               (lambda arguments #f))))
          (if (and (pair? document) (assoc-ref document 'commands))
            (upgrade-report-text-lines document)
            (format #f "heks-upgrade: the report at ~a does not read~%" path)))])))

(define (upgrade-plan-text port)
  "Print what both halves would run, and change nothing."
  (format port "system (root, once a day)~%")
  (for-each (lambda (argv) (format port "  ~a~%" (command-line-text argv)))
            (upgrade-system-commands))
  (format port "account (at login, once a day)~%")
  (for-each (lambda (argv) (format port "  ~a~%" (command-line-text argv)))
            (upgrade-user-commands)))

(define (upgrade-usage port)
  (format port "heks-upgrade - upgrade this machine without anybody there

Usage: heks-upgrade [--system|--user] [--daily] [--check] [--report] [--help]

  --system   The root half: the distribution's upgrade and the collection's
             archives (default).  What the schedule runs.
  --user     The account's half: the pins, Guix, Nix, Flatpak and the collection's
             build.  The session runs this at login.
  --daily    With --user: do nothing if this half already ran today.
  --check    Print what either half would run, and change nothing.
  --report   Print the last run's report: each command, its status and what the
             manager's own output said changed.  With --system, the root half's.
  -h, --help This text

Which managers run is `upgrade-managers'; a machine that would rather upgrade by
hand sets `(upgrade-enabled? #f)' in @file{upgrade-settings.scm} and does not
install the schedule.

Exit status: 0 when every command worked, 1 when one failed, 2 for a usage error.
"))

;; ===========================================
;; Installing the schedule on a machine
;; ===========================================

(define* (render-upgrade #:key (dir "dist/upgrade"))
  "Render the program and the schedule for this machine into @var{dir}.

The tree that goes onto a machine, at the paths it reads: @file{bin/heks-upgrade}
is the program, and @file{etc/} holds what `upgrade-schedule' says and the link
that starts it.  Nothing here needs root - the task that installs it copies the
two subtrees where they belong - and, like every render in this tree, it is
emptied first, so a file this render stops writing is not one an install carries.

A machine whose settings turned the upgrade off gets the program and no schedule:
the program is worth having (a person can run it), and the schedule is the part
that acts without one."
  (remove-directory-tree! dir)
  (ensure-directory-tree! dir)
  (install-config-file! #:name (upgrade-filename)
                        #:dir (format #f "~a/bin" dir)
                        #:contents (upgrade-program)
                        #:perms #o755)
  (unless (upgrade-enabled?)
    (format #t "upgrade: disabled in the settings, so no schedule is rendered~%")
    (format #t "~a~%" (format #f "~a/bin/~a" dir (upgrade-filename)))
    dir)
  (when (upgrade-enabled?)
    (for-each (lambda (entry)
                (install-config-file!
                 #:name (basename (car entry))
                 #:dir (format #f "~a~a" dir (dirname (car entry)))
                 #:contents (cdr entry)
                 #:perms (if (string-prefix? "#!" (cdr entry)) #o755 #o644)))
              (upgrade-schedule))
    (let* ((link (upgrade-enable-link))
           (path (format #f "~a~a" dir (car link))))
      (unless (dry-run?)
        (ensure-directory-tree! (dirname path))
        (catch 'system-error
               (lambda () (delete-file path))
               (lambda arguments #f))
        (symlink (cdr link) path))))
  dir)

(define* (upgrade-main args #:key (port (current-output-port)))
  "Entry point for @command{heks-upgrade}; @var{args} is @code{(command-line)}."
  (let loop ((rest (cdr args)) (user? #f) (system? #f) (daily? #f)
             (check? #f) (report? #f))
    (cond
      [(null? rest)
       (exit (cond
               [report?
                 (display (upgrade-report-text
                           (if system?
                             (upgrade-system-report-path)
                             (upgrade-report-path)))
                          port)
                 0]
               [check? (upgrade-plan-text port) 0]
               [user? (if (upgrade-user #:daily? daily? #:port port) 0 1)]
               [else (if (upgrade-system #:port port) 0 1)]))]
      [(member (car rest) '("-h" "--help"))
       (upgrade-usage port)
       (exit 0)]
      [(string=? (car rest) "--user")
       (loop (cdr rest) #t system? daily? check? report?)]
      [(string=? (car rest) "--system")
       (loop (cdr rest) user? #t daily? check? report?)]
      [(string=? (car rest) "--daily")
       (loop (cdr rest) user? system? #t check? report?)]
      [(string=? (car rest) "--check")
       (loop (cdr rest) user? system? daily? #t report?)]
      [(string=? (car rest) "--report")
       (loop (cdr rest) user? system? daily? check? #t)]
      [else
        (format (current-error-port) "heks-upgrade: unknown option ~a~%"
                (car rest))
        (upgrade-usage (current-error-port))
        (exit 2)])))

;;; upgrade.scm ends here
