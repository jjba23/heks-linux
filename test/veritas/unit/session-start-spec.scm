;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux session-start), the program a session's startup
;; lines name.
;;
;; What the module answers is argument vectors, so most of these cases are lists
;; and no program runs at all: which polkit agent a machine has, what the sound
;; stack is about to start, which of the two clipboard stores this machine keeps,
;; and which programs a restart stops and starts again.  The two cases that do
;; run something - the agent and the sound stack starting once under their locks -
;; are in @code{session-spec}, because they are about the session's list rather
;; than about this module: they start the program the list names.

;;; Code:

(define-module (veritas unit session-start-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux session-start)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (with-path directory thunk)
  "Call @var{thunk} with @var{directory} alone as the @env{PATH}, and put it back.

A session's startup sees the PATH the session was handed, so a case that asks
which programs a machine has has to hand one over.  The directory alone rather
than in front of the host's: a program the host happens to have - the CI machine
has a polkit agent, the developer's has none - is not what the case is about.
  "
  (let ((path (or (getenv "PATH") "")))
    (dynamic-wind
      (lambda () #f)
      (lambda () (setenv "PATH" directory) (thunk))
      (lambda () (setenv "PATH" path)))))

(define (path-without program)
  "Return this process's @env{PATH} with every directory holding @var{program} gone.

The case that plays a machine without gná needs a @env{PATH} that does not have
one, and the machine running the suite does: the program is in @file{/usr/sbin}
here.  The directories the case still needs - `flock', `guile' - are the ones that
stay.
  "
  (string-join
   (remove (lambda (directory)
             (file-exists? (format #f "~a/~a" directory program)))
           (string-split (or (getenv "PATH") "") #\:))
   ":"))

(define (stub-program machine name)
  "Write a program called @var{name} into @var{machine}'s bin, and answer its path."
  (stub! machine name "exit 0")
  (format #f "~a/~a" (machine-bin machine) name))

(define session-start-suite
  (suite "Session Start"
    #:concurrent? #f
    (test "The Agent Is The One This Machine Has"
      ;; Void's polkit-gnome installs its agent into /usr/libexec, Debian 13
      ;; carries mate-polkit's, and a machine with neither has no agent at all -
      ;; an answer of `#f', which starts nothing and says nothing.
      (let ((machine (test-machine "agent")))
        (parameterize ((session-start-agent-candidates
                        '("polkit-gnome-authentication-agent-1")))
          (with-path (machine-bin machine)
            (lambda ()
              (assert-equal #:expect #f
                #:got (session-start-agent)
                #:name "A machine with no agent answers #f")
              (stub-program machine
                            "polkit-gnome-authentication-agent-1")
              (assert-equal
                #:expect "polkit-gnome-authentication-agent-1"
                #:got (session-start-agent)
                #:name "The agent on the PATH is the one found"))))))

    (test "A Packaged Agent Is Found Where Its Package Puts It"
      ;; A path off the PATH is asked whether it can run, and one that cannot is
      ;; not an agent: an entry in /usr/libexec that is not executable is a
      ;; permission problem, not an answer.
      (let ((machine (test-machine "packaged-agent")))
        (let ((agent (format #f "~a/polkit-agent"
                             (machine-path machine "tmp"))))
          (call-with-output-file agent
                                 (lambda (port) (display "#!/bin/sh\n" port)))
          (parameterize ((session-start-agent-candidates (list agent)))
            (with-path (machine-bin machine)
              (lambda ()
                (assert-equal #:expect #f
                  #:got (session-start-agent)
                  #:name "A path that is not executable is not an agent")
                (chmod agent #o755)
                (assert-equal #:expect agent
                  #:got (session-start-agent)
                  #:name "An executable path is one, off the PATH")))))))

    (test "The First Agent In The List Is The One That Runs"
      ;; The order is the candidates' own: GNOME's, then MATE's, then KDE's.  A
      ;; machine with two installed starts the first, not the last.
      (let ((machine (test-machine "two-agents")))
        (parameterize ((session-start-agent-candidates '("mate" "gnome")))
          (with-path (machine-bin machine)
            (lambda ()
              (stub-program machine "gnome")
              (stub-program machine "mate")
              (assert-equal #:expect "mate"
                #:got (session-start-agent)
                #:name "The list's order is the answer's order"))))))

    (test "A Lock Is flock, Or Nothing"
      ;; The compositor runs its startup list again on every reload, and a
      ;; program started twice is a second agent, a second sound card or a second
      ;; dock.  A machine without util-linux starts the program anyway: no lock
      ;; is worse than the program being started twice, because the program is
      ;; the point.
      (let ((machine (test-machine "locks"))
            (lock "/tmp/heks-spec.lock"))
        (with-path (machine-bin machine)
          (lambda ()
            (assert-equal #:expect '("x")
              #:got (session-start-locked '("x") lock)
              #:name "No flock, no lock, and the program still runs")
            (stub-program machine "flock")
            (assert-equal #:expect (list "flock" "-n" lock "x")
              #:got (session-start-locked '("x") lock)
              #:name "flock holds the lock for as long as the program runs")
            (assert-equal #:expect (list "flock" "-w" "2" lock "x")
              #:got (session-start-locked '("x") lock #:wait #t)
              #:name "And a restart queues for the lock the dead one holds")))))

    (test "The Sound Stack Is Three Commands, The Server First"
      ;; PipeWire is the server, the session manager that hands it the machine's
      ;; devices, and the PulseAudio door for the programs that still use it.
      ;; Each is under a lock of its own, so a session manager that died is
      ;; started again without restarting the server the other two talk to.
      (let ((machine (test-machine "audio-argv"))
            (dir "/tmp/heks-spec-audio"))
        (with-path (machine-bin machine)
          (lambda ()
            (assert-equal #:expect '()
              #:got (session-start-audio-commands #:dir dir)
              #:name "A machine without the server starts nothing")
            (stub-program machine "flock")
            (stub-program machine "pipewire")
            (stub-program machine "wireplumber")
            (stub-program machine "pipewire-pulse")
            (assert-equal
              #:expect
              (map (lambda (program)
                     (list "flock" "-n"
                           (format #f "~a/heks-audio-~a.lock"
                                   dir program)
                           program))
                   '("pipewire" "wireplumber" "pipewire-pulse"))
              #:got (session-start-audio-commands #:dir dir)
              #:name "The three are started in order, each under its own lock")))))

    (test "The Clipboard Store Is One Of Two"
      ;; hittir's clipboard mode reads cliphist, and cliphist stores nothing
      ;; unless `wl-paste --watch' runs; a machine without it keeps clipman's own
      ;; store instead.  One watcher, under one lock - and a machine with neither
      ;; starts nothing.
      (let ((machine (test-machine "clipboard"))
            (dir "/tmp/heks-spec-clipboard")
            (lock "/tmp/heks-spec-clipboard/heks-clipboard.lock"))
        (with-path (machine-bin machine)
          (lambda ()
            (stub-program machine "flock")
            (assert-equal #:expect #f
              #:got (session-start-clipboard-argv #:dir dir)
              #:name "A machine with no store has no watcher")
            (stub-program machine "clipman")
            (assert-equal #:expect (list "flock" "-n" lock
                                         "clipman" "store")
              #:got (session-start-clipboard-argv #:dir dir)
              #:name "clipman's own store is the fallback")
            (for-each (lambda (program) (stub-program machine program))
                      '("hittir" "cliphist" "wl-paste"))
            (assert-equal #:expect (list "flock" "-n" lock
                                         "wl-paste" "--watch"
                                         "cliphist" "store")
              #:got (session-start-clipboard-argv #:dir dir)
              #:name "And hittir's history wins when the machine has it")))))

    (test "The Dock Is One Program Under One Lock"
      (let ((machine (test-machine "dock"))
            (dir "/tmp/heks-spec-dock")
            (lock "/tmp/heks-spec-dock/lambdock-session.lock"))
        (with-path (machine-bin machine)
          (lambda ()
            (assert-equal #:expect #f
              #:got (session-start-dock-argv #:dir dir)
              #:name "A machine that never built the dock starts nothing")
            (stub-program machine "flock")
            (stub-program machine "lambdock")
            (assert-equal #:expect (list "flock" "-n" lock "lambdock")
              #:got (session-start-dock-argv #:dir dir)
              #:name "The dock holds the session's lock for its lifetime")
            (assert-equal #:expect (list "flock" "-w" "2" lock "lambdock")
              #:got (session-start-dock-argv #:dir dir #:wait #t)
              #:name "And a restart queues for the lock it just held")))))

    (test "The Agent Listens On The Account's Own Socket"
      ;; The session starts the agent under a lock it holds for the agent's
      ;; lifetime, and a stale socket from a session that ended badly goes under
      ;; the same lock: two commands, one process, so a shell line - with the
      ;; account's path quoted for it.
      (let* ((machine (test-machine "ssh-agent"))
             (socket (format #f "~a/ssh/agent.sock" (machine-root machine))))
        (with-path (machine-bin machine)
          (lambda ()
            (stub-program machine "flock")
            (assert-equal #:expect #f
              #:got (session-start-ssh-agent-argv #:socket socket)
              #:name "A machine with no SSH surface starts no agent")
            (mkdir (dirname socket))
            (assert-equal
              #:expect
              (list "flock" "-n" (format #f "~a.lock" socket)
                    "sh" "-c"
                    (format #f "rm -f ~a; exec ssh-agent -D -a ~a" socket socket)
                    "heks-ssh-agent")
              #:got (session-start-ssh-agent-argv #:socket socket)
              #:name "The stale socket goes, and the agent takes its place")))))

    (test "The Launcher Is hittir's, Or Rofi's"
      (let ((machine (test-machine "launcher")))
        (with-path (machine-bin machine)
          (lambda ()
            (assert-equal #:expect #f
              #:got (session-start-launcher-argv)
              #:name "A machine with neither launcher starts nothing")
            (stub-program machine "rofi")
            (assert-equal #:expect '("rofi" "-show" "drun")
              #:got (session-start-launcher-argv)
              #:name "Rofi is the launcher both distributions carry")
            (stub-program machine "hittir")
            (assert-equal #:expect '("hittir" "--launcher")
              #:got (session-start-launcher-argv)
              #:name "And hittir is the one this palette was drawn for")))))

    (test "The Fallback Bar Draws Only Without Bálkr"
      ;; The bar has a startup line of its own, so Waybar is what a machine
      ;; without Bálkr draws - and a machine with both must not draw two.
      (let ((machine (test-machine "bar")))
        (with-path (machine-bin machine)
          (lambda ()
            (assert-equal #:expect #f
              #:got (session-start-bar-argv)
              #:name "A machine with no bar at all starts none")
            (stub-program machine "waybar")
            (assert-equal #:expect '("waybar")
              #:got (session-start-bar-argv)
              #:name "Waybar is the fallback")
            (stub-program machine "balkr")
            (assert-equal #:expect #f
              #:got (session-start-bar-argv)
              #:name "And it is not started beside Bálkr")))))

    (test "The Notification Daemon Is Gná When The Machine Has It"
      ;; Gná is the daemon this desktop is built around - the bar's bell, the
      ;; centre's history and the do-not-disturb switch are its - and mako is the
      ;; backup for a machine that does not carry the collection.  One lock, so a
      ;; compositor reload does not start a second daemon asking for one bus name.
      (let ((machine (test-machine "notification"))
            (dir "/tmp/heks-spec-notification")
            (lock "/tmp/heks-spec-notification/heks-notifications.lock"))
        (with-path (machine-bin machine)
          (lambda ()
            (stub-program machine "flock")
            (assert-equal #:expect #f
              #:got (session-start-notification-argv #:dir dir)
              #:name "A machine with neither daemon starts nothing")
            (stub-program machine "mako")
            (assert-equal #:expect (list "flock" "-n" lock "mako")
              #:got (session-start-notification-argv #:dir dir)
              #:name "Mako is what a machine without gná gets")
            (stub-program machine "gna")
            (assert-equal #:expect (list "flock" "-n" lock "gna")
              #:got (session-start-notification-argv #:dir dir)
              #:name "And gná wins the moment the machine has it")))))

    (test "The Chosen Daemon Takes The Name From A Mako That Got There First"
      ;; Both packages ship a D-Bus activation file for
      ;; `org.freedesktop.Notifications', so something that notifies at login
      ;; starts mako before the session's first line runs - and gná then runs
      ;; without the name, which is a machine whose notifications are mako's
      ;; while its bell and its centre are gná's.  The verb stops mako first.
      (let* ((machine (test-machine "notification-verb"))
             (form (string-append
                    "((@ (heks-linux session-start) session-start-main)"
                    " (list \"heks-session-start\" \"notification\"))"))
             (command (format #f "HEKS_SPEC_LOG=~a PATH=~a:$PATH \
XDG_RUNTIME_DIR=~a guile --no-auto-compile -L ./src -c ~s 2>/dev/null"
                              (machine-log machine) (machine-bin machine)
                              (machine-path machine "run") form)))
        (stub-program machine "gna")
        (stub-program machine "mako")
        (stub-program machine "pkill")
        (assert-equal #:expect 0
          #:got (status:exit-val (system command))
          #:name "The verb runs")
        (assert-equal #:expect (list (list "pkill" "-x" "mako") (list "gna"))
          #:got (filter (lambda (call)
                          (member (car call) '("pkill" "gna")))
                        (machine-calls machine))
          #:name "Mako is stopped, and gná is the daemon that starts")))

    (test "A Machine Without Gná Keeps Its Mako"
      ;; The other half of the same verb: mako is the backup, and a machine whose
      ;; only daemon it is must not have it stopped out from under it.
      (let* ((machine (test-machine "notification-mako"))
             (form (string-append
                    "((@ (heks-linux session-start) session-start-main)"
                    " (list \"heks-session-start\" \"notification\"))"))
             (command (format #f "HEKS_SPEC_LOG=~a PATH=~a:~a \
XDG_RUNTIME_DIR=~a guile --no-auto-compile -L ./src -c ~s 2>/dev/null"
                              (machine-log machine) (machine-bin machine)
                              (path-without "gna")
                              (machine-path machine "run") form)))
        (stub-program machine "mako")
        (stub-program machine "pkill")
        (assert-equal #:expect 0
          #:got (status:exit-val (system command))
          #:name "The verb runs")
        (assert-equal #:expect (list (list "mako"))
          #:got (filter (lambda (call) (member (car call) '("pkill" "mako")))
                        (machine-calls machine))
          #:name "Mako starts, and nothing stops it")))

    (test "Do Not Disturb Is The Running Daemon's Switch"
      ;; Gná's `--dnd toggle' and mako's `makoctl mode -t do-not-disturb' are two
      ;; different switches, and `gna --toggle' - which the tree used for this -
      ;; opens the notification centre instead.  One command, so the bell, the
      ;; chord and the session menu toggle the daemon that is running.
      (let ((machine (test-machine "dnd")))
        (with-path (machine-bin machine)
          (lambda ()
            (assert-equal #:expect #f
              #:got (session-start-dnd-argv)
              #:name "A machine with neither daemon has no switch")
            (stub-program machine "makoctl")
            (assert-equal #:expect (list "makoctl" "mode" "-t" "do-not-disturb")
              #:got (session-start-dnd-argv)
              #:name "Mako's mode is makoctl's")
            (stub-program machine "gna")
            (assert-equal #:expect (list "gna" "--dnd" "toggle")
              #:got (session-start-dnd-argv)
              #:name "And gná's is its own --dnd, not the centre's --toggle")))))

    (test "A Restart Stops What It Started, And Starts What Is Here"
      ;; The list a session hands a restart, and a machine may have any of it: a
      ;; restart stops each program by name and starts the ones it can find, so a
      ;; machine without the night light does not read an error every time the
      ;; desktop is restarted.
      (let ((machine (test-machine "restart")))
        (assert-equal #:expect '(("pkill" "-x" "balkr") ("pkill" "-x" "gna"))
          #:got (session-start-restart-stops #:desktop '("balkr" "gna"))
          #:name "Every program is stopped by its own name")
        (with-path (machine-bin machine)
          (lambda ()
            (stub-program machine "balkr")
            (assert-equal #:expect '(("balkr"))
              #:got (session-start-restart-starts
                     #:desktop '("balkr" "gna"))
              #:name "A program the machine does not have is skipped")
            (assert-equal
              #:expect (list (list "balkr" "--config"
                                   (format #f "~a/.config/balkr/labwc-settings.scm"
                                           (getenv "HOME"))))
              #:got (session-start-restart-starts
                     #:desktop '("balkr")
                     #:bar-config "labwc-settings.scm")
              #:name "And the floating session's bar gets its own file back")))))

    (test "A Verb It Does Not Have Is A Usage Error"
      ;; The one thing this program cannot say quietly: a line that names a verb
      ;; nobody wrote is a session that starts nothing, so it says which verbs it
      ;; has and exits 2.
      (let* ((machine (test-machine "usage"))
             (form (string-append
                    "((@ (heks-linux session-start) session-start-main)"
                    " (list \"heks-session-start\" \"vapour\"))"))
             (command (format #f "HEKS_SPEC_LOG=~a PATH=~a:$PATH \
XDG_RUNTIME_DIR=~a guile --no-auto-compile -L ./src -c ~s 2>/dev/null"
                              (machine-log machine) (machine-bin machine)
                              (machine-path machine "run") form)))
        (assert-equal #:expect 2
          #:got (status:exit-val (system command))
          #:name "An unknown verb is a usage error")))))

(define (spec)
  ;; Sequential: the cases hand the process a @env{PATH} holding one machine's
  ;; stubs - `auth-agent' beside `waybar' beside `balkr' - and `setenv' is not
  ;; fiber-local.  Two at once and the bar case asks whether a machine has Waybar
  ;; while the agent case has the PATH.
  (veritas-run #:concurrent? #f session-start-suite))
