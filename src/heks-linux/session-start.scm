;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-session-start}: the programs a session starts, one verb each.
;;
;; A compositor starts a list of commands at login and again on every reload, and
;; most of those commands were conditions written in shell: "the agent, if this
;; machine has one, under a lock"; "the sound stack, once, waiting for the server's
;; socket"; "waybar, but only when Bálkr is missing".  A condition in a sentence is
;; a condition no test can read, and the three that matter here - the agent, the
;; sound stack and the clipboard - each carried a twenty-line script.
;;
;; So the questions are procedures and this module is the program that answers
;; them: which polkit agent a machine has is a list and a lookup, what the sound
;; stack is about to run is a list of argument vectors, and which of the two
;; clipboard stores a machine keeps is a case.  The shell the compositor still
;; runs is one word of it - @code{heks-session-start audio} - and the locks are
;; still @command{flock}, because a lock that outlives the program that took it
;; is the kernel's business and not this module's.
;;
;; The one thing that does not move is the *user's* own startup lines: those are
;; shell lines from a settings file, and a line somebody wrote for their shell is
;; run by their shell.
;;
;; The desktop's programs travel in the launcher expression, because the program
;; that runs on the machine cannot read the renderer's settings: a restart asks
;; this module to stop and start the same five programs the session started.

;;; Code:

(define-module (heks-linux session-start)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (session-start-filename
            session-start-locks-dir
            session-start-lock
            session-start-locked
            session-start-agent-candidates
            session-start-agent
            session-start-audio-socket
            session-start-audio-commands
            session-start-clipboard-argv
            session-start-dnd-argv
            session-start-notification-argv
            session-start-dock-argv
            session-start-launcher-argv
            session-start-bar-argv
            session-start-restart-stops
            session-start-restart-starts
            session-start-ssh-agent-argv
            session-start-ssh-agent
            session-start-main))

(define session-start-filename
  (make-parameter "heks-session-start"))

;; ===========================================
;; Where a lock lives, and what a lock is
;; ===========================================

(define (session-start-locks-dir)
  "Return the directory a session's locks live in, made if it is not there.

@code{$XDG_RUNTIME_DIR} is the session's own: it disappears at logout, so the
next session starts with no lock to inherit.  A session started without one -
a console login, a compositor somebody started by hand - falls back to a
directory named after the account, which is the one shape the shell line used.

The directory is made here rather than by every caller: @command{flock} writes a
file into it, and a lock that cannot be created is a program started twice.
  "
  (let ((dir (or (getenv "XDG_RUNTIME_DIR")
               (format #f "/tmp/heks-linux-~a"
                       (or (getenv "USER") "root")))))
    (session-start-ensure-directory dir)
    dir))

(define (session-start-ensure-directory path)
  "Make @var{path} and its parents when they are not there, and answer it.

A directory that cannot be made is not an error here: the lock below is then
what fails, and a session that says nothing about it is what this module is for.
  "
  (unless (or (string-null? path) (file-exists? path))
    (let ((parent (dirname path)))
      (unless (string=? parent path)
        (session-start-ensure-directory parent))
      (catch 'system-error
             (lambda () (mkdir path #o700))
             (lambda arguments #f))))
  path)

(define* (session-start-lock name #:key (dir (session-start-locks-dir)))
  "Return the path of @var{name}'s lock inside @var{dir}.

@example
(session-start-lock \"heks-clipboard\" #:dir \"/run/user/1000\")
@result{} \"/run/user/1000/heks-clipboard.lock\"
@end example"
  (format #f "~a/~a.lock" dir name))

(define* (session-start-locked argv lock #:key (wait #f))
  "Return @var{argv} guarded by @var{lock}, or unguarded when there is no flock.

@command{flock} is util-linux's, and a machine that has it gets the lock: the
compositor runs its startup list again on every reload, and a program started
twice is a second agent, a second sound card or a second dock.  A machine
without it starts the program anyway - no lock is worse than the program being
started twice, because the program is the point - and @var{wait} is the
keybinding's case: the dock it just killed has not let go of the lock yet.

@example
(session-start-locked '(\"lambdock\") \"/run/user/1000/heks-dock.lock\")
@result{} (\"flock\" \"-n\" \"/run/user/1000/heks-dock.lock\" \"lambdock\")
@end example"
  (if (command-on-path? "flock")
    (if wait
      (append (list "flock" "-w" "2" lock) argv)
      (append (list "flock" "-n" lock) argv))
    argv))

;; ===========================================
;; The polkit agent
;; ===========================================

(define session-start-agent-candidates
  (make-parameter
   '("polkit-gnome-authentication-agent-1"
     "/usr/libexec/polkit-gnome-authentication-agent-1"
     "/usr/lib/polkit-gnome/polkit-gnome-authentication-agent-1"
     "polkit-mate-authentication-agent-1"
     "/usr/libexec/polkit-mate-authentication-agent-1"
     "/usr/lib/polkit-1/polkit-mate-authentication-agent-1"
     "polkit-kde-authentication-agent-1"
     "/usr/libexec/polkit-kde-authentication-agent-1"
     "lxpolkit")))

(define (session-start-candidate-runs? candidate)
  "Return @code{#t} when @var{candidate} is a program this machine can run.

A candidate with a slash in it is a packaged path - Void installs the agent into
@file{/usr/libexec} - and one without is asked of the @env{PATH}: a guard that
asks only the @env{PATH} skips an agent that is installed, and one that asks only
the packaged paths misses every distribution that puts it on the @env{PATH}.
  "
  (if (string-contains candidate "/")
    (and (file-exists? candidate) (access? candidate X_OK))
    (command-on-path? candidate)))

(define (session-start-agent)
  "Return the authentication agent this machine has, or @code{#f}.

The order is the candidates' own: GNOME's agent first - it is the one Void's
@code{polkit-gnome} installs - then MATE's, which is what Debian 13 carries now
that it has no @code{polkit-gnome} at all, then KDE's, then lxpolkit.

@example
(session-start-agent)
@result{} \"polkit-gnome-authentication-agent-1\"
@end example"
  (find session-start-candidate-runs? (session-start-agent-candidates)))

;; ===========================================
;; The sound stack
;; ===========================================

(define (session-start-audio-socket)
  "Return the socket the PipeWire server listens on.

It is @file{$XDG_RUNTIME_DIR/pipewire-0}, and @file{/tmp/pipewire-0} when the
session was not handed a runtime directory - the same fallback the server
itself makes.
  "
  (format #f "~a/pipewire-0" (or (getenv "XDG_RUNTIME_DIR") "/tmp")))

(define* (session-start-audio-commands #:key (dir (session-start-locks-dir)))
  "Return the argument vectors that start the session's sound, in order.

PipeWire is three programs: the server, the session manager that hands it the
machine's devices, and the PulseAudio door for the applications that still speak
that protocol.  The first is the one the others wait for, and the caller starts
it, waits for its socket and starts the rest; a machine without the server has no
commands at all, and a machine with the server and neither of the two others gets
just the one.

Each is under a lock of its own rather than one for the three: a session manager
that died is then started again by the next reload without restarting the server
the other two talk to.

@example
(session-start-audio-commands)
@result{} ((\"flock\" \"-n\" \"…/heks-audio-pipewire.lock\" \"pipewire\") …)
@end example"
  (filter-map (lambda (program)
                (and (command-on-path? program)
                  (session-start-locked (list program)
                                        (session-start-lock
                                         (format #f "heks-audio-~a" program)
                                         #:dir dir))))
              '("pipewire" "wireplumber" "pipewire-pulse")))

(define* (session-start-audio #:key (dir (session-start-locks-dir)))
  "Start the sound stack, once, and answer its status.

The wait is the shell's `while [ ! -S ]`: the two programs that talk to the
server need its socket, and starting them into a server that has not made one is
two programs that exit with their own error.  It gives up after five seconds - the
server has said all it is going to say by then - and starts them anyway, because
a session with a slow server and a fast session manager is better than a session
with no sound at all.
  "
  (let ((commands (session-start-audio-commands #:dir dir)))
    (if (null? commands)
      0
      (begin
        (session-start-spawn (car commands))
        (session-start-wait-for (session-start-audio-socket) 5)
        (for-each session-start-spawn (cdr commands))
        0))))

(define (session-start-wait-for socket seconds)
  "Wait up to @var{seconds} for the Unix socket @var{socket} to appear."
  (let loop ((tries (* seconds 10)))
    (cond
      [(file-exists? socket) #t]
      [(<= tries 0) #f]
      [else (usleep 100000) (loop (- tries 1))])))

;; ===========================================
;; The clipboard, the dock, the launcher, the bar
;; ===========================================

(define* (session-start-clipboard-argv #:key (dir (session-start-locks-dir)))
  "Return the argv that keeps the clipboard history, or @code{#f}.

hittir's clipboard mode reads cliphist, and cliphist stores nothing unless
@command{wl-paste --watch cliphist store} is running; a machine without cliphist
uses clipman's own store instead, which is what the fallback bar's clipboard
glyph reads.  One process chooses between the two, under one lock, so a reload
does not start a second watcher and a machine with both does not store every copy
twice.

@example
(session-start-clipboard-argv)
@result{} (\"flock\" \"-n\" \"…/heks-clipboard.lock\" \"wl-paste\" \"--watch\"
            \"cliphist\" \"store\")
@end example"
  (let ((lock (session-start-lock "heks-clipboard" #:dir dir)))
    (cond
      [(and (command-on-path? "hittir")
         (command-on-path? "cliphist")
         (command-on-path? "wl-paste"))
       (session-start-locked (list "wl-paste" "--watch" "cliphist" "store") lock)]
      [(command-on-path? "clipman")
       (session-start-locked (list "clipman" "store") lock)]
      [else #f])))

(define* (session-start-notification-argv #:key (dir (session-start-locks-dir)))
  "Return the argv that owns @samp{org.freedesktop.Notifications}, or @code{#f}.

Gná is the notification daemon this desktop is built around: the bar's bell, the
centre's history and the do-not-disturb switch are gná's, and
@code{(heks-linux gna)} renders its settings.  Mako is the backup - a machine
that does not carry the collection still has a notification daemon, and
@code{(heks-linux mako)} renders that one's configuration.  Gná first and mako
second is the whole of the choice.

What the choice has to survive is a race.  Both packages ship a D-Bus activation
file for the name, so a client that asks for a notification before the session's
startup line runs starts whichever daemon the bus finds - and a daemon that owns
the name is one the chosen daemon cannot take.  That is why the @code{notification}
verb stops mako before it starts gná: on a machine with both installed, mako is
activated by something that notified at login, and gná then runs without the name.

The lock is the clipboard's: a compositor re-runs its startup list on every
reload, and a second daemon asking for one bus name is what it prevents.

@example
(session-start-notification-argv)
@result{} (\"flock\" \"-n\" \"…/heks-notifications.lock\" \"gna\")
@end example"
  (let ((lock (session-start-lock "heks-notifications" #:dir dir)))
    (cond
      [(command-on-path? "gna") (session-start-locked (list "gna") lock)]
      [(command-on-path? "mako") (session-start-locked (list "mako") lock)]
      [else #f])))

(define (session-start-dnd-argv)
  "Return the argv that toggles the notification daemon's do-not-disturb mode.

The daemon is the session's choice - gná when the machine has it, mako when it
does not (see @code{session-start-notification-argv}) - and each has its own
switch: @command{gna --dnd toggle}, and @code{makoctl mode -t do-not-disturb}.
One command, so the bell's right-click, the chord, the session menu and the bar's
indicator toggle the daemon that is running rather than the one a renderer had in
mind.  @code{gna --toggle}, which the tree used for this, opens the notification
centre: a different verb with a similar name.

@example
(session-start-dnd-argv)
@result{} (\"gna\" \"--dnd\" \"toggle\")
@end example"
  (cond
    [(command-on-path? "gna") (list "gna" "--dnd" "toggle")]
    [(command-on-path? "makoctl") (list "makoctl" "mode" "-t" "do-not-disturb")]
    [else #f]))

(define* (session-start-dock-argv #:key (wait #f) (dir (session-start-locks-dir)))
  "Return the argv that starts the dock under its session lock, or @code{#f}.

Lambdock paints a layer surface and keeps no single-instance lock of its own, so
a second launch draws a second dock over the first.  The lock is the session's
and the dock inherits the descriptor, so the kernel drops it when the dock exits:
a reload finds it taken and starts nothing, while a dock that crashed leaves it
free and is started again.

@var{wait} queues for two seconds instead of failing at once, which is what the
restart keybinding wants - the dock it just killed has not let go yet.
  "
  (and (command-on-path? "lambdock")
    (session-start-locked (list "lambdock")
                          (session-start-lock "lambdock-session" #:dir dir)
                          #:wait wait)))

(define (session-start-launcher-argv)
  "Return the argv the session's launcher key runs, or @code{#f}.

hittir is the launcher this palette was drawn for, and Rofi - which both
distributions carry - is the launcher a machine without it opens.
  "
  (cond
    [(command-on-path? "hittir") (list "hittir" "--launcher")]
    [(command-on-path? "rofi") (list "rofi" "-show" "drun")]
    [else #f]))

(define (session-start-bar-argv)
  "Return the argv of the fallback bar, or @code{#f}.

Waybar carries both distributions and its configuration is rendered from the
same palette, so a machine without the collection's own bar still gets one: a
session whose bar is missing is a session with nowhere to click.  Bálkr's own
entry starts Bálkr, so this answers @code{#f} when Bálkr is here - two bars over
one desktop is what the guard was for.
  "
  (and (not (command-on-path? "balkr"))
    (command-on-path? "waybar")
    (list "waybar")))

;; ===========================================
;; Restarting what the session started
;; ===========================================

(define* (session-start-restart-stops #:key (desktop '()))
  "Return the argv that stop @var{desktop}, in the order the session started it.

@command{pkill -x} matches the program's own name, so the bar is stopped whether
it was started with a settings file or without one, and a program that is not
running is not an error: a restart of a machine without the night light is a
restart of the rest.
  "
  (map (lambda (program) (list "pkill" "-x" program)) desktop))

(define* (session-start-restart-starts #:key (desktop '()) (bar-config #f))
  "Return the argv that start @var{desktop} again, the bar first.

A program the machine does not have is skipped rather than reported, and the bar
keeps the settings file the session started it with: @var{bar-config} is a file
name in Bálkr's own directory, because a bar brought back with the other
session's file would change shape under a hand that only asked for a restart.
  "
  (let ((bar (if bar-config
               (format #f "~a/.config/balkr/~a" (or (getenv "HOME") "") bar-config)
               #f)))
    (filter-map
     (lambda (program)
       (and (command-on-path? program)
         (if (and bar (string=? program "balkr"))
           (list "balkr" "--config" bar)
           (list program))))
     desktop)))

;; ===========================================
;; Running one
;; ===========================================

(define session-start-message-port
  (make-parameter (current-error-port)))

(define (session-start-say text)
  "Write @var{text} and a newline to the program's message port."
  (format (session-start-message-port) "heks-session-start: ~a~%" text))

(define (session-start-spawn argv)
  "Start @var{argv} in a session of its own, and return at once.

It is @code{(heks-linux command)}'s detach - @command{setsid} takes the program
out of the caller's session and its output goes to @file{/dev/null} - so the
compositor's startup process is not the program's parent and a session does not
end with the last of them.
  "
  (command-run (command-spawn-argv argv)))

(define (session-start-forgiving argv)
  "Run @var{argv} and answer its status, and a status for a program that is gone.

A restart's four steps are each allowed to fail - a machine with no daemon for
the editor, a program somebody uninstalled - and a step that raises because its
program does not exist is the same answer as one that returned non-zero: not
done, carry on.
  "
  (catch #t
         (lambda () (command-run argv))
         (lambda arguments 1)))

(define (session-start-exec argv)
  "Replace this process with @var{argv}, and answer 127 when it cannot run.

The compositor tracks the process it started, so the agent, the dock and the
launcher are this process and not a child of it: a dock that is a grandchild of
the compositor is a dock whose lock the compositor cannot see go away.
  "
  (catch #t
         (lambda () (apply execlp (car argv) argv) 127)
         (lambda arguments 127)))

(define* (session-start-ssh-agent-argv #:key (socket #f)
                                       (dir (session-start-locks-dir)))
  "Return the argv that starts the session's agent on @var{socket}, or @code{#f}.

Under runit there is no user manager to read the environment file, so the session
starts the agent itself and every program it starts is told where to find it.  A
compositor runs its startup list again on every reload, so the agent starts under
a lock it holds for its lifetime - a reload finds it taken and starts nothing,
while an agent that died leaves it free - and a socket left behind by a session
that ended badly is removed under the same lock.

@var{socket} is the account's own path, and a machine where the SSH surface was
never installed has no directory to start in: nothing is said and nothing runs.

The line is @code{sh -c} because two commands have to be one process - the stale
socket goes and the agent takes its place - and the paths in it are quoted with
@code{command-word}, so an account whose home has a space in it still starts an
agent.

@example
(session-start-ssh-agent-argv #:socket \"/home/me/.ssh/agent.sock\")
@end example"
  (and socket
    (file-exists? (dirname socket))
    (session-start-locked
     (list "sh" "-c"
           (format #f "rm -f ~a; exec ssh-agent -D -a ~a"
                   (command-word socket)
                   (command-word socket))
           "heks-ssh-agent")
     (format #f "~a.lock" socket))))

(define* (session-start-ssh-agent #:key (socket #f)
                                  (dir (session-start-locks-dir)))
  "Start the session's SSH agent on @var{socket}, or do nothing."
  (let ((argv (session-start-ssh-agent-argv #:socket socket #:dir dir)))
    (if argv (session-start-exec argv) 0)))

(define (session-start-emacs)
  "Restart the editor daemon, the way the session started it.

@code{kill-emacs} rather than a signal, because the daemon then takes its own
server socket down and leaves nothing behind for the next start to trip over; the
signal is the fallback for a daemon too wedged to answer @command{emacsclient} at
all.  What it starts is the daemon the session starts, @code{emacs --daemon}, so
the process a keypress brings back is the one the bridge and the palette picker
were talking to before it.

A restart is a restart: the frames and the unsaved buffers the daemon held go
with it.
  "
  (session-start-forgiving (list "emacsclient" "--eval" "(kill-emacs)"))
  (session-start-forgiving (list "pkill" "-f" "emacs --daemon"))
  (usleep 500000)
  (session-start-forgiving (list "emacs" "--daemon")))

(define* (session-start-main args #:key (desktop '()) (ssh-socket #f))
  "Do what @var{args} asks, and exit with the status of having done it.

@var{args} is @code{(command-line)}: its first element is the program's own name,
so the verb is the second and anything after it is the verb's own argument.

@var{desktop} is the programs a restart stops and starts - the bar, the wallpaper,
the cards and the night light; the notification daemon is a choice of its own and
a restart leaves it, and the history it keeps, alone - and @var{ssh-socket} is where the
session's agent listens, or @code{#f} when a user manager starts the agent
instead.  Both travel in the launcher expression, because the program on the
machine cannot read the renderer's settings.

Exit status 0 is a verb that was done or had nothing to do, 1 one whose program
refused, and 2 a verb this program does not have.
  "
  (let* ((verb (and (pair? (cdr args)) (cadr args)))
         (rest (cddr args)))
    (cond
      [(string=? (or verb "") "audio")
       (exit (session-start-audio))]
      [(string=? (or verb "") "polkit")
       (let ((agent (session-start-agent)))
         (if agent
           (exit (session-start-exec
                  (session-start-locked
                   (list agent) (session-start-lock "heks-polkit-agent"))))
           (exit 0)))]
      [(string=? (or verb "") "clipboard")
       (let ((argv (session-start-clipboard-argv)))
         (exit (if argv (session-start-exec argv) 0)))]
      [(string=? (or verb "") "dnd")
       (let ((argv (session-start-dnd-argv)))
         (exit (if argv (session-start-exec argv) 0)))]
      [(string=? (or verb "") "notification")
       ;; The daemon that was chosen is the one that has to own the name, and a
       ;; mako activated by a client at login owns it already: stopping it is what
       ;; makes "Gná first" true on a machine that has both.  A machine without
       ;; gná starts mako and leaves it alone.
       (when (command-on-path? "gna")
         (session-start-forgiving (list "pkill" "-x" "mako")))
       (let ((argv (session-start-notification-argv)))
         (exit (if argv (session-start-exec argv) 0)))]
      [(string=? (or verb "") "dock")
       (let ((argv (session-start-dock-argv
                    #:wait (equal? rest '("--wait")))))
         (exit (if argv (session-start-exec argv) 0)))]
      [(string=? (or verb "") "launcher")
       (let ((argv (session-start-launcher-argv)))
         (exit (if argv (session-start-exec argv) 1)))]
      [(string=? (or verb "") "bar")
       (let ((argv (session-start-bar-argv)))
         (exit (if argv (session-start-exec argv) 0)))]
      [(string=? (or verb "") "restart")
       (for-each session-start-forgiving
                 (session-start-restart-stops #:desktop desktop))
       (usleep 300000)
       (for-each session-start-spawn
                 (session-start-restart-starts #:desktop desktop
                                               #:bar-config (and (pair? rest)
                                                              (car rest))))
       (exit 0)]
      [(string=? (or verb "") "ssh-agent")
       (exit (session-start-ssh-agent #:socket ssh-socket))]
      [(string=? (or verb "") "emacs")
       (exit (session-start-emacs))]
      [else
        (session-start-say
         (string-append "audio, polkit, clipboard, notification, dnd, dock,"
                        " launcher, bar, ssh-agent, restart or emacs"))
        (exit 2)])))

;;; session-start.scm ends here
