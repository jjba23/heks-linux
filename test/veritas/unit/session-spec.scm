;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux session).  The list is what every compositor
;; starts, so the tests ask it the questions both sessions rely on: the
;; desktop's own programs are there once, the dock starts under its lock, the
;; password manager follows its setting, and the agent appears only where no
;; user manager starts it.  What reads a compositor's own protocol stays out.

;;; Code:

(define-module (veritas unit session-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux session)
  #:use-module (heks-linux services)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux labwc)
  #:use-module (ice-9 textual-ports)
  #:use-module (heks-linux user-settings)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (command-starting-with prefix)
  "Return the session command that starts with @var{prefix}, or @code{#f}."
  (find (lambda (command) (string-prefix? prefix command))
        (session-startup-programs)))

(define (command-starts-with? prefix)
  "Whether a session command starts with @var{prefix}."
  (not (eq? #f (command-starting-with prefix))))

(define (shell-parses? line)
  "Return @code{#t} when @var{line} parses as the shell that runs it.

Every startup entry is handed to @code{sh -c} by the compositor, and the line is
built by putting other people's words inside quotes: the welcome message is one
quoted argument per sentence, so a wrapper that forgot to escape a quote is a
login that prints a shell error instead of a greeting."
  (let ((path (format #f "/tmp/heks-session-spec-~a.sh" (getpid))))
    (call-with-output-file path (lambda (port) (display line port)))
    (zero? (status:exit-val (system* "sh" "-n" path)))))

(define (command-containing fragment)
  "Return the session command that contains @var{fragment}, or @code{#f}."
  (find (lambda (command) (not (eq? #f (string-contains command fragment))))
        (session-startup-programs)))

(define (run-agent-command machine command)
  "Run one session command against @var{machine}'s scratch PATH, as a session does.

The command is written to a file and executed, not handed to another `sh -c' in
a double-quoted string: it is a shell line of its own, and its `$' variables
belong to the shell that runs it rather than to the one that starts it."
  (let ((path (format #f "~a/run-agent.sh" (machine-path machine "tmp"))))
    (call-with-output-file path
                           (lambda (port) (display command port)))
    (chmod path #o755)
    (status:exit-val
     (system (format #f "PATH=~a:$PATH XDG_RUNTIME_DIR=~a HEKS_SPEC_LOG=~a ~a"
                     (machine-bin machine)
                     (machine-path machine "run")
                     (machine-log machine)
                     path)))))

(define (command-count fragment)
  "Return how many session commands contain @var{fragment}."
  (count (lambda (command) (not (eq? #f (string-contains command fragment))))
         (session-startup-programs)))

(define (holding-stub machine name release)
  "Write @var{name} into @var{machine}: a stub that records its call, then waits.

The session starts its agent and its sound stack each under a lock held for as
long as the program runs, so a case about a reload has to run the second command
while the first is still alive.  A stub that sleeps a fixed span leaves that to
the clock: a machine that spends longer than the sleep in `fork' and `flock'
finds the lock free and fails a session that is correct.  This stub waits for
@var{release}, a file the case writes once it has finished asking, so the lock is
held for exactly as long as the case needs it; the wait gives up after a minute,
so a case that fails before writing the file leaves no process behind."
  (stub! machine name
         (format #f "tries=0
while [ ! -e ~a ] && [ \"$tries\" -lt 3000 ]; do
    tries=$((tries + 1))
    sleep 0.02
done"
                 release)))

(define (release! path)
  "Let the stub waiting for @var{path} run to its end, and release its lock."
  (call-with-output-file path (lambda (port) (force-output port))))

(define session-suite
  (suite "Session Startup"
    (test "The Desktop Starts Once In Every Session"
      ;; Five programs now make the desktop's own surfaces, each started once;
      ;; Waybar is the bar behind them for a machine without the collection,
      ;; and never beside it.
      (for-each (lambda (program)
                  (assert-equal #:expect 1
                    #:got (command-count (format #f "exec ~a" program))
                    #:name (format #f "~a is on the list once" program)))
                '("balkr" "gna" "skyla" "gagn" "kveld"))
      (assert-equal #:expect 1
        #:got (command-count "exec waybar")
        #:name "With the bar both distributions carry behind it")
      (assert-true (command-starts-with? "sh -c 'command -v balkr")
        #:name "And the fallback is chosen at login, not when the file was written")
      (assert-true (command-starts-with? "xdg-user-dirs-update")
        #:name "The user directories are made once per session")
      (assert-true (command-starts-with?
                    "bash ~/.local/bin/write-gtk-dconf-settings")
        #:name "The dconf writer is shared"))

    (test "The Clipboard History Watcher Starts Once"
      ;; hittir's clipboard mode reads cliphist, which stores nothing unless
      ;; something is watching the clipboard; the fallback bar reads clipman's
      ;; own store.  One command chooses between them, so a machine with both
      ;; runs one watcher rather than two.
      (assert-true (not (eq? #f (command-containing "cliphist store")))
        #:name "hittir's history has a watcher")
      (assert-true (not (eq? #f (command-containing "clipman store")))
        #:name "A machine without cliphist falls back to clipman's")
      (assert-equal #:expect 1
        #:got (command-count "heks-clipboard.lock")
        #:name "The two are one startup and one lock"))

    (test "A Startup Runs Only When Its Program Is Here"
      ;; The list used to be the author's machine written into everybody's:
      ;; Cloudflare's client, a container service, a password manager, all
      ;; started unconditionally, so a machine without them logged an error at
      ;; every login.  Every optional line now asks the PATH first.
      (assert-true (not (eq? #f (command-containing "command -v emacs")))
        #:name "The editor daemon is asked for before it is started")
      (assert-true (not (eq? #f (command-containing "command -v podman")))
        #:name "So is the container service")
      (assert-equal #:expect #f
        #:got (command-containing "warp")
        #:name "And one person's VPN client is nobody's default")
      (assert-equal #:expect #f
        #:got (command-containing "sudo ")
        #:name "Nothing in the session's startup list asks for a password")
      ;; A machine adds its own programs by replacing the list, not by editing
      ;; this tree: one parameter, and the line that starts it stays conditional.
      (assert-true (not (eq? #f (parameterize ((heks-linux-session-startups
                                                '("my-thing --flag")))
                                  (command-containing
                                   (string-append
                                    "command -v my-thing >/dev/null 2>&1"
                                    " && exec my-thing --flag")))))
        #:name "A machine's own startup is one line in its settings"))

    (test "The Session Starts Sound And The Agent That Asks"
      ;; Nothing else starts either on Void: runit has no per-user supervisor,
      ;; so the session is the manager.  And without an authentication agent
      ;; every elevation a desktop program asks for is refused with nothing on
      ;; screen to answer - which is the machine that cannot install a package
      ;; from a graphical prompt.
      (assert-true (not (eq? #f (command-containing "pipewire")))
        #:name "The sound server is started with the session")
      (assert-true (not (eq? #f (command-containing "wireplumber")))
        #:name "And the policy manager that gives it the machine's devices")
      (assert-true (not (eq? #f (command-containing "pipewire-pulse")))
        #:name "And the PulseAudio door for the programs that still use it")
      (assert-true
        (not (eq? #f (command-containing
                      "polkit-gnome-authentication-agent-1")))
        #:name "And the agent that asks for the password"))

    (test "The Agent Is The Distribution's Own, Found By Path"
      ;; Void's polkit-gnome installs its agent into /usr/libexec, which is not
      ;; on a session's PATH, so a guard that asks the PATH alone skips the agent
      ;; that is installed.  Debian 13 has no polkit-gnome at all - the package
      ;; was removed - and its agent is mate-polkit's.  So the line asks the PATH
      ;; and then each packaged path, checks that the file can run, and launches
      ;; the one it found.
      (let ((command (command-containing "heks-polkit-agent.lock"))
            (gnome "/usr/libexec/polkit-gnome-authentication-agent-1")
            (mate "polkit-mate-authentication-agent-1"))
        (assert-true (not (eq? #f command))
          #:name "The agent's line is there, under the session's lock")
        (assert-true (not (eq? #f (string-contains command gnome)))
          #:name "Void's agent is found where its package puts it, off the PATH")
        (assert-true (not (eq? #f (string-contains command mate)))
          #:name "And Debian's, which is mate-polkit's")
        (assert-true (not (eq? #f (string-contains command "[ -x")))
          #:name "A packaged path is asked whether it can run before it is launched")
        (assert-true (eq? #f (string-contains command "pgrep"))
          #:name "And nothing searches a command line for the agent's own name")))

    (test "The Machine That Runs These Cases Has The Lock They Assert"
      ;; Every one of the locks below is `flock(1)', and the rendered line starts
      ;; its program anyway when flock is not there - a machine without the lock
      ;; is a machine that starts two servers, which is worse than one that
      ;; starts none.  So a suite without flock can neither fail nor pass this:
      ;; it counts what the fallback did.  The pinned shell carries util-linux
      ;; for exactly this, and this case is what says so when it stops.
      (assert-equal #:expect 0
        #:got (status:exit-val (system "command -v flock >/dev/null 2>&1"))
        #:name "flock is on the PATH of the shell that runs the session's lines"))

    (test "The Agent Starts Once, Even When The Compositor Reloads"
      ;; The lock is the dock's and the clipboard's answer: a second launch finds
      ;; it held and starts nothing, while an agent that died leaves it free and
      ;; is started again.  `pgrep -f polkit-gnome-authentication-agent-1' is not
      ;; an answer at all - the launcher's own `sh -c' carries that name.
      (let* ((machine (test-machine "polkit-agent"))
             (command (command-containing "heks-polkit-agent.lock"))
             (release (machine-path machine "tmp/release")))
        (holding-stub machine "polkit-gnome-authentication-agent-1" release)
        (assert-true (not (eq? #f command))
          #:name "The line the session starts is the one under test")
        (run-agent-command machine (string-append command " &"))
        (let ((first (machine-calls-until machine
                                          (lambda (calls)
                                            (>= (length calls) 1))
                                          #:tries 500)))
          (assert-equal #:expect 1 #:got (length first)
            #:name "The first start runs the agent, which keeps its lock"))
        (run-agent-command machine command)
        (let ((calls (machine-calls machine)))
          (assert-equal #:expect 1 #:got (length calls)
            #:name "A reload while the agent lives starts no second agent")
          (assert-equal #:expect "polkit-gnome-authentication-agent-1"
            #:got (and (pair? calls) (car (car calls)))
            #:name "And the agent that ran is the one on the machine's PATH"))
        (release! release)))

    (test "The Sound Stack Starts Once, Even When The Compositor Reloads"
      ;; Every start of the compositor began another PipeWire and another
      ;; WirePlumber, and the two stacks then wanted the same sound card: the
      ;; session manager that lost the card leaves the machine with `Dummy
      ;; Output' and no sound at all.  Each of the three holds its own lock for
      ;; as long as it runs, so a reload starts nothing - and one that died
      ;; leaves its lock free and is started again without the other two.
      (let* ((machine (test-machine "audio"))
             ;; The lock is named per program by the line itself, so the
             ;; prefix is what names it here; the calls below are what prove
             ;; that each of the three is guarded by its own.
             (line (command-containing "heks-audio-"))
             ;; An empty line rather than the crash a `#f' would raise: the
             ;; assertions below are what must say the line is missing.
             (command (or line ""))
             ;; The line waits for the server's socket before it starts the two
             ;; that talk to it; the test binds one, so it does not wait.
             (server (socket AF_UNIX SOCK_STREAM 0))
             (release (machine-path machine "tmp/release")))
        (assert-true (not (eq? #f line))
          #:name "The line the session starts is the one under test")
        (bind server AF_UNIX (machine-path machine "run/pipewire-0"))
        (for-each (lambda (name) (holding-stub machine name release))
                  '("pipewire" "wireplumber" "pipewire-pulse"))
        (run-agent-command machine (string-append command " &"))
        (let ((first (machine-calls-until machine
                                          (lambda (calls)
                                            (>= (length calls) 3))
                                          #:tries 500)))
          (assert-equal #:expect 3 #:got (length first)
            #:name "The first start runs the server and the two that talk to it"))
        (run-agent-command machine command)
        (let ((calls (machine-calls machine)))
          (assert-equal #:expect 3 #:got (length calls)
            #:name "A reload while the stack lives starts no second server")
          (assert-equal #:expect '("pipewire" "pipewire-pulse" "wireplumber")
            #:got (sort (map car calls) string<?)
            #:name "And the three that ran are the server and the two that talk to it"))
        (release! release)))

    (test "Every Startup Line Is A Command The Shell Can Parse"
      ;; A wrapped line is quotes inside quotes, and the one entry that carries
      ;; its own single-quoted words - the welcome message - is what makes the
      ;; escaping worth a test: an unescaped apostrophe there is a greeting that
      ;; never appears and a shell error on the console instead.
      (assert-equal #:expect '()
        #:got (remove shell-parses? (session-startup-programs))
        #:name "The compositor hands each line to sh -c: each one has to parse")
      (assert-true (not (eq? #f (command-containing "'\\''")))
        #:name "The welcome message's quotes are escaped for the wrapper, not dropped"))

    (test "The Portal Answers With A Back End That Works Under Niri"
      ;; GNOME's portal back end is written for a GNOME session and segfaults on
      ;; the first question under Niri on Debian 13, taking every client waiting
      ;; on it with it.  The choice is a file, and this is its content.
      (assert-true (not (eq? #f (string-contains (session-portals-conf)
                                                 "default=gtk")))
        #:name "GTK's back end is the default: it wants a portal host, not a desktop")
      (assert-true (not (eq? #f (string-contains (session-portals-conf)
                                                 "Secret=gnome-keyring")))
        #:name "The secret service is the one a session with no GNOME still has")
      (assert-equal #:expect "niri-portals.conf"
        #:got (session-portals-filename)
        #:name "And the portal reads it under the session's own name"))

    (test "The Session's PATH Reaches What This Tree Installs"
      ;; A bar item that runs `~/.local/bin/heks-system-menu` answers "no such
      ;; file" when the session's PATH does not carry that directory - which is
      ;; what a Debian login hands the session: the distribution's PATH and
      ;; nothing else.
      (assert-true (not (eq? #f (string-contains (session-path-conf)
                                                 "PATH=${HOME}/.local/bin")))
        #:name "The programs this tree installs are on the session's PATH")
      (assert-true (not (eq? #f (string-contains (session-path-conf)
                                                 "${HOME}/.cargo/bin")))
        #:name "And so is what a person installs with cargo")
      (assert-equal #:expect "10-heks-path.conf"
        #:got (session-path-filename)
        #:name "Read from environment.d, where the manager and the session both look"))

    (test "The Dock Starts Under Its Session Lock"
      (let ((start (session-dock-command)))
        (assert-true (not (eq? #f (string-contains start "flock -n ")))
          #:name "A reload must not draw a second dock")
        (assert-true (not (eq? #f (string-contains start "lambdock-session.lock")))
          #:name "The lock is the session's own")
        (assert-true (not (eq? #f (string-contains start " lambdock")))
          #:name "The dock is what the lock guards"))
      (assert-true (not (eq? #f (string-contains (session-dock-command #:wait #t)
                                                 "flock -w 2 ")))
        #:name "A restart queues for the lock the dead dock still holds")
      (assert-equal #:expect #f
        #:got (member "lambdock" (session-startup-programs))
        #:name "The bare dock command is never on the list"))

    (test "A Session Can Ask For No Dock At All"
      ;; The stacking session's bar is a taskbar with the windows on it, so a
      ;; dock beside it is a second place to click the same window.  The dock is
      ;; a keyword on the list rather than a filter at the caller, so a session
      ;; says what it wants and the list stays the one description of a
      ;; desktop.
      (assert-equal #:expect 0
        #:got (count (lambda (command)
                       (and (string? command)
                         (not (eq? #f (string-contains command "lambdock")))))
                     (session-startup-programs #:dock? #f))
        #:name "No command on the list starts the dock")
      (assert-equal #:expect 1
        #:got (count (lambda (command)
                       (and (string? command)
                         (not (eq? #f (string-contains command "lambdock")))))
                     (session-startup-programs))
        #:name "And every other session keeps it"))

    (test "The Password Manager Follows Its Setting"
      (assert-equal #:expect "keepassxc --minimized"
        #:got (parameterize ((heks-linux-password-command "keepassxc")
                             (heks-linux-password-startup-args "--minimized"))
                (session-password-startup))
        #:name "Another manager and its own quiet flag should come through")
      (assert-equal #:expect "keepassxc"
        #:got (parameterize ((heks-linux-password-command "keepassxc")
                             (heks-linux-password-startup-args ""))
                (session-password-startup))
        #:name "A manager with no quiet start should start plainly")
      (assert-true (not (eq? #f (command-containing
                                 (format #f "exec ~a" (heks-linux-password-command)))))
        #:name "The list starts the manager the bar's key glyph opens"))

    (test "The Agent Is The Session's Only Without A User Manager"
      (assert-true (not (eq? #f
                             (member (ssh-agent-session-command)
                                     (session-startup-programs))))
        #:name "Runit has no user manager, so the session starts the agent")
      (assert-equal #:expect (ssh-agent-session-socket)
        #:got (assoc-ref (session-environment) "SSH_AUTH_SOCK")
        #:name "and names the socket the agent listens on")
      (assert-equal #:expect #f
        #:got (parameterize ((init-system 'systemd))
                (member (ssh-agent-session-command)
                        (session-startup-programs)))
        #:name "Systemd's user manager starts it instead")
      (assert-equal #:expect #f
        #:got (parameterize ((init-system 'systemd))
                (assoc-ref (session-environment) "SSH_AUTH_SOCK"))
        #:name "and environment.d exports the socket"))

    (test "The Session Puts Its Own Programs On The PATH"
      ;; Every program this tree generates for the account lives in
      ;; ~/.local/bin and the keys and the menus name them by the bare name, so
      ;; what starts the session has to say where they are - and it has to keep
      ;; the PATH it was handed, or a store's profile disappears at login.
      (let ((wrapper (session-wrapper-script)))
        (assert-true (not (eq? #f (string-contains wrapper "/.local/bin")))
          #:name "The wrapper names the account's own programs")
        (assert-true (not (eq? #f (string-contains wrapper ":$PATH")))
          #:name "and keeps the PATH the session was handed after them")
        (assert-true (not (eq? #f (string-contains wrapper "exec \"$@\"")))
          #:name "The compositor is what it was asked to start")
        (assert-equal #:expect #f
          #:got (assoc-ref (session-environment) "PATH")
          #:name "The compositor's own environment does not replace that PATH")))

    (test "The Session Runs On A Session Bus Of Its Own"
      ;; Void has no user manager and nothing on it starts a session bus, so
      ;; `dbus-update-activation-environment' has no bus to import the display
      ;; into and every program that is started by D-Bus activation - a portal
      ;; host, the keyring - has none to be started on.  The wrapper starts one
      ;; for the session, and leaves a bus that is already there alone: on
      ;; systemd the user manager's bus is the session's.
      (let ((wrapper (session-wrapper-script)))
        (assert-true (not (eq? #f (string-contains wrapper
                                                   "dbus-run-session -- \"$@\"")))
          #:name "The bus is started around the session, under the same wrapper")
        (assert-true (not (eq? #f (string-contains wrapper
                                                   "DBUS_SESSION_BUS_ADDRESS")))
          #:name "A session that already has a bus keeps it")
        (assert-true (not (eq? #f (string-contains wrapper
                                                   "XDG_RUNTIME_DIR:-/nonexistent}/bus")))
          #:name "And so does one whose bus is the socket a user manager listens on")
        (assert-true (not (eq? #f (string-contains wrapper "command -v dbus-run-session")))
          #:name "And a machine without the program starts no bus rather than no session")))

    (test "The Floating Session's Bar Carries The Window List"
      ;; The bar is one program and two files: the tiling session has a dock, so
      ;; a window list in the middle of its bar is the same windows twice.
      (assert-true (not (eq? #f
                             (string-contains (labwc-autostart)
                                              "balkr --config")))
        #:name "LabWC's autostart starts the bar with the stacking file")
      (assert-true (not (eq? #f (command-containing "exec balkr")))
        #:name "Niri's list starts the same program with its default file")
      ;; The question is about the bar's own line, not about every line in the
      ;; list: a surface that renders its settings file is started with the file
      ;; named, and the welcome screen is one of those.
      (assert-equal #:expect #f
        #:got (any (lambda (command)
                     (and (string? command)
                       (not (eq? #f (string-contains command "exec balkr")))
                       (not (eq? #f (string-contains command "--config")))))
                   (session-startup-programs))
        #:name "And the tiling session's bar is started with no arguments at all"))

    (test "A Compositor's Own Programs Stay With It"
      (assert-equal #:expect 0
        #:got (command-count "heks-window-notify")
        #:name "Niri's event watcher is not a desktop program")
      ;; Niri starts xwayland-satellite itself since 25.08, exports DISPLAY for
      ;; the session, and restarts the satellite when it dies.  A second copy
      ;; from the startup list races that one, and the copy niri did not start
      ;; leaves DISPLAY unset - so Rofi under Niri would be an X11 client with no
      ;; server after all.
      (assert-equal #:expect 0
        #:got (command-count "xwayland-satellite")
        #:name "The satellite is the compositor's to start, not the session's"))))

(define (the-wrapper-running)
  (suite "The Wrapper, Executed"
    (test "A Session With No Bus Starts One Around The Command It Was Given"
      ;; The break a substring assertion cannot see: a wrapper that starts the
      ;; bus with the compositor's name only, or that replaces PATH instead of
      ;; prepending to it.  Both leave a session that looks configured.
      (let* ((machine (test-machine "session-bus"))
             (script (render-script! machine "heks-session"
                                     (session-wrapper-script)))
             (command (list "bash" "-c" "printf '%s' \"$PATH\""))
             (run (machine-run machine script command
                               ;; An empty address is no address to the wrapper,
                               ;; and it is the one way to give a case a session
                               ;; with no bus: `env' cannot unset a variable.
                               #:env '("DBUS_SESSION_BUS_ADDRESS=")
                               #:stubs
                               '(("dbus-run-session"
                                  "printf '%s' \"$PATH\"")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The session starts")
        (assert-equal #:expect
          (list (cons "dbus-run-session" (cons "--" command)))
          #:got (machine-calls machine)
          #:name "The bus wraps the command whole, every word of it")
        (assert-true (string-prefix?
                      (format #f "~a/.local/bin:~a/.cargo/bin:"
                              (machine-home machine) (machine-home machine))
                      (cdr run))
          #:name "And the PATH is prepended before it, so the session finds its programs")))

    (test "A Session That Already Has A Bus Starts No Second One"
      ;; On systemd the user manager's bus is the session's, and a second bus
      ;; under it leaves the portals talking to a bus their managers are not on.
      (let* ((machine (test-machine "session-existing-bus"))
             (script (render-script! machine "heks-session"
                                     (session-wrapper-script)))
             (run (machine-run machine script
                               (list "bash" "-c" "printf '%s' \"$PATH\"")
                               #:env '("DBUS_SESSION_BUS_ADDRESS=unix:path=/nonexistent")
                               #:stubs '(("dbus-run-session" "exit 99")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The session starts")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "A session with a bus is left on it")
        (assert-true (string-prefix?
                      (format #f "~a/.local/bin:~a/.cargo/bin:"
                              (machine-home machine) (machine-home machine))
                      (cdr run))
          #:name "The command still ran with the session's own PATH")))))

(define (autostart-driver machine commands)
  "Return the program that starts @var{commands} on @var{machine}.

The commands are rendered into the program the way the launcher renders them, so
a case names programs of its own instead of the desktop's.
  "
  (render-script! machine "autostart"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/session")
                          (format #f
                                  "(use-modules (heks-linux session)) ~
((@ (heks-linux session) session-autostart-main) (command-line) ~
#:commands '~s)"
                                  commands))))

(define* (argv-stub! machine name #:key (status 0))
  "Write a stub called @var{name} that records its arguments, and answer the file.

The log the shared stubs write is not readable here: the autostart starts its
commands at once, so two of them append to that log at the same time and their
words interleave.  A file per program is a question about one command's argv, and
it has one writer.

@var{status} is what the program answers, so a case can play a command that
failed.
  "
  (let ((out (machine-path machine (format #f "argv-~a" name))))
    (stub! machine name
           (format #f "printf '%s\\n' \"$@\" > ~a
exit ~a" out status))
    out))

(define (recorded-argv path)
  "Return the arguments @var{path} recorded, one word per line."
  (if (file-exists? path)
    (remove string-null? (string-split (call-with-input-file path get-string-all)
                                       #\newline))
    '()))

(define (the-autostart-running)
  (suite "The Autostart, Executed"
    (test "Every Command Starts, And The Program Waits For Them"
      ;; The break: an autostart that returns at once, so the compositor's next
      ;; reconfigure finds nothing running and starts a second bar.
      (let* ((machine (test-machine "autostart"))
             (script (autostart-driver machine (list "one --flag" "two")))
             (one (argv-stub! machine "one"))
             (two (argv-stub! machine "two"))
             (run (machine-run machine script '())))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The autostart answers")
        (assert-equal #:expect (list "--flag")
          #:got (recorded-argv one)
          #:name "The first command ran, with the arguments its line spells")
        (assert-equal #:expect '()
          #:got (recorded-argv two)
          #:name "And the second ran, with none of its own")))

    (test "A Command That Fails Does Not Stop The Rest"
      (let* ((machine (test-machine "autostart-failure"))
             (script (autostart-driver machine (list "one" "two")))
             (one (argv-stub! machine "one" #:status 3))
             (two (argv-stub! machine "two"))
             (run (machine-run machine script '())))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The session is not the program that failed: it started")
        (assert-equal #:expect 2
          #:got (length (filter (lambda (path) (file-exists? path))
                                (list one two)))
          #:name "The command after the failing one still ran")))))

(define (spec)
  ;; The session's shape follows the init system, so the suite pins the one the
  ;; target runs; see (veritas unit services-spec) for why.
  (parameterize ((init-system 'runit))
    (veritas-run session-suite (the-wrapper-running) (the-autostart-running))))
