;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The login prompt: greetd, and the one program it starts.
;;
;; That program is @code{tuigreet}, a login box drawn out of text on a console.
;; greetd authenticates, tuigreet draws the fields and reads the keyboard, and
;; that is the whole dependency story: no GPU, no EGL, no Vulkan, no compositor
;; and no toolkit stand between a person and their own machine.  The prompt this
;; replaced was a GTK window under @command{cage}, and a machine whose graphics
;; wlroots could not drive had no prompt at all - greetd restarts a prompt that
;; ends, so the screen was the same renderer errors over and over.  A prompt
;; that draws no window cannot fail that way.
;;
;; It is keyboard-only, which is what the trade costs: there is no user list to
;; click, and the arrows and Enter do the moving.  The remembered name, the
;; asterisks over a typed password, the clock and the colours are tuigreet's own
;; settings, in a file of its own.
;;
;; The keyboard is the console keymap the kernel loaded, not the XKB layout the
;; session runs with: tuigreet draws on a virtual terminal and libxkbcommon is
;; not in the picture.  A machine whose console keymap is not the layout in
;; front of it types its password on the wrong keys.
;;
;; greetd owns the first virtual terminal, so Void's getty for it has to be
;; stopped or two programs write to one console - and a text prompt is also the
;; thing that keeps the other consoles honest: @kbd{Ctrl+Alt+F4} is a plain
;; login, with a shell, on a machine whose session will not start.  That is not
;; a second display manager; it is the getty Void installed.
;;
;; The session behind the prompt is @command{niri}, not @command{niri-session}
;; and not @command{niri --session}.  @command{niri-session} is the wrapper for
;; systemd and dinit, and Void runs runit.  The flag niri documents for what is
;; left - @code{--session}, which imports the environment and starts niri's
;; D-Bus services itself - stops on Void after its version and config lines:
;; nothing is painted, the console keeps the last thing it printed and cannot be
;; reached again (niri issue 2448, reported twice on Void with greetd and
;; tuigreet).  Plain @command{niri} starts and logs in on the same machine.
;;
;; So the three things the flag does are the session's here, where a machine can
;; see them: @file{heks-session} starts a session bus for a machine that has no
;; user manager to start one, and the generated config exports the desktop and
;; the session type and imports the display into the D-Bus activation
;; environment.
;;
;; Two files are rendered here.  @file{/etc/greetd/config.toml} is which
;; program runs and where; @file{/etc/tuigreet/config.toml} is what it looks
;; like.  They are rendered here rather than in the image module because a
;; machine that was installed by hand wants the same two: the image writes them
;; into the chroot, and a running Void box writes them in place.
;;
;; Which session runs once the disk is open is the machine's decision and not
;; this tree's: a live image starts one without asking, an installed machine
;; asks, and a machine that wants its session up before the prompt says so in
;; @file{$XDG_CONFIG_HOME/heks-linux/greeter-settings.scm} - the console the
;; prompt takes, the session greetd starts and whether a session starts before
;; it.  It is a settings file rather than a hand-written
;; @file{/etc/greetd/config.toml} because the render replaces that file: a line
;; typed into it is a line the next render has never heard of.
;;
;;; Code:

(define-module (heks-linux greeter)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux identity)
  #:use-module (heks-linux prelude)
  #:export (greeter-user
            greeter-vt
            greeter-autologin-user
            greeter-sessions
            greeter-session
            greeter-session-wrapper
            greeter-session-dir
            greeter-session-filename
            greeter-session-entry
            greeter-session-entries
            greeter-packages
            greeter-command
            greeter-config
            greeter-config-path
            greetd-autologin-table
            greetd-config
            greetd-config-path))

;; The account greetd runs the greeter as.  Void's greetd package creates
;; @code{_greeter} with the video group and a home under @file{/var/lib}, so
;; this is the name that already exists on the machine.
(define greeter-user
  (make-parameter "_greeter"))

;; The virtual terminal greetd takes over.  One, because the greeter is the
;; first thing the machine shows and the kernel's own console is behind it.
(define greeter-vt
  (make-parameter 1))

;; A user to log in without asking, or @code{#f}.  A live image sets it so the
;; desktop is on screen when the medium finishes booting; an installed machine
;; leaves it off and gets the prompt.
(define greeter-autologin-user
  (make-parameter #f))

;; The sessions this tree offers, as rows of @code{(NAME COMMAND DESKTOP
;; WHAT-IT-IS)}.  The prompt lists them, so this is where they are decided: a
;; session that is not here is a session a person cannot reach with F3, however
;; well its configuration renders.
;;
;; The commands are the ones that work on runit, and that is the whole reason
;; the list is this tree's rather than the packages': niri ships
;; @file{niri.desktop} with @code{Exec=niri-session}, and @command{niri-session}
;; is a shell script that looks for a service manager to hand the session to -
;; with neither of the two it knows, it prints "No systemd or dinit detected,
;; please use niri --session instead" and exits.  A session picked from the
;; prompt would end where it started.
;;
;; The flag that message names is not the answer on Void either: with
;; @code{--session} niri stops after its version and config lines and holds the
;; console, while the same machine starts plain @command{niri} and logs in (niri
;; issue 2448).  What the flag is for is the session's now - the bus in
;; @code{session-wrapper-script}, the environment in the generated config - so
;; the command here is the compositor and nothing in front of it.
;;
;; Both commands are this tree's session wrapper: it puts the account's own
;; programs on the PATH and then hands the compositor its arguments, which is the
;; one thing a compositor's own environment block cannot do - it can only replace
;; the PATH the session was handed.  See `session-wrapper-script'.
(define greeter-session-wrapper
  "/usr/local/bin/heks-session")

(define greeter-sessions
  `(("Heks Niri" ,(format #f "~a niri" greeter-session-wrapper)
     "niri" "The scrollable tiling session")
    ("Heks LabWC" ,(format #f "~a labwc" greeter-session-wrapper)
     "labwc" "The floating session")))

;; The session behind the prompt when nobody picks another one: the first row,
;; so the default and the list cannot disagree.  A parameter, because which
;; session starts after the disk passphrase is the machine's answer rather than
;; this tree's - see the settings file named at the end of this module.
(define greeter-session
  (make-parameter (cadr (car greeter-sessions))))

;; Where a prompt reads the sessions from.  tuigreet runs as the greeter's
;; account, with a home of its own under @file{/var/lib}, so an entry in a
;; person's @file{~/.local/share/wayland-sessions} is an entry no prompt can
;; see: this directory is the one that answers F3.
(define greeter-session-dir
  "/usr/share/wayland-sessions")

(define (greeter-session-filename session)
  "Return the file name @var{session} is listed under.

The name is this tree's - @code{heks-niri.desktop} - rather than the one the
package would use, because the entry is not the package's: it names a command
the package does not.  A file of its own also means an upgrade cannot quietly
put the other one back; see @code{image-sessions-core-service} for the half that
takes the packages' entries away."
  (format #f "heks-~a.desktop" (caddr session)))

(define (greeter-session-entry session)
  "Return one session's @file{.desktop} file, as text.

@var{session} is a row of @code{greeter-sessions}.  @code{TryExec} is what a
display manager greys the entry out by, and @code{DesktopNames} is the name the
session announces to the portals and the toolkit, so it is the desktop's own -
@code{niri}, @code{labwc} - and not this tree's."
  (format #f "# ~a: a session the prompt lists
#
# auto-generated file, DO NOT EDIT!
#
# Read by tuigreet, which lists every .desktop file in
# /usr/share/wayland-sessions and starts the one picked with that file's own
# Exec line.  The command is the one that works on runit; see
# (heks-linux greeter) for why it is not the package's.

[Desktop Entry]
Type=Application
Name=~a
Comment=~a
Exec=~a
TryExec=~a
DesktopNames=~a
"
          heks-name
          (car session)
          (cadddr session)
          (cadr session)
          (caddr session)
          (caddr session)))

(define (greeter-session-entries)
  "Return the sessions the prompt lists, as @code{(FILENAME . CONTENTS)} pairs.

The image renders them into the payload, so the medium and the installed system
offer the same list, and the build's readiness check asks for each one by the
name this returns."
  (map (lambda (session)
         (cons (greeter-session-filename session)
               (greeter-session-entry session)))
       greeter-sessions))

;; greetd authenticates and tuigreet draws: a prompt that needs neither a
;; compositor nor a toolkit is a prompt a machine without a GPU still has.
(define greeter-packages
  '("greetd" "tuigreet"))

;; The command greetd runs for the prompt.  `--cmd' is the session behind the
;; prompt and nothing else is passed here: everything about how the prompt looks
;; lives in greeter-config, where a key tuigreet does not know is ignored instead
;; of being an option it refuses to start with.
;;
;; The session is an argument rather than the module's first row read once: a
;; medium whose default is not this tree's usual session - the Debian one, where
;; niri is not a package and cannot be - names its own, and a default session that
;; is not installed is a login that fails.
(define* (greeter-command #:optional (session (greeter-session)))
  "Return the command greetd runs the prompt with, for @var{session}."
  (format #f "tuigreet --cmd ~s" session))

(define greetd-config-path
  "/etc/greetd/config.toml")

(define greeter-config-path
  "/etc/tuigreet/config.toml")

(define (greeter-config)
  "Return @file{/etc/tuigreet/config.toml}, as text.

What the prompt looks like, kept out of greetd's file because it is the prompt's
own business: the clock, the greeting, the last user's name, the user list, the
asterisks, the width of the box and its colours.  tuigreet ignores a key it does
not know, so this file is a preference an older tuigreet reads the parts of it
that it can - which is why the session is not in here but on greetd's command
line.

The palette is the one the wizards are drawn with: green ink on a dark screen
with a warm title, the same colour the medium and the installer use.  An
animated backdrop is available - @code{[background] kind = \"matrix\"} or
\"doom\", with @kbd{F4} to switch it while the prompt is up - and it is off on
purpose: the machine at a login prompt is a machine that has not started
anything yet, and an animation is the one thing that would be running.

@code{battery} draws a charge indicator on a machine that has a battery and
nothing on one that does not.

There is no @code{[user_menu]} table, and its absence is the fix for a prompt
that reported an authentication failure on every boot before anybody typed
anything.  tuigreet 0.11.0 and 0.11.1 answer both a remembered name and a user
menu holding one eligible account by sending two session requests; greetd
refuses the second with \"a session is already being configured\", tuigreet
cancels the session it already had, and what is left is a cancelled
authentication and its error on the screen.  A prompt asks for one session, so
it gets one: the remembered name stays - it is the older of the two, and it is
what puts the account in the field before the first keypress - and the menu
waits for a tuigreet whose two paths cannot both run.  A machine with several
accounts types the name it wants, and the field is editable."
  (serialize-toml
   (list (format #f
                 "# ~a: the login prompt's own file
#
# auto-generated file, DO NOT EDIT!
#
# Read by tuigreet, which greetd starts on the first console.  Keys this tuigreet
# does not know are ignored, so the prompt stays a prompt.  The session behind it
# is greetd's, in /etc/greetd/config.toml.
#
# F2 edits the session command, F3 lists the sessions, F12 turns the machine off
# or restarts it, and F4 paints a backdrop.
#
# There is no [user_menu] table here on purpose: tuigreet 0.11.0 and 0.11.1 send
# two session requests when a remembered name and a user menu with one eligible
# account are both enabled, greetd refuses the second one, and the prompt reports
# an authentication failure on every boot because of it.  The name is remembered
# instead, which is one request."
                 heks-name)
         (cons 'display
               (list (cons 'show_time #t)
                     (cons 'time_format "%a %d %b %H:%M")
                     (cons 'custom_title heks-name)
                     (cons 'greeting "Log in to your machine")
                     (cons 'battery #t)))
         (cons 'remember
               '((username . #t)
                 (session . #t)
                 (user_session . #t)))
         (cons 'secret '((mode . "characters")))
         (cons 'layout
               '((width . 60)
                 (window_padding . 2)
                 (container_padding . 2)
                 (prompt_padding . 1)))
         (cons 'theme
               '((container . "black")
                 (border . "green")
                 (text . "white")
                 (title . "yellow")
                 (greet . "green")
                 (time . "green")
                 (prompt . "green")
                 (input . "white")
                 (action . "yellow")
                 (button . "green"))))))

(define* (greetd-autologin-table #:key (user (greeter-autologin-user))
                                 (session (greeter-session)))
  "Return the @code{[initial_session]} table that logs @var{user} in, or @code{#f}.

A session greetd starts before the prompt authenticates nobody, so this is the
one line that makes a machine boot into its desktop without asking for a
password.  @var{user} is the account it logs in as - the default is
@code{greeter-autologin-user}, and @code{#f} there is a machine that asks.

The table is text rather than data because two programs write it: this module
into a config the build renders, and @file{heks-setup} into the one of a machine
that answered afterwards.  One spelling, so a machine's file cannot depend on
which of the two asked.

@example
(greetd-autologin-table #:user \"joe\")
@end example"
  (and user
    (string-trim-right
     (serialize-toml
      (list (cons 'initial_session
                  (list (cons 'command session)
                        (cons 'user user)))))
     #\newline)))

(define* (greetd-config #:key (user (greeter-user)) (session (greeter-session)))
  "Return @file{/etc/greetd/config.toml}, as text.

greetd reads three tables: the terminal it takes over, the session that is the
prompt, and - when a machine wants one - the session that starts before it.
The comment at the top says the file is generated because it is: the next
render replaces it.

@var{user} and @var{session} are arguments because both are the distribution's:
Void's greetd package creates @code{_greeter} and Debian's creates
@code{_greetd}, and a file that names the other one is a prompt that does not
start; the session behind the prompt is the one that is installed, which is not
the same on a medium that can carry niri and one that cannot."
  (let ((autologin (greetd-autologin-table #:session session)))
    (serialize-toml
     (append (list (format #f
                           "# ~a: the login prompt
#
# auto-generated file, DO NOT EDIT!
#
# Rendered by heks-linux.  The prompt is tuigreet, and the session behind it is
# ~a."
                           heks-name session)
                   (cons 'terminal (list (cons 'vt (greeter-vt))))
                   (cons 'default_session
                         (list (cons 'command (greeter-command session))
                               (cons 'user user))))
             (if autologin
               (list
                "# The session that starts before the prompt: a machine that logs
# in without a password names its account here, and the prompt is what a person
# sees when that session ends."
                autologin)
               '())))))

;; The machine's own answer about the login: the console the prompt takes, the
;; session greetd starts and the session that starts before it.  Read at load,
;; so every render of these files sees the machine's settings rather than the
;; tree's defaults.
;;
;; A render piped straight out of Guile - the hand install in the manual, which
;; tees this file into /etc - wants @env{SCRIBA_LOG_LEVEL=error}: the loader's
;; debug lines go to the error port, and anything a log wrote to standard output
;; would be a line at the top of a TOML file that greetd does not start.
(load-local-overrides '(heks-linux greeter) 'greeter-settings)
