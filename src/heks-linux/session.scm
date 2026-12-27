;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; What a Heks session starts before it is any one compositor.
;;
;; Niri and LabWC are two shapes of the same desktop: one scrolls and tiles, the
;; other stacks and floats.  The shell, the dock, the editor daemon, the
;; container service, the password manager, the dconf writers and the SSH agent
;; are not part of that shape - they are the desktop - so they are listed once
;; here and rendered by whichever compositor is running.
;;
;; What stays with the compositor is what reads its own protocol: Niri's
;; @code{heks-window-notify} consumes @command{niri msg event-stream}, and a
;; stacking session has no such stream to read.

;;; Code:

(define-module (heks-linux session)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux power-menu)
  #:use-module (heks-linux session-start)
  #:use-module (heks-linux upgrade)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux services)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux welcome)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (session-startup-programs
            session-environment
            session-wrapper-filename
            session-wrapper-script
            session-password-startup
            session-clipboard-startup
            session-notification-startup
            session-audio-startup
            session-polkit-startup
            session-environment-import-command
            session-dock-command
            session-installed-command
            session-desktop-commands
            session-shell-fallback-command
            session-launcher-command
            session-lock-command
            session-portals-filename
            session-portals-dir
            session-portals-conf
            session-path-filename
            session-path-dir
            session-path-conf
            install-session-config
            session-start-command
            session-autostart-main
            session-start-dir
            session-start-program
            desktop-restart-command
            emacs-daemon-restart-command)
  ;; The program's name is the module that has its verbs; every startup line this
  ;; module renders names it, so a caller that asks this module for the line asks
  ;; it for the name too.
  #:re-export (session-start-filename))

(define s
  (scriba-auto-logger))

(define (session-password-startup)
  "Return the command that starts the password manager with the session.

It is the machine's @code{heks-linux-password-command} - the same one the bar's
key glyph opens, so the app a click raises is the app this line started - with
@code{heks-linux-password-startup-args} after it.  Those default to 1Password's
@code{--silent}, which keeps the app in the tray instead of in front of you at
login; a manager with no such flag sets them to the empty string, and this
returns the plain command."
  (let ((args (heks-linux-password-startup-args)))
    (if (or (not args) (string-null? (string-trim-both args)))
      (heks-linux-password-command)
      (format #f "~a ~a"
              (heks-linux-password-command)
              args))))

(define* (session-dock-command #:key (wait #f))
  "Return the shell command that starts the dock under its session lock.

Lambdock paints a layer surface and keeps no single-instance lock of its own, so
a second launch draws a second dock over the first.  A compositor runs its
startup list again when its configuration is reloaded, which is why the entry
cannot simply name the program: the launch holds an exclusive @code{flock} for as
long as the dock lives, and the dock inherits the descriptor, so the kernel drops
the lock when it exits.  A reload therefore finds the lock taken and starts
nothing, while a dock that crashed - or that a keybinding killed - leaves it free
and is started again.  The lock file lives in @code{$XDG_RUNTIME_DIR}, so it is
the session and not the machine that gets one dock: it disappears at logout, and
the next session starts its own.

@var{wait} makes the launch queue for the lock for two seconds instead of failing
at once, which is what the restart keybinding wants: the dock it just killed has
not let go of the lock yet at the moment its replacement is spawned."
  (command-line-text
   (if wait
     (list (session-start-filename) "dock" "--wait")
     (list (session-start-filename) "dock"))))

(define (session-clipboard-startup)
  "Return the command that keeps the clipboard history.

hittir's clipboard mode reads cliphist, and cliphist stores nothing unless
@command{wl-paste --watch cliphist store} is running.  A machine without
cliphist uses clipman's own store instead, which is what the fallback bar's
clipboard glyph reads.  One command chooses between the two, under one lock, so
a compositor that re-runs its startup list does not start a second watcher and a
machine with both does not store every copy twice."
  (command-line-text (list (session-start-filename) "clipboard")))

(define (session-notification-startup)
  "Return the command that starts the session's notification daemon.

Gná when the machine has it, mako when it does not - one line, because a session
that starts both has two daemons asking for one name, and the loser is the one a
notification never reaches.  The choice itself is the session program's
@code{notification} verb: it stops a mako that D-Bus activation started before
the session's first line ran, which is what makes gná the daemon on a machine
that carries both."
  (session-installed-command (command-line-text (list (session-start-filename)
                                                      "notification"))))

(define (session-audio-startup)
  "Return the command that starts the session's sound.

PipeWire is three programs and a socket: the server, the session manager that
hands it the machine's devices, and the PulseAudio door for the applications
that still speak that protocol.  Nothing else starts them on Void - runit has no
per-user supervisor, and this tree does not assume systemd - so the session is
their manager: the server first, then the two that talk to it once its socket
answers.  A machine without the server starts nothing and says nothing.

A compositor re-runs its startup list when its configuration is reloaded, so
each of the three holds a lock for as long as it runs, the way the dock and the
clipboard watcher do.  Without one, every reload began a second server and a
second session manager, and the two stacks then ask the same card for its
playback device: the stack that loses it has no sink at all, and @command{wpctl}
calls what is left @samp{Dummy Output} while the program that holds the device
has no sound to play.  One lock per program rather than one for the three,
because a session manager that died is then started again by the next reload
without restarting the server the other two talk to."
  (command-line-text (list (session-start-filename) "audio")))

(define (session-polkit-startup)
  "Return the command that starts the authentication agent.

polkit decides whether an action is allowed; the agent is the dialog that asks a
person for the password which says yes.  Without one, every elevation a desktop
program asks for - installing a package, changing the network, mounting a disk -
is refused with nothing on screen to answer, which is what a machine whose
graphical prompts do nothing is missing.

The program is not the same on every distribution, and it is not always on the
@env{PATH}: Void's @code{polkit-gnome} installs its agent into
@file{/usr/libexec}, and Debian 13 has no @code{polkit-gnome} at all - the
package was removed - so its agent is @code{mate-polkit}'s.  Which one this
machine has is @code{(heks-linux session-start)}'s answer: it asks the @env{PATH}
and then each packaged path, checks that what it found can run, and starts that
same path - a guard that asks only the @env{PATH} skips an agent that is
installed.

A compositor re-runs its startup list when its configuration is reloaded, so the
launch holds a lock for as long as the agent lives, the way the dock and the
clipboard watcher do.  A reload finds it held and starts nothing; an agent that
died leaves it free and is started again.  Reading the process table for the
agent's own name is not an answer - the process that starts it carries that name
in its own argument list."
  (command-line-text (list (session-start-filename) "polkit")))

(define* (session-environment-import-command #:key (variables '()))
  "Return the command that hands D-Bus the environment of the session.

A service started by D-Bus activation does not inherit the environment of the
session: it is started by the bus, out of the activation environment, and a
portal host that cannot find the display is a screenshot dialog that never
appears.  Both sessions start this, because both of them start programs the bus
may raise - the portal among them.

@code{--systemd} is added when a user manager is the one starting services, so
the import lands in the environment that manager hands them; requesting it on a
machine without systemd is not asked of one.

@var{variables} are the names only this compositor publishes, appended to the
four every session has - a tiling session's socket, for instance.  The line is
wrapped in @code{session-installed-command}, so a machine without
the tool starts nothing and says nothing."
  (session-installed-command
   (string-join
    (append (list "dbus-update-activation-environment")
            (if (eq? 'user-manager (user-service-manager))
              (list "--systemd")
              '())
            (list "WAYLAND_DISPLAY" "DISPLAY" "XDG_CURRENT_DESKTOP"
                  "XDG_SESSION_TYPE")
            variables)
    " ")))

(define (session-welcome-command)
  "Return the greeting the session opens with.

@command{heill} draws the welcome screen this tree renders: the manual, the
three chords the desktop is built around, the two pickers and the two places to
go when something is off, each row running the tree's own verb.  It reads the
settings @code{install-welcome-config} writes, so the card is the palette's like
every other surface.

A machine without the collection's programs still gets greeted: the session
sends the notification it has always sent, and heill is what the machines that
have it get instead.  A greeting is not a program, and the second one is one
line."
  ;; The body is one shell word, and it holds words of its own: a greeting is one
  ;; quoted argument per sentence, and the outer quote has to escape them or the
  ;; sentence ends at the first apostrophe.
  (format #f "sh -c ~a"
          (shell-single-quote
           (format #f
                   "if command -v heill >/dev/null 2>&1; then exec ~a; fi; \
exec fyi -i distributor-logo-symbolic ~a ~a"
                   (welcome-command)
                   (shell-single-quote
                    (G_ "Welcome to the Heks-Linux power user session"))
                   (shell-single-quote
                    (G_ "Enter and explore, for the cosmos of computation is\
 yours to command."))))))

;; Both binaries a keybinding restarts are the session's, not a compositor's: the
;; desktop's programs and the editor daemon are on this list, and a second
;; session with the same chords needs the same two commands rather than a copy
;; of them.
(define* (desktop-restart-command #:key (bar-config #f))
  "Return the command that restarts the desktop's own programs.

Each program is a separate process now - the bar, the wallpaper engine, the cards
and the night light - so a restart stops each and starts the ones this machine
has.  The notification daemon is not among them: it is a choice with a backup,
started once per session, and restarting it would throw away the history the
notification centre is for.  A program that is missing is skipped rather
than reported: a machine without the night light should not read an error every
time the desktop is restarted.

@var{bar-config} is the settings file the session started the bar with: a bar
brought back with the other session's file would change shape under a hand that
only asked for a restart - the floating session would lose its window list.  The
path is Bálkr's own directory plus this name, made at restart time, because the
line is rendered on a machine that is not the one that runs it.

@example
(desktop-restart-command)
@result{} \"heks-session-start restart\"
@end example"
  (command-line-text
   (if bar-config
     (list (session-start-filename) "restart" bar-config)
     (list (session-start-filename) "restart"))))

(define (emacs-daemon-restart-command)
  "Return the shell command that (re)starts the editor daemon.

@code{kill-emacs} rather than a signal, because the daemon then takes its own
server socket down and leaves nothing behind for the next start to trip over;
the signal is the fallback for a daemon too wedged to answer
@command{emacsclient} at all.  What it starts is the daemon the session starts,
@code{emacs --daemon}, so the process a keypress brings back is the one the
bridge and the palette picker were talking to before it.

A restart is a restart: the frames and the unsaved buffers the daemon held go
with it."
  (command-line-text (list (session-start-filename) "emacs")))

(define (session-installed-command command)
  "Return @var{command} as a shell line that runs only when its program is here.

A session starts a list of programs, and most of the list is optional: a machine
that never installed the editor's daemon, the container service or a password
manager has nothing to start, and a startup line whose program is missing is an
error in the session's log at every login - which is why a machine somebody else
configured reads as a machine that is broken.  So the first word of the line is
asked for on the PATH first, and a machine without it starts nothing and says
nothing.

The program is the first word rather than a name beside the line, because the
line is what a machine writes in its own settings: one string, one program, no
second spelling to keep in step."
  (let* ((words (string-tokenize command))
         (program (if (pair? words) (car words) command))
         ;; A single-quoted shell string cannot hold a single quote, and the
         ;; lines here do: the welcome message is one, quoted argument per
         ;; sentence.  `'\''` closes the string, escapes the quote and opens it
         ;; again - the one spelling that works inside single quotes.
         (quoted (string-join (string-split command #\') "'\\''")))
    (format #f "sh -c 'command -v ~a >/dev/null 2>&1 && exec ~a'"
            program quoted)))

(define (session-desktop-commands)
  "Return the programs that make the desktop's own surfaces.

The bar, the wallpaper engine, the desktop cards, the night light and the
overlays are five programs now, each with its own settings file.  The session
starts every one of them, and @code{session-installed-command} makes a machine
without one start nothing and say nothing - which is what lets one list be right
on a machine this tree assembled and on one somebody installed a distribution
onto.

AugaLens is the bare daemon: the key HUD, the card a volume or brightness change
asks for and the single instance the lens, the zoom and the picker are forwarded
to.  A compositor re-runs its startup list on a config reload, and a second
daemon is harmless - it finds the first and hands over - where a second bar would
draw a second bar.

The notification daemon is *not* here: it is a choice between gná and mako, so it
is @code{session-notification-startup} and it starts first.  A desktop restart
therefore leaves the daemon alone, and with it the history it keeps."
  '("balkr" "skyla" "gagn" "kveld" "auga-lens"))

(define (session-shell-fallback-command)
  "Return the bar a machine without the collection's own draws.

Waybar carries both distributions and its configuration is rendered from the
same palette: a bar is what a session opens its windows from, so the fallback is
a bar rather than nothing.  It runs only when Bálkr is missing, so a machine
with both does not draw two bars."
  (command-line-text (list (session-start-filename) "bar")))

(define (session-launcher-command)
  "Return the command the session's launcher key runs.

hittir is the launcher this palette was drawn for, and Rofi - which both
distributions carry - is the launcher a machine without it opens.  Rofi speaks
X11 up to 1.7 and Wayland from 2.0, so the session needs an X server for the
Debian 13 package: Niri starts @command{xwayland-satellite} itself since 25.08,
exports @env{DISPLAY} for the session and restarts the satellite when it dies,
so a machine that installed one has the launcher and a machine that did not has
a keybinding that says nothing.  It is the compositor's to start, not this
list's: a second copy started here would be the one that did not export
@env{DISPLAY}."
  (command-line-text (list (session-start-filename) "launcher")))

(define (session-lock-command)
  "Return the command the session's lock key runs.

@command{heks-power lock} locks every output, and which lock screen it starts -
@command{loka}, which verifies the password through PAM, or the
@command{swaylock} a machine without it carries - is settled in
@code{(heks-linux power)} rather than in this line.  The command itself is
@code{(heks-linux power-menu)}'s, beside the menu's Lock row, so a machine cannot
lock with one program from the key and another from the menu.
"
  (command-line-text (power-menu-lock-argv)))

(define (session-portals-filename)
  "Return the name of the file the portal reads its back ends from."
  "niri-portals.conf")

(define session-portals-dir
  (make-parameter (format #f "~a/.config/xdg-desktop-portal"
                          (or (getenv "HOME") "/tmp"))))

(define (session-portals-conf)
  "Return @file{~/.config/xdg-desktop-portal/niri-portals.conf}.

The portal is how a Wayland session answers a screenshot, a file chooser or a
screencast, and the answer is a choice of back end per interface.  GNOME's back
end is the wrong one under Niri: it is written for a GNOME session, and on Debian
13 it segfaults on the first question - taking every client waiting on it with
it, a bar among them.  GTK's back end is the one that works on a compositor with
no desktop environment around it, and the secret service is gnome-keyring's,
which is the one a session with no GNOME still has.

A machine that wants another back end names it here: this file is the portal's,
and it is the only place the choice is made."
  "[preferred]
# The back end every interface uses unless one below names another: GTK's,
# which wants a portal host and not a desktop environment.
default=gtk
# The secret service is gnome-keyring's: the GTK back end has none of its own.
org.freedesktop.impl.portal.Secret=gnome-keyring
# Screenshots and screencasts go through the compositor's own interface, which
# Niri implements.
org.freedesktop.impl.portal.ScreenCast=gnome
org.freedesktop.impl.portal.Screenshot=gnome
")

(define (session-path-filename)
  "Return the name of the environment file that puts the session's PATH right."
  "10-heks-path.conf")

(define session-path-dir
  (make-parameter (format #f "~a/.config/environment.d"
                          (or (getenv "HOME") "/tmp"))))

(define (session-path-conf)
  "Return @file{~/.config/environment.d/10-heks-path.conf}.

A session started by greetd inherits the environment the login put there, which
on a Debian machine is the distribution's PATH and nothing else: the programs
this tree installs under @file{~/.local/bin} - the session menu, the wallpaper
engine, the palette picker - are then not on it, and a bar item that runs one
answers \"no such file\" while the file is right there.  A program installed with
@command{cargo install} lands in the second directory, and Rofi's X11 fallback is
built from source on a distribution that has no package for it.

@env{XDG_DATA_DIRS} gets the two Flatpak installations' @file{exports/share} in
front of it for the same reason, and it is what makes a Flatpak application exist
for the desktop: its @file{.desktop} entry, its icon and its file types live
there.  @file{/etc/profile.d/flatpak.sh} adds them for a login shell, and the
session this tree starts is not one - greetd runs it directly on Void, and on
Debian the user manager starts the session's units - so a launcher built from
@env{XDG_DATA_DIRS} showed no Flatpak application at all.  The directories the
session was handed stay after them, because a store's profile is one of them.

environment.d is read by the user manager and by the session, so this is the one
file both of them see; a machine that needs a third directory adds a file rather
than editing this one."
  "PATH=${HOME}/.local/bin:${HOME}/.cargo/bin:${PATH}
XDG_DATA_DIRS=${HOME}/.local/share/flatpak/exports/share:\\
/var/lib/flatpak/exports/share:${XDG_DATA_DIRS:-/usr/local/share:/usr/share}
")

;; The program's own name is @code{(heks-linux session-start)}'s, where the verbs
;; are: this module renders the launcher and the lines that name it, and both name
;; one program.

(define session-start-dir
  (make-parameter (format #f "~a/.local/bin" (or (getenv "HOME") "/tmp"))))

(define (session-start-program)
  "Return @file{heks-session-start}: the program a session's commands name.

The verbs are @code{(heks-linux session-start)}'s - the sound stack, the
authentication agent, the clipboard, the dock, the launcher, the fallback bar, a
restart of the desktop and of the editor daemon - and each one used to be a shell
sentence in a rendered line: a condition, a lock and a program, with no test that
could read it.

The desktop's programs travel in the launcher expression, because the program on
the machine cannot read this module's settings: a restart stops and starts the
five programs the session started, and the list is this module's."
  (machine-launcher (session-start-filename) "heks-linux session-start"
                    #:form (format #f
                                   "(session-start-main (command-line) ~
#:desktop '~s #:ssh-socket ~s)"
                                   (session-desktop-commands)
                                   (if (eq? 'session (user-service-manager))
                                     (ssh-agent-session-socket)
                                     #f))))

(define (install-session-config)
  "Write the session-wide files: the portal's back ends, the PATH and the program.

They are configuration of the session rather than of any one surface, which is
why they live here: the portal answers for every client in it, the PATH is what
makes the programs under @file{~/.local/bin} reachable from a keybinding, a bar
item and a terminal alike, and @file{heks-session-start} is the program every
startup line names."
  (log-info s "Installing the session's portal, PATH and start program")
  (install-config-file! #:name (session-portals-filename)
                        #:dir (session-portals-dir)
                        #:contents (session-portals-conf))
  (install-config-file! #:name (session-path-filename)
                        #:dir (session-path-dir)
                        #:contents (session-path-conf))
  (install-config-file! #:name (session-start-filename)
                        #:dir (session-start-dir)
                        #:contents (session-start-program)
                        #:perms 493)
  (log-success s "Installed the session's portal, PATH and start program"))

(define* (session-startup-programs #:key (dock? #t) (bar "balkr"))
  "Return the commands every Heks session starts.

The order is the desktop's: the programs that draw its own surfaces - the bar,
the notifications, the wallpaper, the cards and the night light - the dock, then
the programs a machine configured - the editor daemon, the container service, a
password manager - and the one-shot work: user directories, the dconf writers,
the welcome screen.  A compositor appends what it alone can start; it does not
repeat these.

Everything optional is started only when its program is installed: see
@code{session-installed-command}.  That is what makes one list right on a
machine this tree assembled and on one somebody installed a distribution onto -
the second has no editor daemon, no container service and no Cloudflare client,
and says nothing about any of them at login.

The session's own machinery - the sound stack, the authentication agent, the dock,
the clipboard, the fallback bar and the launcher - is one program's verbs:
@code{session-start-program}, whose answer to the question of which agent a
machine has is a list and a lookup rather than a shell sentence.

@var{dock?} is the one part of the list a session leaves out: the floating
session's bar is a taskbar with the desktop's windows on it, and a dock beside it
is a second place to click the same window.

@var{bar} is how that bar is started, and the two sessions start the same
program with two files: the tiling session's bar has no window list in the middle
(the dock holds one), and the floating session's has it - see
@code{balkr-stacking-command}.  It is a command line, not a program name, so the
presence check looks at its first word."
  (append
   ;; The notification daemon first, before anything that can ask for a
   ;; notification: it owns a bus name, and a client that notifies before the
   ;; daemon is up is a client the bus answers with the other daemon.
   (list (session-notification-startup))
   ;; Then the session's own machinery, before the surfaces that draw on it:
   ;; sound, and the dialog that asks for a password when something wants to
   ;; elevate.
   ;; The session's machinery is one program, and every line of it is guarded on
   ;; that program: a machine whose configuration was re-rendered before the
   ;; program was written starts nothing and says nothing, which is what the
   ;; guard is for.  See `session-installed-command'.
   (map session-installed-command
        (list (session-audio-startup)
              (session-polkit-startup)))
   (map session-installed-command
        (cons bar (cdr (session-desktop-commands))))
   ;; A machine without Bálkr still gets a bar; one with it draws nothing here.
   (list (session-installed-command (session-shell-fallback-command)))
   (if dock?
     (list (session-installed-command (session-dock-command)))
     '())
   ;; The clipboard history: cliphist when hittir is there to read it, clipman
   ;; when it is not.  The command chooses under one lock, so a reload does not
   ;; start a second watcher.
   (list (session-installed-command (session-clipboard-startup)))
   (map session-installed-command (heks-linux-session-startups))
   ;; The arrangement the display studio kept, put back on the monitors: the
   ;; file it would be enabled in is rendered here, so a line written by the
   ;; studio is gone at the next install.  The path is one quoted shell word,
   ;; the way the studio writes the same line.
   (list "\"/usr/bin/vindauga\" restore --if-present")
   ;; The account's half of the unattended upgrade: the pins, Guix, Nix, Flatpak
   ;; and the collection's build, once a day, chosen and stamped by the program
   ;; itself - a login is not an upgrade, and four logins are one.
   (list (session-installed-command
          (command-line-text (list (upgrade-filename) "--user" "--daily"))))
   (list (session-installed-command (session-password-startup))
         ;; The greeting is a line of its own already: it chooses between heill
         ;; and the notification in the same sentence, so guarding it on `sh'
         ;; - its first word - was a second shell around the first.
         (session-welcome-command)
         "xdg-user-dirs-update"
         ;; The two writers are launchers in @file{~/.local/bin}, which the
         ;; session's wrapper puts on the PATH: naming the directory and the
         ;; shell that runs them was two ways of saying one thing, and the
         ;; second was wrong the day one of them stopped being Bash.
         "write-gtk-dconf-settings"
         "write-heks-linux-dconf-settings")
   ;; Runit has no per-user supervisor, so the session is the agent's manager.
   (if (eq? 'session (user-service-manager))
     (list (ssh-agent-session-command))
     '())))

(define (session-wrapper-filename)
  "Return the name of the program the login prompt starts a session through."
  "heks-session")

(define (session-wrapper-script)
  "Return the wrapper a session is started through.

It exists for two lines: the @env{PATH}, and the session bus.  Every program this
tree generates for the account lives in @file{~/.local/bin} - the capture stack,
the palette picker, the dconf writers, the bar's menus, the window watcher - and
the bindings, the menus and the bar name them by the bare name.
@file{~/.config/environment.d} puts that directory on the @env{PATH} where a user
manager reads it, and Void has none, so the session itself has to.

The bus is there for the same reason.  systemd starts a user bus as part of
starting a user; runit starts nothing of the sort, so on Void a session handed to
greetd has no session bus at all: every program started by D-Bus activation - a
portal host, the keyring - has none to be started on, and
@command{dbus-update-activation-environment}, which is how the session tells D-Bus
where the display is, answers that it cannot connect.  @command{dbus-run-session}
starts one and ends it with the session, and it is only started when there is no
bus to be found: the address, or the socket a user manager's bus listens on.
Both are checked because a systemd session often leaves the address unset and
lets every client default to @file{$XDG_RUNTIME_DIR/bus} - and a second bus under
that one would leave the session's D-Bus clients, the portal among them, talking
to a bus their managers are not on.

Both are why this is a wrapper and not a value in the compositor's own
environment block: a compositor's @code{environment} is a list of literals, so
writing the whole @env{PATH} there would replace the one the session was handed,
and a machine whose store puts its own tools on the @env{PATH} - a guix or nix
profile, a toolchain somebody exported - would lose them the moment they logged
in.  This prepends two directories to whatever @env{PATH} it inherited and leaves
the rest alone, and it is a shell, where @code{$PATH} is still a variable rather
than a string somebody typed.

@code{~/.cargo/bin} is beside @file{.local/bin} because a program installed with
@command{cargo install} lands in the second directory, which is the same pairing
@code{session-path-conf} makes for the machines that have a user manager.

@env{XDG_DATA_DIRS} is the wrapper's for the same reason as the PATH, and it is
the half a Flatpak application needs: its @file{.desktop} entry, its icon and
its file type live in the installation's @file{exports/share}, and a session
that never read @file{/etc/profile.d/flatpak.sh} - which a greetd session does
not - has no Flatpak application in its launcher at all.  The two installations
are named here rather than asked of @command{flatpak --installations} the way
that profile script does, because this file runs before anything in the session
and must not start a program to find two paths."
  "#!/bin/sh
# ====== Heks-Linux session ======
#
# auto-generated file, DO NOT EDIT!
#
# The login prompt starts a session through this program: it puts the account's
# own programs on the PATH and hands the compositor the arguments it was given.
# It prepends and does not replace, so a PATH the session already had - a store's
# profile, a toolchain somebody exported - is still there inside the session.
#
# So is XDG_DATA_DIRS, which is where a Flatpak installation publishes its
# desktop entries, its icons and its file types: a session that never read
# /etc/profile.d/flatpak.sh does not have them.
#
# The session also gets a D-Bus session bus when it does not have one, because
# runit starts none and a session without one has no portals.

PATH=\"$HOME/.local/bin:$HOME/.cargo/bin:$PATH\"
export PATH

XDG_DATA_DIRS=\"$HOME/.local/share/flatpak/exports/share:\\
/var/lib/flatpak/exports/share:${XDG_DATA_DIRS:-/usr/local/share:/usr/share}\"
export XDG_DATA_DIRS

if [ -z \"${DBUS_SESSION_BUS_ADDRESS:-}\" ] \\
   && [ ! -S \"${XDG_RUNTIME_DIR:-/nonexistent}/bus\" ] \\
   && command -v dbus-run-session >/dev/null 2>&1; then
    exec dbus-run-session -- \"$@\"
fi

exec \"$@\"
")

(define (session-environment)
  "Return the environment variables a Heks session exports.

The agent's socket is the one variable the session has to name: a user manager
expands the environment file on systemd, and a session that starts the agent
itself (runit) has to tell its programs where it listens.  The @env{PATH} is
not here: it is the wrapper's, @code{session-wrapper-script}, because a
compositor's environment block can only replace it and the session was handed
one already.

The other three are hittir's companion lookup: its session menu, its
notification toggle and its night-light toggle resolve the program they need as
@code{$HASP_BIN}, @code{$CHIME_BIN} and @code{$DUSK_BIN}.  Those variables still
carry the collection's older program names, so the session points them at the
programs that do the work now - loka, Gná and kveld.  They are exported on both
init systems, because they are the desktop's contract rather than a manager's.

@env{XCURSOR_THEME} and @env{XCURSOR_SIZE} are here for the same reason: the
compositor draws the cursor it is given in its own block, and every client that
draws its own - GTK, Qt, Electron, an X11 window through XWayland - reads the
pair from its environment.  One line here is what makes the pointer the same
size and shape on both sides of a window border, and it is written once so a
surface that has its own file cannot end up agreeing with one and not the
other."
  (append
   (if (eq? 'session (user-service-manager))
     (list (cons "SSH_AUTH_SOCK" (ssh-agent-session-socket)))
     '())
   (list (cons "XCURSOR_THEME" (get-cursor-theme (heks-linux-palette)))
         (cons "XCURSOR_SIZE" (get-cursor-size (heks-linux-palette)))
         (cons "HASP_BIN" "loka")
         (cons "CHIME_BIN" "gna")
         (cons "DUSK_BIN" "kveld"))))

;; ===========================================
;; Starting the session's programs
;; ===========================================

;; The programs a session starts are lines of shell - a command, its arguments,
;; and the occasional `|| true' - so each one is handed to a shell of its own,
;; which is what the rendered autostart script's `&' did.
(define (session-start-command command)
  "Start @var{command} as a child of this process and return its pid.

The child is a @command{sh} running @var{command}, and it inherits this process's
standard streams: a session's programs write where the session writes, which is
the compositor's log.  A shell that cannot start answers 127 rather than leaving
a child that never ran.

@example
(session-start-command \"balkr\")
@end example"
  (force-output)
  (let ((pid (primitive-fork)))
    (if (zero? pid)
      (begin
        (catch #t
               (lambda () (execlp "sh" "sh" "-c" command))
               (lambda arguments (exit 127)))
        (exit 127))
      pid)))

(define* (session-autostart-main args #:key
                                 (commands (session-startup-programs))
                                 (port (current-output-port)))
  "Start every command of @var{commands}, then wait for them, and exit 0.

@var{args} is @code{(command-line)} and is not read.

The wait is the program's reason to exist.  A compositor runs its autostart again
on every reconfigure, and a session with one autostart process that lives as long
as the programs it started is a session that does not start its bar twice.  The
wait is on each child in turn, which is what a shell's @code{wait} does: it
returns when the last of them is gone.

@var{commands} travels in the launcher, because the list is built from this
module's settings and from the compositor's own bar command.

@example
(session-autostart-main '(\"autostart\"))
@end example"
  (let ((pids (map session-start-command commands)))
    (for-each (lambda (pid)
                ;; A child somebody else already collected - a compositor that
                ;; reaped it, a signal - is not an error here: the question is
                ;; whether the rest are still running.
                (catch #t
                       (lambda () (waitpid pid))
                       (lambda arguments #f)))
              pids)
    (when port (force-output port))
    (exit 0)))

;;; session.scm ends here
