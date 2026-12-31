;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux greeter).
;;
;; There is one prompt and it is a terminal program: the tests say so about the
;; package list, about the command greetd runs, and about the two files greetd
;; and tuigreet read - the session, and the way the prompt looks.  Both files are
;; TOML, so the tests look for the tables the programs read rather than for a
;; substring of a template.

;;; Code:

(define-module (veritas unit greeter-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? text line)
  "Return #t when @var{text} has @var{line} in it."
  (not (eq? #f (string-contains text line))))

(define (package-cases)
  (suite "The Greeter's Packages"
    (test "The Prompt Is A Terminal Program And The Daemon That Runs It"
      (assert-equal #:expect '("greetd" "tuigreet")
        #:got greeter-packages
        #:name
        "No compositor and no toolkit: a machine without a GPU can still be logged into"))
    (test "Greetd Starts The Terminal Prompt On The Session"
      (assert-equal #:expect (format #f "tuigreet --cmd \"~a niri\""
                                     greeter-session-wrapper)
        #:got (greeter-command)
        #:name
        "The session is passed as one argument, so a name with a space stays one name"))))

(define (prompt-cases)
  (suite "The Prompt's Own File"
    (test "Tuigreet Reads It Where The Package Looks"
      (assert-equal #:expect "/etc/tuigreet/config.toml"
        #:got greeter-config-path
        #:name "The path is the program's, not this tree's"))
    (test "The Prompt Says Where It Is And What Time It Is"
      (let ((config (greeter-config)))
        (assert-true (contains? config "[display]")
          #:name "There is a display table")
        (assert-true (contains? config "show_time = true")
          #:name "The clock is on")
        (assert-true (contains? config "time_format =")
          #:name "In a format that fits a console")
        (assert-true (contains? config "custom_title = \"Heks GNU/Linux\"")
          #:name "The box is named after the system it logs into")
        (assert-true (contains? config "greeting = ")
          #:name "And greets the person typing")
        (assert-true (contains? config "battery = true")
          #:name "A laptop is told its charge, and a machine without one draws nothing")))
    (test "It Remembers What Was Typed Last Time"
      (let ((config (greeter-config)))
        (assert-true (contains? config "[remember]")
          #:name "There is a table for what is remembered")
        (assert-true (contains? config "username = true")
          #:name "The last user is in the field before the first keypress")
        (assert-true (contains? config "session = true")
          #:name "And the last session chosen with F2 survives to the next boot")
        (assert-true (contains? config "user_session = true")
          #:name "Remembered per user, which is what a machine with two people wants")))
    (test "The Prompt Asks For One Session, And Only Once"
      ;; tuigreet 0.11.0 and 0.11.1 send two session requests when a remembered
      ;; name and a user menu holding one eligible account are both enabled:
      ;; greetd refuses the second with "a session is already being configured",
      ;; tuigreet cancels the session it already had, and the prompt reports an
      ;; authentication failure on every boot before anybody types anything.
      ;; One request is the fix, so the user menu is not enabled here.
      (let ((config (greeter-config)))
        (assert-true (not (contains? config "\n[user_menu]"))
          #:name
          (string-append "There is no user list table beside the remembered "
                         "name: the prompt asks for one session"))
        (assert-true (contains? config "\n[remember]")
          #:name "The remembered name is the request the prompt makes")))
    (test "The Password Is Typed With Feedback"
      (let ((config (greeter-config)))
        (assert-true (contains? config "[secret]")
          #:name "There is a table for the secret")
        (assert-true (contains? config "mode = \"characters\"")
          #:name "One character per keystroke, so a count can be seen")))
    (test "The Prompt Takes A Console's Width And Not The Whole Screen"
      (let ((config (greeter-config)))
        (assert-true (contains? config "[layout]")
          #:name "There is a table for the shape of the box")
        (assert-true (contains? config "width = 60")
          #:name "Narrower than the 80 columns a console usually has, so the box floats")))
    (test "Every Component Tuigreet Can Colour Is Coloured"
      ;; The palette is the one the wizards are drawn with - green ink on a dark
      ;; screen with a warm title - and a colour name tuigreet cannot read is
      ;; dropped in silence, so every name here is one it knows.
      (let ((config (greeter-config)))
        (assert-true (contains? config "[theme]")
          #:name "There is a table for the colours")
        (for-each (lambda (component)
                    (assert-true (contains? config (format #f "~a = \"" component))
                      #:name (format #f "~a has a colour" component)))
                  '("container" "border" "text" "title" "greet"
                    "time" "prompt" "input" "action" "button"))))
    (test "The Backdrop Is Not Animated"
      (assert-true (not (contains? (greeter-config) "[background]"))
        #:name "An animation is a CPU the machine logging in may not have to spare"))
    (test "The File Says That It Is Generated"
      (assert-true (contains? (greeter-config) "DO NOT EDIT")
        #:name "A hand edit is a change the next render overwrites"))
    (test "A File An Older Tuigreet Cannot Read Is Still A Prompt"
      ;; tuigreet ignores keys it does not know, and greetd's `--cmd' is on the
      ;; command line rather than in this file: a prompt with an unreadable
      ;; config is plainer, not absent.
      (assert-true (contains? (greeter-command) "--cmd")
        #:name "The session is greetd's argument, not tuigreet's file"))))

(define (config-cases)
  (suite "The greetd Configuration"
    (test "The Prompt Takes One Terminal And Runs One Command"
      (let ((config (greetd-config)))
        (assert-true (contains? config "[terminal]")
          #:name "There is a terminal table")
        (assert-true (contains? config "vt = 1")
          #:name "The prompt is on the first virtual terminal")
        (assert-true (contains? config "[default_session]")
          #:name "There is a default session")
        (assert-true (contains? config "command = \"tuigreet")
          #:name "The command is the terminal prompt itself, not a script in front of it")
        (assert-true (contains? config "user = \"_greeter\"")
          #:name "And it runs as the account Void's package creates")))
    (test "An Installed Machine Is Not Logged In Behind Its Own Back"
      (assert-true (not (contains? (greetd-config) "[initial_session]"))
        #:name "No session starts before the prompt by default"))
    (test "A Live Image Logs Its Own User In"
      (let ((config (parameterize ((greeter-autologin-user "heks"))
                      (greetd-config))))
        (assert-true (contains? config "[initial_session]")
          #:name "The live user is started before the greeter")
        (assert-true (contains? config "user = \"heks\"")
          #:name "And it is the account the image creates")))
    (test "A Machine That Logs In By Itself Gets The Same Table Anywhere"
      ;; The installer, the setup and a live medium all write this table into a
      ;; config.toml, so it is rendered once, here, and they carry its text.
      (assert-equal #:expect #f
        #:got (greetd-autologin-table #:user #f)
        #:name "Nobody named is no session before the prompt")
      (let ((table (greetd-autologin-table #:user "joe")))
        (assert-true (contains? table "[initial_session]")
          #:name "The table greetd reads for a session it starts unauthenticated")
        (assert-true (contains? table
                                (format #f "command = \"~a\"" (greeter-session)))
          #:name "Runs the session the prompt's default is")
        (assert-true (contains? table "user = \"joe\"")
          #:name "As the account it names, so no password is asked")
        (assert-true (not (contains? table "tuigreet"))
          #:name "The prompt is not in it: nothing asks, so nothing draws")
        (assert-true (contains? (parameterize ((greeter-autologin-user "joe"))
                                  (greetd-config))
                                table)
          #:name "And greetd-config writes this table rather than a second copy")))
    (test "The File Says That It Is Generated"
      (assert-true (contains? (greetd-config) "DO NOT EDIT")
        #:name "A hand edit is a change the next render overwrites"))
    (test "A Command With Quotes Stays One TOML String"
      ;; tuigreet passes the session to itself as one argument, and the inner
      ;; quotes have to survive TOML's own escaping or greetd runs a different
      ;; command from the one this module rendered.
      (let ((expected (format #f "command = \"tuigreet --cmd \\\"~a niri\\\"\""
                              greeter-session-wrapper)))
        (assert-true (contains? (greetd-config) expected)
          #:name "The escaped quotes are in the file greetd reads")))))

(define (session-list-cases)
  (suite "The Session List"
    (test "Two Sessions, And The Prompt Offers Both"
      (assert-equal #:expect '("Heks Niri" "Heks LabWC")
        #:got (map car greeter-sessions)
        #:name "The tiling session and the floating one"))
    (test "The Default Session Is The First Row"
      ;; greetd's `--cmd' is the session behind the prompt when nobody picks
      ;; another one, and the list is what F3 shows: one source for both, or a
      ;; machine whose default is not in its own list.
      (assert-equal #:expect (cadr (car greeter-sessions))
        #:got (greeter-session)
        #:name "The command behind the prompt is a row of the list"))
    (test "Each Entry Names The Command That Works Here"
      ;; niri's own entry says `Exec=niri-session', and niri-session looks for a
      ;; service manager to hand the session to: with neither of the two it
      ;; knows it prints "No systemd or dinit detected, please use niri
      ;; --session instead" and exits, so a session picked from the prompt would
      ;; end where it started.
      ;;
      ;; The flag it names is not the answer either, on the machine this tree
      ;; renders for: `niri --session' freezes the console on Void - the version
      ;; and config lines stay on screen, the keyboard is held by a compositor
      ;; that never painted, and the terminal cannot be reached again (niri
      ;; issue 2448, reported on Void with greetd and tuigreet, twice).  Plain
      ;; `niri' on the same machine starts and logs in.  What the flag did is the
      ;; session's now: the bus in `heks-session' and the desktop's own
      ;; environment in the generated config.
      (let ((entries (greeter-session-entries)))
        (assert-equal #:expect '("heks-niri.desktop" "heks-labwc.desktop")
          #:got (map car entries)
          #:name
          "The prompt's own files, not the packages' - an entry of theirs is not ours to fix")
        (for-each (lambda (entry)
                    (assert-true (contains? (cdr entry) "[Desktop Entry]")
                      #:name (format #f "~a is a desktop entry" (car entry)))
                    (assert-true (contains? (cdr entry) "Type=Application")
                      #:name (format #f "~a is an application" (car entry)))
                    (assert-true (contains? (cdr entry) "TryExec=")
                      #:name
                      (format #f "~a can be greyed out when its compositor is missing"
                              (car entry))))
                  entries)
        (assert-true (contains? (assoc-ref entries "heks-niri.desktop")
                                (format #f "Exec=~a niri"
                                        greeter-session-wrapper))
          #:name "Niri is started through the wrapper, with no flag in front of it")
        (assert-true (contains? (assoc-ref entries "heks-labwc.desktop")
                                (format #f "Exec=~a labwc"
                                        greeter-session-wrapper))
          #:name "LabWC is the compositor itself, behind the same wrapper")
        (assert-equal #:expect 0
          #:got (count (lambda (session)
                         (not (eq? #f (string-contains (cadr session)
                                                       "--session"))))
                       greeter-sessions)
          #:name "No session carries --session, which freezes a Void console")))
    (test "The Entry Lives Where A Prompt Reads It"
      ;; tuigreet runs as the greeter's account, with a home under /var/lib, so
      ;; an entry in a person's ~/.local/share is an entry no prompt can see.
      (assert-equal #:expect "/usr/share/wayland-sessions"
        #:got greeter-session-dir
        #:name "The system's session directory, which answers F3")
      (assert-true (contains? (greeter-session-entry (car greeter-sessions))
                              "DesktopNames=niri")
        #:name
        (string-append "And the desktop names itself, so the portals and the toolkit "
                       "know which session they are in")))
    (test "The File Says That It Is Generated"
      (assert-true (contains? (greeter-session-entry (car greeter-sessions)) "DO NOT EDIT")
        #:name "A hand edit is a change the next render overwrites"))))

;; ==== A machine's settings file ====
;;
;; The login behaviour is the part of this module a machine is most likely to
;; want its own answer to: whether a session starts without a password once the
;; disk is open, which session that is, and which console the prompt takes.  The
;; file is read when the module is loaded - that is what makes every render pick
;; it up - so a case reloads the module with $XDG_CONFIG_HOME pointing at a
;; scratch directory and reads what the prompt renders afterwards.  The previous
;; environment and the tree's own settings are back in the unwind, so a case
;; cannot leave its settings on the module for the next one.

(define scratch-counter 0)

(define (scratch-config-directory name)
  "Return a fresh @env{XDG_CONFIG_HOME} no other case renders into."
  (set! scratch-counter (+ scratch-counter 1))
  (format #f "/tmp/heks-greeter-spec-~a/~a-~a" (getpid) name scratch-counter))

(define (reload-greeter!)
  "Load (heks-linux greeter) again, settings file and all."
  (reload-module (resolve-module '(heks-linux greeter))))

(define (with-greeter-settings name contents thunk)
  "Call @var{thunk} with @code{greeter-settings.scm} holding @var{contents}.

@var{contents} is written under a scratch @env{XDG_CONFIG_HOME} - nothing is
written when it is @code{#f} - and the module is loaded again, so the file is
read the way a render reads it."
  (let ((dir (scratch-config-directory name)))
    (with-environment (list (cons "XDG_CONFIG_HOME" dir))
      (lambda ()
        (when contents
          (ensure-directory-tree! (format #f "~a/heks-linux" dir))
          (call-with-output-file (format #f "~a/heks-linux/greeter-settings.scm"
                                         dir)
                                 (lambda (port) (display contents port))))
        (reload-greeter!)
        (thunk)))
    ;; The module read the file it was pointed at, so it is loaded again with
    ;; the directory this case found.
    (reload-greeter!)))

(define (settings-cases)
  (suite "The Prompt A Machine's Settings File Renders" #:concurrent? #f
    (test "A Machine With No Settings File Gets The Tree's Prompt"
      (with-greeter-settings
       "no-file"
       #f
       (lambda ()
         (let ((config (greetd-config)))
           (assert-true (contains? config "[terminal]")
             #:name "There is still a terminal table")
           (assert-true (contains? config "vt = 1")
             #:name "On the first console, which is the default")
           (assert-true (contains? config
                                   (format #f "command = \"tuigreet --cmd \\\"~a niri\\\"\""
                                           greeter-session-wrapper))
             #:name "The tiling session is still the one behind the prompt")
           (assert-true (not (contains? config "[initial_session]"))
             #:name "And no session starts before it")))))
    (test "A Settings File Decides The Console And The Session"
      ;; Both halves of what a machine overrides about the login: which console
      ;; the prompt takes, and which session greetd starts behind it.
      (with-greeter-settings
       "session-and-vt"
       "(greeter-vt 3)\n(greeter-session \"labwc\")\n"
       (lambda ()
         (let ((config (greetd-config)))
           (assert-true (contains? config "vt = 3")
             #:name "The console is the machine's")
           (assert-true (contains? config "command = \"tuigreet --cmd \\\"labwc\\\"\"")
             #:name "And so is the session greetd starts behind the prompt")))))
    (test "The Session A Machine Starts Before The Prompt Is Its Own Setting"
      ;; The one line that decides whether a machine asks for a password beyond
      ;; the disk's: a settings file is where that choice belongs, because a
      ;; hand-written /etc/greetd/config.toml is a file the next render replaces.
      (with-greeter-settings
       "autologin"
       "(greeter-autologin-user \"heks\")\n"
       (lambda ()
         (let ((config (greetd-config)))
           (assert-true (contains? config "[initial_session]")
             #:name "A machine that names an account starts a session before the prompt")
           (assert-true (contains? config "user = \"heks\"")
             #:name "The account is the one the file names")))))))

(define (spec)
  ;; Sequential, and not for speed: the settings cases load the module again with
  ;; $XDG_CONFIG_HOME pointing at a directory of their own, and the prompt every
  ;; other case renders comes from that module's parameters - two cases at once
  ;; would each read the other's machine.
  (veritas-run #:concurrent? #f
    (package-cases) (prompt-cases) (session-list-cases) (config-cases)
    (settings-cases)))
