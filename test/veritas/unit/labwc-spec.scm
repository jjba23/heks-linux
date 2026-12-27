;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux labwc): the floating session's five files.
;;
;; Every one of them is read by a program that fails when it is wrong - an XML
;; file that is not XML is a menu that does not open, an autostart that starts
;; the bar twice draws it twice - so the tests pin the shape of each file and the
;; one policy that is this project's: floating windows by default, decorations in
;; the palette's colours.

;;; Code:

(define-module (veritas unit labwc-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux keybindings)
  #:use-module (heks-linux labwc)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux services)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux user-settings)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (holds? text fragment)
  "Return #t when @var{text} contains @var{fragment}."
  (if (string-contains text fragment) #t #f))

(define (environment-value name)
  "Return what the session's @file{environment} gives @env{NAME}, or @code{#f}.

The file is one @code{KEY=value} per line, so the value is what follows the
name on its own line: a variable written twice is two lines, which is what the
cases about one cursor count."
  (let ((line (find (lambda (line)
                      (holds? line (string-append name "=")))
                    (string-split (labwc-environment) #\newline))))
    (and line (substring line (+ 1 (string-length name))))))

(define (section-of text open close)
  "Return the part of @var{text} from @var{open} through @var{close}, or #f.

The file is one long line, so a section is the only way to say \"this block, and
no other\": half of what the file writes twice - a shadow, a corner radius - is
only telling when it is the block it was meant for."
  (let ((start (string-contains text open)))
    (and start
      (let ((end (string-contains text close start)))
        (and end (substring text start (+ end (string-length close))))))))

(define (rc-suite)
  (suite "rc.xml"
    (test "The Document Is XML"
      (assert-true (holds? (labwc-rc-xml) "<?xml version=")
        #:name "The file starts with an XML declaration")
      (assert-true (holds? (labwc-rc-xml) "<labwc_config>")
        #:name "The document names the program's root element")
      (assert-true (holds? (labwc-rc-xml) "</labwc_config>")
        #:name "The document is closed"))
    (test "The Tree Escapes What It Prints"
      (parameterize ((labwc-sans-font "Work & Co"))
        (assert-true (holds? (labwc-rc-xml) "<name>Work &amp; Co</name>")
          #:name "A font name is data, not markup"))
      (assert-true (holds? (labwc-rc-xml)
                           "<action name=\"Execute\"><command>kitty</command></action>")
        #:name "Execute takes its command as a child element"))
    (test "The Session States Its Policy"
      (assert-true (holds? (labwc-rc-xml) "<theme>")
        #:name "The theme is named")
      (assert-true (holds? (labwc-rc-xml) "<policy>")
        #:name "The placement policy is stated"))
    (test "The Palette Paints The Decorations"
      (assert-true (holds? (labwc-themerc)
                           (get-color (labwc-palette) 'background))
        #:name "The window background is the palette's"))
    (test "Every Binding Is Complete"
      (assert-true (if (every (lambda (binding)
                                (and (assq 'key binding)
                                  (assq 'cmd binding)
                                  (assq 'desc binding)))
                              (labwc-bindings))
                     #t #f)
        #:name "A binding is a chord, an action and a description"))
    (test "The Table's CUA Layout Is The File"
      ;; The chords are not chosen here: `(heks-linux keybindings)' holds one
      ;; table with a chord per layout, and this session reads the CUA one.  So
      ;; every row the table gives it is a keybind in the file, and every keybind
      ;; in the file is a row - a chord added in either half is a finding.
      (let ((rc (labwc-rc-xml))
            (table (map (lambda (row) (labwc-chord (cdr (assq 'chord row))))
                        (keybindings-for 'labwc))))
        (assert-equal #:expect '()
          #:got (remove (lambda (key)
                          (holds? rc (format #f "key=\"~a\"" key)))
                        table)
          #:name "Every key the table gives this session is in the file")
        (assert-equal #:expect (length table)
          #:got (length (labwc-bindings))
          #:name "And the file has no key the table did not give it")))
    (test "The Session Has The Chords The Other One Has"
      ;; The two sessions are one desktop managed two ways: a person switching
      ;; between them should not lose the media keys, the restarts, the capture
      ;; or the reference the tiling session has.  What cannot follow is the
      ;; tiling verbs themselves - a stacking compositor has no columns to
      ;; consume or expel - so this is not the whole list, it is the half that
      ;; means the same in both.
      (let ((keys (map (lambda (binding) (cdr (assq 'key binding)))
                       (labwc-bindings))))
        (for-each (lambda (key)
                    (assert-true (and (member key keys) #t)
                      #:name (format #f "~a is bound here too" key)))
                  '("XF86AudioPlay" "XF86AudioPrev" "XF86AudioNext"
                    "W-C-w" "W-C-e" "W-S-slash" "W-S-g" "W-S-r"
                    "W-x" "W-S-x"))))
    (test "Every Desktop Has A Key"
      ;; Four desktops with no chord to reach three of them is four desktops and
      ;; one, and the scroll on the desktop is not a thing anybody finds: the
      ;; numbered chords go there, and the shifted ones take the window along.
      (let ((rc (labwc-rc-xml)))
        (assert-true (holds? rc "<action name=\"GoToDesktop\" to=\"2\"")
          #:name "Super+2 goes to the second desktop")
        (assert-true (holds? rc "<action name=\"SendToDesktop\" to=\"3\"")
          #:name "Super+Shift+3 takes the window with it")
        (assert-equal #:expect 4
          #:got (length (labwc-desktops))
          #:name "And the desktops the file declares are the ones with a key")))
    (test "The Keyboard Follows The Machine"
      (assert-true (holds? (parameterize ((labwc-keyboard-layout "nl"))
                             (labwc-environment))
                           "XKB_DEFAULT_LAYOUT=nl")
        #:name "The layout is exported where LabWC reads it")
      (assert-true (holds? (parameterize ((labwc-caps-to-ctrl? #t))
                             (labwc-environment))
                           "XKB_DEFAULT_OPTIONS=ctrl:nocaps")
        #:name "Caps to Ctrl is composed into the options"))
    (test "The Input Devices Follow The Desktop's Setting"
      (assert-true (holds? (parameterize ((labwc-natural-scroll? #t))
                             (labwc-rc-xml))
                           "<naturalScroll>yes</naturalScroll>")
        #:name "Natural scrolling reaches libinput")
      (assert-true (holds? (labwc-rc-xml) "<tap>yes</tap>")
        #:name "Tapping is on"))
    (test "The Pad Is The Machine's, Not The Tree's"
      ;; A laptop's pad is the one device a person feels all day, and LabWC's
      ;; libinput block is the only place its feel is decided.  What the file
      ;; writes with nothing set has to be the block it always wrote - a machine
      ;; that changes nothing must get the same file - and a machine that does
      ;; change one gets it spelled the way LabWC parses it: `buttonAreas' and
      ;; `onbutton' are the man page's words, and an enum without a spelling of
      ;; its own (`default') writes no element at all, because LabWC logs an
      ;; unknown value and keeps the device's own answer anyway.
      (assert-equal #:expect
        (string-append "<libinput>"
                       "<device category=\"touchpad\">"
                       "<naturalScroll>no</naturalScroll>"
                       "<tap>yes</tap>"
                       "<tapAndDrag>yes</tapAndDrag>"
                       "<disableWhileTyping>yes</disableWhileTyping>"
                       "</device>"
                       "<device category=\"non-touch\">"
                       "<naturalScroll>no</naturalScroll>"
                       "</device>"
                       "</libinput>")
        #:got (section-of (labwc-rc-xml) "<libinput>" "</libinput>")
        #:name "With nothing set, the devices are the ones the file always had")
      (assert-equal #:expect "<tap>no</tap>"
        #:got (parameterize ((labwc-tap? #f))
                (section-of (labwc-rc-xml) "<tap>" "</tap>"))
        #:name "Turning tapping off writes no, which is how LabWC spells off")
      (assert-equal #:expect "<tapAndDrag>no</tapAndDrag>"
        #:got (parameterize ((labwc-tap-and-drag? #f))
                (section-of (labwc-rc-xml) "<tapAndDrag>" "</tapAndDrag>"))
        #:name "So does tap-and-drag")
      (assert-equal #:expect "<disableWhileTyping>no</disableWhileTyping>"
        #:got (parameterize ((labwc-disable-while-typing? #f))
                (section-of (labwc-rc-xml)
                            "<disableWhileTyping>"
                            "</disableWhileTyping>"))
        #:name "And disable-while-typing")
      (assert-equal #:expect "<clickMethod>buttonAreas</clickMethod>"
        #:got (parameterize ((labwc-click-method 'button-areas))
                (section-of (labwc-rc-xml) "<clickMethod>" "</clickMethod>"))
        #:name "The click method is written in LabWC's own spelling")
      (assert-equal #:expect "<clickMethod>none</clickMethod>"
        #:got (parameterize ((labwc-click-method 'none))
                (section-of (labwc-rc-xml) "<clickMethod>" "</clickMethod>"))
        #:name "And no click is a method LabWC has")
      (assert-equal #:expect #f
        #:got (parameterize ((labwc-click-method 'default))
                (string-contains (labwc-rc-xml) "<clickMethod>"))
        #:name "while `default' writes nothing: it is not a value LabWC parses")
      (assert-equal #:expect "<scrollMethod>onbutton</scrollMethod>"
        #:got (parameterize ((labwc-scroll-method 'on-button-down))
                (section-of (labwc-rc-xml) "<scrollMethod>" "</scrollMethod>"))
        #:name "Scrolling on a button keeps LabWC's one-word spelling")
      (assert-equal #:expect "<scrollMethod>twofinger</scrollMethod>"
        #:got (parameterize ((labwc-scroll-method 'two-finger))
                (section-of (labwc-rc-xml) "<scrollMethod>" "</scrollMethod>"))
        #:name "So does two-finger scrolling")
      (assert-equal #:expect #f
        #:got (parameterize ((labwc-scroll-method 'default))
                (string-contains (labwc-rc-xml) "<scrollMethod>"))
        #:name "and the device's own method is written as nothing")
      (assert-equal #:expect "<pointerSpeed>0.35</pointerSpeed>"
        #:got (parameterize ((labwc-accel-speed 0.35))
                (section-of (labwc-rc-xml) "<pointerSpeed>" "</pointerSpeed>"))
        #:name "The acceleration is LabWC's pointerSpeed, as a number")
      (assert-equal #:expect #f
        #:got (string-contains (labwc-rc-xml) "<pointerSpeed>")
        #:name "and is written only when a machine sets it")
      (assert-equal #:expect "<accelProfile>flat</accelProfile>"
        #:got (parameterize ((labwc-accel-profile 'flat))
                (section-of (labwc-rc-xml) "<accelProfile>" "</accelProfile>"))
        #:name "A flat acceleration curve is one of the two LabWC has")
      (assert-equal #:expect #f
        #:got (parameterize ((labwc-accel-profile 'default))
                (string-contains (labwc-rc-xml) "<accelProfile>"))
        #:name "while `default' writes nothing at all"))
    (test "The Decorations Follow The Desktop's Setting"
      (assert-true (holds? (parameterize ((labwc-client-side-decorations? #t))
                             (labwc-rc-xml))
                           "<decoration>client</decoration>")
        #:name "Client-side decorations are the default")
      (assert-true (holds? (parameterize ((labwc-client-side-decorations? #f))
                             (labwc-rc-xml))
                           "<decoration>server</decoration>")
        #:name "And a machine that turns them off gets server-side ones"))
    (test "The Theme Carries The Palette's Icons, Shadows And Switcher"
      (assert-true (holds? (labwc-rc-xml)
                           (format #f "<icon>~a</icon>"
                                   (get-icon-theme (labwc-palette))))
        #:name "The icon theme is the palette's")
      (assert-true (holds? (labwc-rc-xml) "<dropShadows>yes</dropShadows>")
        #:name "Windows cast a shadow")
      (assert-true (holds? (labwc-rc-xml) "<windowSwitcher")
        #:name "The compositor's own switcher is configured"))
    (test "The Applications Open The Way Niri Opens Them"
      (assert-true (holds? (parameterize ((labwc-maximized-apps '("firefox")))
                             (labwc-rc-xml))
                           "identifier=\"firefox\"")
        #:name "A maximized application is named in a window rule")
      (assert-true (holds? (parameterize ((labwc-maximized-apps '("firefox")))
                             (labwc-rc-xml))
                           "Maximize")
        #:name "And the rule maximizes it")
      (assert-true (holds? (parameterize ((labwc-fullscreen-apps '("mpv")))
                             (labwc-rc-xml))
                           "ToggleFullscreen")
        #:name "A fullscreen application is opened fullscreen")
      (assert-true (holds? (parameterize ((labwc-private-apps '("1password")))
                             (labwc-rc-xml))
                           "skipTaskbar=\"yes\"")
        #:name "A private application is kept out of the taskbar")
      (assert-true (holds? (parameterize ((labwc-private-apps '("1password")))
                             (labwc-rc-xml))
                           "skipWindowSwitcher=\"yes\"")
        #:name "And out of the switcher"))
    (test "The Verbs Both Sessions Have Are Bound In Both"
      ;; What the two sessions share is the table's `sessions' field, not a list
      ;; somebody keeps by hand: a binding that says both sessions bind it is in
      ;; both files, and one that says otherwise is in the one it names.
      (let ((niri (map (lambda (row) (chord-label (cdr (assq 'chord row))))
                       (keybindings-for 'niri)))
            (labwc (map (lambda (row) (chord-label (cdr (assq 'chord row))))
                        (keybindings-for 'labwc)))
            (shared (filter-map (lambda (keybinding)
                                  (and (memq 'niri (keybinding-sessions keybinding))
                                    (memq 'labwc (keybinding-sessions keybinding))
                                    (list (keybinding-id keybinding)
                                          (map chord-label
                                               (keybinding-chords
                                                keybinding 'emacs))
                                          (map chord-label
                                               (keybinding-chords
                                                keybinding 'cua)))))
                                keybindings)))
        (assert-true (not (null? shared))
          #:name "The two sessions do share verbs")
        (for-each (lambda (entry)
                    (for-each (lambda (chord)
                                (assert-true (and (member chord niri) #t)
                                  #:name (format #f "~a: ~a is bound in the tiling session"
                                                 (car entry) chord)))
                              (list-ref entry 1))
                    (for-each (lambda (chord)
                                (assert-true (and (member chord labwc) #t)
                                  #:name (format #f "~a: ~a is bound in the floating session"
                                                 (car entry) chord)))
                              (list-ref entry 2)))
                  shared)))
    (test "The Window Switcher Is The Compositor's"
      (let* ((bindings (labwc-bindings))
             (tab (find (lambda (binding)
                          (equal? "W-Tab" (cdr (assq 'key binding))))
                        bindings))
             (cmd (cdr (assq 'cmd tab))))
        (assert-true (and (list? cmd) (eq? 'action (car cmd)))
          #:name "W-Tab runs a LabWC action")
        (assert-true (holds? (format #f "~s" cmd) "NextWindow")
          #:name "W-Tab cycles windows, not hittir")))))

(define (theme-suite)
  (suite "themerc-override"
    (test "The Accent Follows The Palette"
      (assert-true (holds? (labwc-themerc)
                           (get-color (labwc-palette) 'primary))
        #:name "The accent is the palette's primary")
      (assert-true (holds? (labwc-themerc) "window.active.title.bg.color:")
        #:name "The active title has a colour"))
    (test "Radius And Gap Are Parameters"
      (parameterize ((labwc-corner-radius 12)
                     (labwc-gap 8))
        (assert-true (holds? (labwc-rc-xml) "<cornerRadius>12</cornerRadius>")
          #:name "The radius is rendered")
        (assert-true (holds? (labwc-rc-xml) "<gap>8</gap>")
          #:name "The gap is rendered")))))

(define (session-files-suite)
  (suite "Session files"
    (test "The Menu Is XML"
      (assert-true (holds? (labwc-menu-xml) "<menu id=")
        #:name "The menu is an XML document with a root menu")
      (assert-true (holds? (labwc-menu-xml) "<item label=")
        #:name "The menu offers entries"))
    (test "Autostart Starts The Bar Once"
      (assert-equal #:expect 1
        #:got (length (filter (lambda (command) (holds? command "exec balkr"))
                              (labwc-autostart-commands)))
        #:name "The bar is started once: a bar started twice is two bars")
      ;; This session needs one bar for the desktop, not two: Bálkr keeps the
      ;; window list here, so a dock beside it is a second place to click the
      ;; same window.
      (assert-equal #:expect 0
        #:got (length (filter (lambda (command) (holds? command "lambdock"))
                              (labwc-autostart-commands)))
        #:name "And the dock is not started here at all")
      ;; The floating session runs the same desktop as the tiling one, so the
      ;; overlays' daemon - the key HUD and the card a volume change asks for -
      ;; starts here too, once.
      (assert-equal #:expect 1
        #:got (length (filter (lambda (command)
                                (holds? command "exec auga-lens"))
                              (labwc-autostart-commands)))
        #:name "And the overlays' daemon is started once, as the tiling session starts it"))
    (test "Autostart Starts The Shared Desktop"
      (assert-true (any (lambda (command)
                          (holds? command "dbus-update-activation-environment"))
                        (labwc-autostart-commands))
        #:name "The session hands D-Bus its environment, as Niri's does")
      (assert-true (any (lambda (command) (holds? command "WAYLAND_DISPLAY"))
                        (labwc-autostart-commands))
        #:name "Including the display a portal needs before it is asked for")
      (assert-true (not (any (lambda (command) (holds? command "lambdock"))
                             (labwc-autostart-commands)))
        #:name "And starts no dock: the bar is this session's window list")
      (assert-true (any (lambda (command) (holds? command "emacs --daemon"))
                        (labwc-autostart-commands))
        #:name "The editor daemon starts with this session too")
      (assert-true (any (lambda (command) (holds? command "podman system service"))
                        (labwc-autostart-commands))
        #:name "So does the container service")
      (assert-true (any (lambda (command)
                          (holds? command (heks-linux-password-command)))
                        (labwc-autostart-commands))
        #:name "So does the password manager")
      (assert-true (any (lambda (command)
                          (holds? command (ssh-agent-session-command)))
                        (labwc-autostart-commands))
        #:name "A session without a user manager starts the agent")
      (assert-true (parameterize ((labwc-extra-startups (list "my-program")))
                     (and (member "my-program" (labwc-autostart-commands)) #t))
        #:name "A machine can add its own startup")
      (assert-equal #:expect 0
        #:got (length (filter (lambda (command)
                                (holds? command "heks-window-notify"))
                              (labwc-autostart-commands)))
        #:name "Niri's event watcher stays with Niri")
      ;; The floating session is arranged with the studio as the tiling one is,
      ;; and the kept arrangement is what a login puts back - both sessions start
      ;; the same restore, because the list it lives in is the desktop's.
      (assert-true (any (lambda (command)
                          (holds? command
                                  "\"/usr/bin/vindauga\" restore --if-present"))
                        (labwc-autostart-commands))
        #:name "And the studio puts the arrangement it kept back at login"))
    (test "The Environment Names One Cursor For Every Client"
      ;; LabWC hands the session its environment before the first client
      ;; starts, which is the one place an XWayland window and a toolkit that
      ;; never reads GTK's settings file are told which pointer to draw.  The
      ;; pair comes from the palette and the settings, not from this module, so
      ;; the floating session and the tiling one draw the same cursor.
      (assert-equal #:expect (get-cursor-theme (labwc-palette))
        #:got (environment-value "XCURSOR_THEME")
        #:name "The theme is the palette's DMZ set")
      (assert-equal #:expect (get-cursor-size (labwc-palette))
        #:got (environment-value "XCURSOR_SIZE")
        #:name "and the size is the session's setting")
      (assert-equal #:expect 1
        #:got (count (lambda (line)
                       (holds? line "XCURSOR_THEME="))
                     (string-split (labwc-environment) #\newline))
        #:name "The theme is written once, not once per block that carries it")
      (assert-equal #:expect 1
        #:got (count (lambda (line)
                       (holds? line "XCURSOR_SIZE="))
                     (string-split (labwc-environment) #\newline))
        #:name "And so is the size"))

    (test "The Environment Names The Bar's Desktop"
      ;; The floating session wears the same bar as the tiling one; no
      ;; session-specific preset variable is exported any more.
      (assert-true (holds? (labwc-environment) "XDG_CURRENT_DESKTOP")
        #:name "The session names itself")
      (assert-true (holds? (labwc-environment) "XDG_SESSION_TYPE=wayland")
        #:name "And says what it is drawing on, as the tiling session does")
      (assert-true (not (holds? (labwc-environment) "WHELK_PRESET"))
        #:name "The bar is configured by its own settings file, not by a preset"))
    (test "The Environment Carries The Session's Variables"
      (assert-true (holds? (labwc-environment)
                           (format #f "SSH_AUTH_SOCK=~a"
                                   (ssh-agent-session-socket)))
        #:name "The agent's socket is exported before the first client")
      (assert-true (parameterize ((init-system 'systemd))
                     (not (holds? (labwc-environment) "SSH_AUTH_SOCK")))
        #:name "Systemd's environment.d owns it there"))
    (test "The Entry Is The Prompt's, Not This Home's"
      ;; A prompt lists system files, and its account cannot read a person's
      ;; home: the session entry belongs to (heks-linux greeter).  What this
      ;; module writes is the compositor's five files and no entry.
      (assert-equal #:expect 0
        #:got (length (filter (lambda (text) (holds? text "[Desktop Entry]"))
                              (list (labwc-rc-xml)
                                    (labwc-themerc)
                                    (labwc-menu-xml)
                                    (labwc-environment)
                                    (labwc-autostart))))
        #:name "None of the five files is a session entry"))))

(define (spec)
  ;; LabWC's environment follows the init system; the suite pins the target's.
  (parameterize ((init-system 'runit))
    (veritas-run
      (rc-suite)
      (theme-suite)
      (session-files-suite))))
