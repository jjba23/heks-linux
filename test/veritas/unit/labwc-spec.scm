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
  #:use-module (heks-linux labwc)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux services)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux user-settings)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (holds? text fragment)
  "Return #t when @var{text} contains @var{fragment}."
  (if (string-contains text fragment) #t #f))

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
    (test "The Terminal Chord Survives The Second Session"
      (assert-true (holds? (format #f "~s" (map (lambda (binding)
                                                  (cdr (assq 'key binding)))
                                                (labwc-bindings)))
                           "W-t")
        #:name "Mod+t opens a terminal here too"))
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
                    "W-C-w" "W-C-e" "W-S-/" "W-S-g" "W-S-r"
                    "W-x" "W-S-x" "W-S-/"))))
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
    (test "The Floating Session Keeps Niri's Chords"
      (let ((keys (map (lambda (binding) (cdr (assq 'key binding)))
                       (labwc-bindings))))
        (for-each (lambda (key)
                    (assert-true (and (member key keys) #t)
                      #:name (format #f "~a is bound here too" key)))
                  '("W-/" "W-S-e" "W-S-t" "W-S-i" "W-C-b"
                    "C-M-g" "C-M-r" "W-Escape" "W-S-space"
                    "W-Page_Down" "W-Page_Up"
                    "W-S-Page_Down" "W-S-Page_Up"
                    "C-M-Left" "C-M-Right" "C-M-Up" "C-M-Down"
                    "C-M-S-Left" "C-M-S-Right" "C-M-S-Up" "C-M-S-Down"
                    "W-minus" "W-equal" "W-S-minus" "W-S-equal"
                    "W-d" "A-Space" "W-S-d" "W-S-a" "W-S-h"))))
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
      (assert-true (holds? (labwc-autostart) "exec balkr")
        #:name "The bar is started")
      (assert-equal #:expect 1
        #:got (length (filter (lambda (line)
                                (and (not (string-prefix? "#" line))
                                  (holds? line "exec balkr")))
                              (string-split (labwc-autostart) #\newline)))
        #:name "A bar started twice is two bars")
      ;; This session needs one bar for the desktop, not two: Bálkr keeps the
      ;; window list here, so a dock beside it is a
      ;; second place to click the same window.
      (assert-equal #:expect 0
        #:got (length (filter (lambda (line)
                                (and (not (string-prefix? "#" line))
                                  (holds? line "lambdock")))
                              (string-split (labwc-autostart) #\newline)))
        #:name "And the dock is not started here at all"))
    (test "Autostart Starts The Shared Desktop"
      (assert-true (holds? (labwc-autostart) "emacs --daemon")
        #:name "The editor daemon starts with this session too")
      (assert-true (holds? (labwc-autostart) "podman system service")
        #:name "So does the container service")
      (assert-true (holds? (labwc-autostart) (heks-linux-password-command))
        #:name "So does the password manager")
      (assert-true (holds? (labwc-autostart) (ssh-agent-session-command))
        #:name "A session without a user manager starts the agent")
      (assert-true (holds? (parameterize ((labwc-extra-startups '("my-program")))
                             (labwc-autostart))
                           "my-program &")
        #:name "A machine can add its own startup")
      (assert-equal #:expect 0
        #:got (length (filter (lambda (line)
                                (and (not (string-prefix? "#" line))
                                  (holds? line "heks-window-notify")))
                              (string-split (labwc-autostart) #\newline)))
        #:name "Niri's event watcher stays with Niri"))
    (test "The Environment Names The Bar's Desktop"
      ;; The floating session wears the same bar as the tiling one; no
      ;; session-specific preset variable is exported any more.
      (assert-true (holds? (labwc-environment) "XDG_CURRENT_DESKTOP")
        #:name "The session says which desktop it is")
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
