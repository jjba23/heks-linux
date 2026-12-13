;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The second session: LabWC, where windows float and the compositor is quiet.
;;
;; Niri is a scrollable tiling compositor and the official path; that is a
;; decision about how a desktop should feel, not a claim that it is the only way
;; to feel.  A machine that runs three windows at a time, or a person who drags
;; things where they belong, wants the other shape: a stacking compositor where a
;; new window opens where it opens and stays there until it is moved.  LabWC is
;; that compositor - wlroots, Openbox's configuration vocabulary, one process and
;; no shell of its own.
;;
;; This module renders the session's five files, in the same shape as every other
;; module here: the keybindings are data, the theme is derived from the palette,
;; and the whole thing is a function of parameters.  What a prompt lists is not
;; one of them: that entry is a system file read by an account that cannot see
;; this home, so (heks-linux greeter) owns the list and the command it runs.
;; It is the same desktop around the compositor - Bálkr for the bar, hittir for
;; the launcher, Lambdock for the dock, Kitty and Emacs on the same keys - so
;; switching sessions changes how windows are managed and nothing else.
;;
;; It is honest about its testing: the spec asserts the text a LabWC release
;; would parse - well-formed XML, a key that names an action LabWC has, a theme
;; key that exists - and the configuration has since been read by a real LabWC
;; (0.20, headless backend): what that caught was a `<windowSwitcher>' in
;; `<core>', where LabWC does not look for it, and a `CloseMenu' action that no
;; LabWC release has ever had, neither of which the text of the file could show.
;; A session on a screen is still the test this module cannot run for you.
;;
;;; Code:

(define-module (heks-linux labwc)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (sxml simple)
  #:use-module (heks-linux balkr)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux keybindings)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux session)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (labwc-config-dir
            labwc-config-filename
            labwc-theme-filename
            labwc-autostart-filename
            labwc-environment-filename
            labwc-menu-filename
            labwc-palette
            labwc-sans-font
            labwc-mono-font
            labwc-gap
            labwc-corner-radius
            labwc-desktops
            labwc-keyboard-layout
            labwc-keyboard-options
            labwc-caps-to-ctrl?
            labwc-natural-scroll?
            labwc-tap?
            labwc-tap-and-drag?
            labwc-disable-while-typing?
            labwc-click-method
            labwc-scroll-method
            labwc-accel-speed
            labwc-accel-profile
            labwc-client-side-decorations?
            labwc-maximized-apps
            labwc-fullscreen-apps
            labwc-private-apps
            labwc-extra-startups
            labwc-window-rules
            labwc-bindings
            labwc-rc-xml
            labwc-themerc
            labwc-autostart-commands
            labwc-autostart
            labwc-environment
            labwc-menu-xml
            install-labwc-config))

(define s
  (scriba-auto-logger))

(define %home
  (or (getenv "HOME") "/tmp"))

(define labwc-config-dir
  (make-parameter (format #f "~a/.config/labwc" %home)))

(define labwc-config-filename
  (make-parameter "rc.xml"))

(define labwc-theme-filename
  (make-parameter "themerc-override"))

(define labwc-autostart-filename
  (make-parameter "autostart"))

(define labwc-environment-filename
  (make-parameter "environment"))

(define labwc-menu-filename
  (make-parameter "menu.xml"))

;; The session entry is not here: what a prompt lists is a system file, read by
;; an account that cannot see this home, so (heks-linux greeter) owns the list,
;; the entry and the command it runs.

(define labwc-palette
  (make-parameter (heks-linux-palette)))

(define labwc-sans-font
  (make-parameter (heks-linux-sans-font)))

(define labwc-mono-font
  (make-parameter (heks-linux-mono-font)))

;; The keyboard is where Niri and LabWC read the same settings from different
;; places: Niri takes a `keyboard' block, and LabWC reads the layout and its
;; options from the session's environment (XKB_DEFAULT_*).  The values are the
;; same parameters, so a machine changes one name and both sessions follow.
(define labwc-keyboard-layout
  (make-parameter (heks-linux-keyboard-layout)))

(define labwc-keyboard-options
  (make-parameter (heks-linux-keyboard-options)))

(define labwc-caps-to-ctrl?
  (make-parameter (heks-linux-caps-to-ctrl?)))

;; Touchpad and mouse scrolling.  LabWC configures libinput directly, which is
;; where Niri's `input' block puts the same answer.
(define labwc-natural-scroll?
  (make-parameter (heks-linux-natural-scroll?)))

;; What the pad does under the finger, in libinput's own vocabulary.  Each of
;; these writes the byte the file has always written - tapping, tapping and
;; dragging, and leaving the pad alone while a key is being typed - so a machine
;; that sets nothing renders the file it rendered before the setting existed.
;; `#f' writes `no' rather than no element at all: an omitted `<tap>' is a pad
;; that taps, and off has to be said to be off.
(define labwc-tap?
  (make-parameter #t))

(define labwc-tap-and-drag?
  (make-parameter #t))

(define labwc-disable-while-typing?
  (make-parameter #t))

;; The names this module gives the pad's click methods, scroll methods and
;; acceleration profiles, and the word LabWC parses for each: the values are
;; the ones `labwc-config(5)' lists, `buttonAreas' and `onbutton' being its one
;; spelling and not two words.  LabWC logs `invalid clickMethod' for anything
;; else and keeps the device's own answer, so `default' - which means exactly
;; that - writes no element instead of a word the compositor would reject.
(define labwc-click-methods
  '((none . "none")
    (button-areas . "buttonAreas")
    (clickfinger . "clickfinger")))

(define labwc-scroll-methods
  '((none . "none")
    (two-finger . "twofinger")
    (edge . "edge")
    (on-button-down . "onbutton")))

(define labwc-accel-profiles
  '((adaptive . "adaptive")
    (flat . "flat")))

;; The method a physical click on the pad is read with: `default' leaves it to
;; the device, `none' makes the click do nothing, `button-areas' splits the
;; bottom of the pad into buttons, and `clickfinger' counts the fingers down.
(define labwc-click-method
  (make-parameter 'default))

;; How the pad turns a movement into a scroll: `default', `none', `two-finger',
;; `edge', or `on-button-down'.
(define labwc-scroll-method
  (make-parameter 'default))

;; How fast the pointer travels, from -1.0 to 1.0 with 0.0 the device's own and
;; 1.0 the fastest - LabWC's `<pointerSpeed>', which is the number libinput
;; already takes.  `#f' writes nothing, and nothing is the file's default: an
;; element saying 0.0 is the same speed written down, which is one more line a
;; machine would have to read and no answer it asked for.
(define labwc-accel-speed
  (make-parameter #f))

;; How the pointer accelerates: `adaptive' speeds it up with the finger,
;; `flat' keeps its velocity constant, and `default' writes nothing and leaves
;; the device's own profile.  LabWC's third profile, `custom', only means
;; anything with the acceleration curves beside it, so it is not offered here.
(define labwc-accel-profile
  (make-parameter 'default))

;; Whether the session asks for client-side decorations.  LabWC spells the same
;; choice as `<core><decoration>client|server</decoration>', the inverse of the
;; `<core><prefer-no-csd>' Niri reads.
(define labwc-client-side-decorations?
  (make-parameter (heks-linux-client-side-decorations?)))

;; The window rules, from the same lists Niri renders.  A stacking compositor
;; has no floating state to set - every window floats - so the list that has no
;; counterpart here is `heks-linux-floating-apps'.
(define labwc-maximized-apps
  (make-parameter (heks-linux-maximized-apps)))

(define labwc-fullscreen-apps
  (make-parameter (heks-linux-fullscreen-apps)))

(define labwc-private-apps
  (make-parameter (heks-linux-private-apps)))

;; The programs a machine adds to this session before the desktop starts, the
;; same hook Niri has.  They run in the order they are listed.
(define labwc-extra-startups
  (make-parameter '()))

;; A floating desktop still wants its windows to breathe.  Zero is the reference's
;; own answer - a stacking compositor's windows are drawn at their own size, so a
;; gap is only ever asked for by someone who wants one - and it is a parameter
;; because a laptop screen and a 4K monitor do not want the same number.
(define labwc-gap
  (make-parameter 0))

(define labwc-corner-radius
  (make-parameter 10))

;; The desktops this session has, as the names LabWC shows.  Four, because a
;; floating session's windows are not arranged onto one by the compositor: a
;; second desktop is simply where the second project goes.  The list is the one
;; place the count lives - the file's `<desktops>' and the numbered chords are
;; both printed from it, so a fifth desktop is a fifth key.
(define labwc-desktops
  (make-parameter '("one" "two" "three" "four")))

;; The keys, rendered.  The chords and the sentences are the table's - the
;; floating session reads its CUA layout out of `(heks-linux keybindings)' - and
;; what is left here is LabWC's spelling: `W' is Super, `S' is Shift, `C' is
;; Control, `A' is Alt, and a dash joins the modifiers to the key.
(define (labwc-bindings)
  "Return the keys the floating session binds, as LabWC keybind alists.

The chords and the sentences come from @code{(heks-linux keybindings)}, which is
the one table the two sessions render; the floating session reads the CUA layout
out of it, and this function only says how LabWC spells a chord and which of the
two kinds of action it writes: a program is an @code{Execute}, and anything else
is already a LabWC action element."
  (map (lambda (row)
         (let ((action (assoc-ref row 'action)))
           (list (cons 'key (labwc-chord (assoc-ref row 'chord)))
                 (cons 'cmd (cdr action))
                 (cons 'desc (assoc-ref row 'label)))))
       (keybindings-for 'labwc)))

(define (sxml->string tree)
  "Serialize @var{tree} as XML text."
  (call-with-output-string
    (lambda (port)
      (sxml->xml tree port))))

;;; What a binding writes for an action.  The table holds the action itself - the
;;; SXML node an installed LabWC parses - so the only choice left here is between
;;; the two kinds a keybind can carry: an element, or a command to execute.
(define (labwc-action binding)
  "Return @var{binding}'s action as SXML.

An action that is a list already is the compositor's own: the node the table wrote,
printed by the serializer that escapes its attributes.  Anything else is a program,
which LabWC spells as an @code{Execute}."
  (let ((cmd (cdr (assq 'cmd binding))))
    (if (list? cmd)
      cmd
      `(action (@ (name "Execute")) (command ,cmd)))))

(define (bindings-xml)
  "Return the keyboard section of @file{rc.xml}, as SXML."
  `(keyboard
    ,@(map (lambda (binding)
             `(keybind (@ (key ,(cdr (assq 'key binding))))
                       ,(labwc-action binding)))
           (labwc-bindings))))

(define (labwc-window-rule identifier children)
  "Return one @code{windowRule} element for @var{identifier} and @var{children}."
  `(windowRule (@ (identifier ,identifier))
               ,@children))

(define (labwc-window-rules)
  "Return the @code{windowRules} element, or nothing when no list has an entry.

The ids are the same ones Niri's @code{window-rule} nodes match, so a browser
opens wide and a vault stays out of the window list in both sessions.  A
stacking compositor has no floating state to set - every window already floats
- so the floating list has no rule here.  @code{skipTaskbar} removes the window
from the foreign-toplevel list Bálkr's taskbar reads, and
@code{skipWindowSwitcher} removes it from LabWC's own switcher; the two
together are how a window that should not be seen in a picture of the desktop
is kept out of the lists that picture is taken from."
  (let ((rules
         (append
          (map (lambda (id)
                 (labwc-window-rule
                  id
                  (list `(action (@ (name "Maximize") (direction "both")) ""))))
               (labwc-maximized-apps))
          (map (lambda (id)
                 (labwc-window-rule
                  id
                  (list `(action (@ (name "ToggleFullscreen")) ""))))
               (labwc-fullscreen-apps))
          (map (lambda (id)
                 `(windowRule (@ (identifier ,id)
                                 (skipTaskbar "yes")
                                 (skipWindowSwitcher "yes"))
                              ""))
               (labwc-private-apps)))))
    (if (null? rules)
      '()
      (list `(windowRules ,@rules)))))

;;; What a libinput device says about one of the pad's settings, or nothing at
;;; all.  Both halves are the point: a setting a machine did not touch writes no
;;; element, so the file it renders is the file this module rendered before the
;;; setting existed; and a setting with no LabWC spelling of its own - `default',
;;; which means "the device's own answer" - writes none either, because LabWC
;;; logs `invalid clickMethod' and keeps the device's answer anyway.
(define* (libinput-element name value #:key (spellings '()))
  "Return the @code{(@var{name} @var{value})} element, or nothing to write.

@var{value} is @code{#f} when the machine left the setting alone, a string for
an option that takes a word - @code{\"yes\"} and @code{\"no\"} are how LabWC
spells off and on - a number for one that takes a number, the symbol
@code{default} for \"whatever the device does\", and a symbol from
@var{spellings} for an enum.  @var{spellings} is the alist of this module's
names to LabWC's, which differ: @code{button-areas} is written
@code{buttonAreas}."
  (let ((written (cond [(not value) #f]
                       [(eq? value 'default) #f]
                       [(assq-ref spellings value) => identity]
                       [else value])))
    (if written (list (list name written)) '())))

(define* (labwc-rc-xml #:key (palette (labwc-palette))
                       (sans-font (labwc-sans-font))
                       (mono-font (labwc-mono-font)))
  "Return the @file{rc.xml} a LabWC session reads.

Floating is not a setting here: LabWC is a stacking compositor, and a window that
opens at 900x600 stays at 900x600 until it is moved.  What the file does say is
the part a stacking desktop still has to be told - the theme, the fonts, the
snapping, the input devices and the keys - so the session is the same desktop in
a different shape rather than a different desktop.  The tree is SXML, so the
fonts and every command are escaped by the serializer."
  (string-append
   (string-join
    (list "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
          "<!-- ====== Heks-Linux LabWC configuration ======"
          "     auto-generated by heks-linux, DO NOT EDIT!"
          "     Rendered from (heks-linux labwc); edit that module instead. -->")
    "\n")
   "\n"
   (sxml->string
    `(labwc_config
      (core
       (decoration ,(if (labwc-client-side-decorations?) "client" "server"))
       (gap ,(labwc-gap))
       (adaptiveSync "no")
       (allowTearing "no")
       (primarySelection "yes")
       (reuseOutputMode "yes")
       (snapping
        (range (inner 10) (outer 10))
        (overlay (enabled "yes"))
        (topMaximize "yes")
        (notifyClient "always")))
      (theme
       (name "Clearlooks")
       (icon ,(get-icon-theme (labwc-palette)))
       (cornerRadius ,(labwc-corner-radius))
       (dropShadows "yes")
       (dropShadowsOnTiled "no")
       (maximizedDecoration "titlebar")
       (keepBorder "yes")
       (titlebar
        (layout "icon:iconify,max,close")
        (showTitle "yes"))
       (font (@ (place "ActiveWindow"))
             (name ,sans-font) (size 11) (weight "Bold"))
       (font (@ (place "InactiveWindow"))
             (name ,sans-font) (size 11))
       (font (@ (place "MenuHeader"))
             (name ,sans-font) (size 11))
       (font (@ (place "MenuItem"))
             (name ,sans-font) (size 11))
       (font (@ (place "OnScreenDisplay"))
             (name ,mono-font) (size 12)))
      (focus
       (followMouse "yes")
       (followMouseRequiresMovement "no")
       (raiseOnFocus "yes"))
      (placement (policy "center"))
      (desktops
       (number ,(length (labwc-desktops)))
       (names ,@(map (lambda (name) `(name ,name)) (labwc-desktops))))
      (resistance
       (screenEdgeStrength 20)
       (windowEdgeStrength 20))
      (windowSwitcher
       (@ (preview "yes") (outlines "yes") (order "focus"))
       (osd (@ (show "yes") (style "thumbnail") (output "focused")) "")
       (fields
        (field (@ (content "icon") (width "5%")) "")
        (field (@ (content "desktop_entry_name") (width "30%")) "")
        (field (@ (content "title") (width "65%")) "")))
      (libinput
       (device (@ (category "touchpad"))
               (naturalScroll ,(if (labwc-natural-scroll?) "yes" "no"))
               ,@(libinput-element 'tap (if (labwc-tap?) "yes" "no"))
               ,@(libinput-element 'tapAndDrag
                                   (if (labwc-tap-and-drag?) "yes" "no"))
               ,@(libinput-element 'disableWhileTyping
                                   (if (labwc-disable-while-typing?)
                                     "yes"
                                     "no"))
               ,@(libinput-element 'clickMethod
                                   (labwc-click-method)
                                   #:spellings labwc-click-methods)
               ,@(libinput-element 'scrollMethod
                                   (labwc-scroll-method)
                                   #:spellings labwc-scroll-methods)
               ,@(libinput-element 'pointerSpeed (labwc-accel-speed))
               ,@(libinput-element 'accelProfile
                                   (labwc-accel-profile)
                                   #:spellings labwc-accel-profiles))
       (device (@ (category "non-touch"))
               (naturalScroll ,(if (labwc-natural-scroll?) "yes" "no"))))
      ,(bindings-xml)
      ,@(labwc-window-rules)
      (mouse
       (default)
       (context (@ (name "Titlebar"))
                (mousebind (@ (button "Left") (action "Press"))
                           (action (@ (name "Raise")) "")
                           (action (@ (name "Focus")) ""))
                (mousebind (@ (button "Left") (action "Drag"))
                           (action (@ (name "Move")) ""))
                (mousebind (@ (button "Left") (action "DoubleClick"))
                           (action (@ (name "ToggleMaximize")) ""))
                (mousebind (@ (button "Right") (action "Press"))
                           (action (@ (name "ShowMenu") (menu "client-menu")) "")))
       (context (@ (name "Frame"))
                (mousebind (@ (button "Left") (action "Drag"))
                           (action (@ (name "Resize")) "")))
       (context (@ (name "Root"))
                ;; A left click on the desktop does one thing, and LabWC already
                ;; does it: an open menu closes on any click outside itself.
                ;; There is no `CloseMenu' action to name - the list is LabWC's,
                ;; and a name it does not have is a line in its log and a binding
                ;; that does nothing.
                (mousebind (@ (button "Right") (action "Press"))
                           (action (@ (name "ShowMenu") (menu "root-menu")) ""))))))))

(define* (labwc-themerc #:key (palette (labwc-palette)))
  "Return the Openbox-style theme override for @var{palette}.

The keys are LabWC's `themerc-override' vocabulary: the active title bar takes the
palette's own ink, the inactive one its dimmed sibling, and the border is the
accent - the same three roles the Niri rules and Bálkr's bar are given, so a
window on a light palette is not the one piece of the desktop still dressed for a
dark one."
  (let ((background (get-color palette 'background))
        (background-light (get-color palette 'background-l))
        (text (get-color palette 'text))
        (text-light (get-color palette 'text-l))
        (primary (get-color palette 'primary)))
    (string-join
     (list "# LabWC theme -- generated by heks-linux from the active palette;"
           "# edit (heks-linux labwc) instead, and run `maak install-labwc'."
           ""
           (format #f "window.active.title.bg.color: ~a" background)
           (format #f "window.active.label.text.color: ~a" text)
           (format #f "window.active.border.color: ~a" primary)
           (format #f "window.inactive.title.bg.color: ~a" background-light)
           (format #f "window.inactive.label.text.color: ~a" text-light)
           (format #f "window.inactive.border.color: ~a" background-light)
           "window.label.text.justify: center"
           "border.width: 1"
           "padding.width: 6"
           "padding.height: 6"
           ""
           ;; The drop shadows the stacking session keeps in place of Niri's
           ;; compositor blur: a focused window casts a longer, darker shadow
           ;; than an inactive one, so the stack reads without a border.
           "window.active.shadow.size: 16"
           "window.active.shadow.color: #00000066"
           "window.inactive.shadow.size: 8"
           "window.inactive.shadow.color: #00000033"
           ""
           (format #f "menu.items.bg.color: ~a" background)
           (format #f "menu.items.text.color: ~a" text)
           (format #f "menu.items.active.bg.color: ~a" primary)
           (format #f "menu.items.active.text.color: ~a" background)
           "menu.items.padding.x: 8"
           "menu.items.padding.y: 4"
           ""
           (format #f "osd.bg.color: ~a" background)
           (format #f "osd.label.text.color: ~a" text)
           "osd.border.color: #00000000"
           ""
           (format #f "window.active.button.unpressed.image.color: ~a" text)
           (format #f "window.inactive.button.unpressed.image.color: ~a"
                   text-light))
     "\n")))

(define (labwc-autostart-commands)
  "Return the commands the autostart starts, in order.

The list is @code{(heks-linux session)}'s, so LabWC starts the same bar,
notification daemon, wallpaper, cards, night light, editor daemon, container
service, password manager and agent as Niri - and not the dock: the bar keeps the
window list here, and one bar with the windows on it is the whole point of the
arrangement.  That is also why the bar is started with
@code{balkr-stacking-command}: the same program, reading the file whose middle is
the window list, where the tiling session's bar leaves it empty beside the dock.
@code{labwc-extra-startups} comes first, so a machine's additions run before the
desktop starts.

@example
(labwc-autostart-commands)
@end example"
  (append (labwc-extra-startups)
          ;; First, as in the tiling session: a service a later entry raises by
          ;; D-Bus activation has the display to draw on by the time it is asked
          ;; for.
          (list (session-environment-import-command))
          (session-startup-programs #:dock? #f
                                    #:bar (balkr-stacking-command))))

(define (labwc-autostart)
  "Return @file{autostart}: the launcher of the program that starts the desktop.

LabWC runs this file again on every reconfigure, so the program starts every
command in the background and then waits for them - one autostart process for as
long as the session lives, and no second bar.  The commands travel in the launcher
expression, because a program running from the payload cannot read this module's
settings or the session's."
  (machine-launcher (labwc-autostart-filename) "heks-linux session"
                    #:form (format #f
                                   "(session-autostart-main (command-line) ~
#:commands '~s)"
                                   (labwc-autostart-commands))))

(define (labwc-environment)
  "Return the @file{environment} file: what a session announces about itself.

LabWC reads one @code{KEY=value} per line and exports it before the first client
starts.  The desktop is named here so a program that asks - a browser's
@code{user.js}, a GTK app, an installer - gets an answer rather than an empty
string.

The keyboard is configured here rather than in @file{rc.xml}: LabWC has no XKB
block, and its documented answer is the @code{XKB_DEFAULT_*} family the session
exports.  The layout and the options are the same parameters Niri's
@code{keyboard} block reads, with @code{ctrl:nocaps} composed in when the
machine asks for it."
  (let* ((options (lset-union string=?
                              (if (labwc-caps-to-ctrl?)
                                (list "ctrl:nocaps")
                                '())
                              (labwc-keyboard-options))))
    (string-join
     (append
      (list "# Heks-Linux LabWC session environment -- generated, do not edit."
            "XDG_CURRENT_DESKTOP=heks:labwc"
            "XDG_SESSION_DESKTOP=heks-labwc"
            "XDG_SESSION_TYPE=wayland"
            (format #f "XKB_DEFAULT_LAYOUT=~a" (labwc-keyboard-layout))
            (format #f "XKB_DEFAULT_OPTIONS=~a" (string-join options ","))
            (format #f "XCURSOR_THEME=~a" (get-cursor-theme (labwc-palette)))
            (format #f "XCURSOR_SIZE=~a" (get-cursor-size (labwc-palette)))
            "QT_QPA_PLATFORM=wayland"
            "MOZ_ENABLE_WAYLAND=1")
      (map (lambda (variable)
             (format #f "~a=~a" (car variable) (cdr variable)))
           (session-environment)))
     "\n")))

(define (labwc-menu-xml)
  "Return the root menu @file{menu.xml}, the right-click menu on the desktop.

The menu is SXML too: a label with an ampersand or a command with a quote is
escaped where it is written, not by every caller."
  (string-append
   (string-join
    (list "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
          "<!-- ====== Heks-Linux LabWC menu ====== -->"
          "<!-- auto-generated by heks-linux, DO NOT EDIT! -->")
    "\n")
   "\n"
   (sxml->string
    `(openbox_menu
      (menu (@ (id "root-menu") (label "Heks"))
            (item (@ (label "Terminal"))
                  (action (@ (name "Execute")) (command "kitty")))
            (item (@ (label "Emacs"))
                  (action (@ (name "Execute")) (command "emacsclient -c")))
            (item (@ (label "Browser"))
                  (action (@ (name "Execute")) (command "chromium")))
            (item (@ (label "Files"))
                  (action (@ (name "Execute")) (command "nautilus -w")))
            (item (@ (label "Music"))
                  (action (@ (name "Execute")) (command "kitty rmpc")))
            (separator)
            (item (@ (label "Launcher"))
                  (action (@ (name "Execute")) (command "hittir --launcher")))
            (item (@ (label "Session menu"))
                  (action (@ (name "Execute"))
                          (command ,(hittir-session-menu-command))))
            (item (@ (label "Lock the session"))
                  (action (@ (name "Execute"))
                          (command ,(session-lock-command))))
            (item (@ (label "Do not disturb"))
                  (action (@ (name "Execute"))
                          (command "heks-session-start dnd")))
            (separator)
            (item (@ (label "Palette"))
                  (action (@ (name "Execute")) (command "heks-theme-menu")))
            (item (@ (label "Wallpapers"))
                  (action (@ (name "Execute")) (command "skyla pick")))
            (item (@ (label "Shuffle the wallpaper"))
                  (action (@ (name "Execute")) (command "skyla random")))
            (item (@ (label "Displays"))
                  (action (@ (name "Execute")) (command "vindauga")))
            (separator)
            (item (@ (label "Screenshot a region"))
                  (action (@ (name "Execute"))
                          (command "heks-capture shot region")))
            (item (@ (label "Screen recording"))
                  (action (@ (name "Execute"))
                          (command "heks-capture choose")))
            (separator)
            (item (@ (label "Re-read the configuration"))
                  (action (@ (name "Reconfigure")) ""))
            (item (@ (label "Log out"))
                  (action (@ (name "Exit")) "")))))
   "\n"))

(define (install-labwc-config)
  "Write the LabWC session into the user's configuration.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/labwc-settings.scm} first, so a machine can pin
a gap, a corner radius or the palette the session wears without touching the
module.  The autostart script is written executable; LabWC runs it with the
session's own shell."
  (log-info s "Installing LabWC configuration")
  (load-local-overrides '(heks-linux labwc) 'labwc-settings)
  (install-config-file! #:name (labwc-config-filename)
                        #:dir (labwc-config-dir)
                        #:contents (labwc-rc-xml))
  (install-config-file! #:name (labwc-theme-filename)
                        #:dir (labwc-config-dir)
                        #:contents (labwc-themerc))
  (install-config-file! #:name (labwc-menu-filename)
                        #:dir (labwc-config-dir)
                        #:contents (labwc-menu-xml))
  (install-config-file! #:name (labwc-environment-filename)
                        #:dir (labwc-config-dir)
                        #:contents (labwc-environment))
  (install-config-file! #:name (labwc-autostart-filename)
                        #:dir (labwc-config-dir)
                        #:contents (labwc-autostart)
                        #:perms 493)
  (log-success s "Installed LabWC configuration"))

;;; labwc.scm ends here
