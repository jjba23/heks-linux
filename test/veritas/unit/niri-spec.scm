;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux niri).  The compositor configuration is a tree of
;; records that gets serialized to KDL, so these tests render the whole file to
;; a string and assert on the resulting text - exactly what niri parses.

;;; Code:

(define-module (veritas unit niri-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux niri)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux services)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux auga-lens)
  #:use-module (heks-linux balkr)
  #:use-module (heks-linux gagn)
  #:use-module (heks-linux gna)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux user-settings)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (render-niri-config)
  "Serialize the full niri configuration to KDL text."
  (string-join (serialize-kdl (niri-config)) "\n"))

(define (niri-conf-occurs? fragment)
  (not (eq? #f (string-contains (render-niri-config) fragment))))

;; `niri validate' reads a backslash as the start of an escape, so the only ones
;; a generated file may hold are the ones KDL defines.  A command written through
;; with its own quoting - the shell's `'\''`, a `printf`'s `\n` - leaves an
;; escape KDL rejects, and the file it is in does not parse at all.
(define (invalid-kdl-escape? text)
  (let loop ((chars (string->list text)))
    (cond [(null? chars) #f]
          [(char=? #\\ (car chars))
           (if (memv (and (pair? (cdr chars)) (cadr chars))
                     (list #\" #\\ #\n #\r #\t #\b #\f #\u))
             (loop (cddr chars))
             #t)]
          [else (loop (cdr chars))])))

;; A fragment is only telling when it belongs to the rule it is read in: `blur
;; true' and `xray false' appear in several layer rules, so this looks just past
;; the namespace the rule opens with instead of anywhere in the file.
(define (niri-rule-occurs? namespace fragment)
  (let* ((conf (render-niri-config))
         (start (string-contains conf
                                 (format #f "match namespace=\"^~a$\""
                                         namespace))))
    (if start
      (let ((end (min (string-length conf) (+ start 300))))
        (not (eq? #f (string-contains (substring conf start end)
                                      fragment))))
      #f)))

;; The same question about a window rule: `open-fullscreen true' is written
;; once per application, so a fragment only tells when it belongs to the rule
;; that names the application.
(define (niri-app-rule-occurs? app-id fragment)
  (let* ((conf (render-niri-config))
         (start (string-contains conf
                                 (format #f "match app-id=\"^~a$\"" app-id))))
    (if start
      (let ((end (min (string-length conf) (+ start 200))))
        (not (eq? #f (string-contains (substring conf start end)
                                      fragment))))
      #f)))

;; The pad's block alone.  A fragment is only telling when it belongs to the
;; block it was meant for: `natural-scroll' is written for the mouse too, so
;; where it lands is the question, not whether it is in the file.
(define (touchpad-block)
  "Return the rendered @code{touchpad} block of the input section."
  (let* ((conf (render-niri-config))
         (close "\n  }")
         (start (string-contains conf "  touchpad {")))
    (substring conf start
               (+ (string-length close)
                  (string-contains conf close start)))))

(define (pad-occurs? fragment)
  "Whether FRAGMENT appears inside the rendered touchpad block, as a boolean."
  (not (eq? #f (string-contains (touchpad-block) fragment))))

;; --- the focus policy's other half -------------------------------------
;;
;; The focus policy's two halves are pinned here: the configuration that decides
;; whether a new window takes the focus, and the line that starts the watcher when
;; it does not.  The watcher itself is a program of its own module now - the event
;; stream read as JSON - so its cases live in
;; @file{test/veritas/unit/window-notify-spec.scm} and this file only asks whether
;; the session starts it.

;; The wheel chords the tiling session binds, as
;; @code{(CHORD TITLE ACTION COOLDOWN?)} rows: what a mouse reaches the desktops
;; and the columns with, and whether the binding waits between two notches.
(define wheel-bindings
  '(("Mod+WheelScrollDown" "Go to the next desktop with the wheel"
     "focus-workspace-down" #t)
    ("Mod+WheelScrollUp" "Go to the previous desktop with the wheel"
     "focus-workspace-up" #t)
    ("Mod+Ctrl+WheelScrollDown"
     "Take the column to the next desktop with the wheel"
     "move-column-to-workspace-down" #t)
    ("Mod+Ctrl+WheelScrollUp"
     "Take the column to the previous desktop with the wheel"
     "move-column-to-workspace-up" #t)
    ("Mod+WheelScrollRight" "Focus the column to the right with the wheel"
     "focus-column-right" #f)
    ("Mod+WheelScrollLeft" "Focus the column to the left with the wheel"
     "focus-column-left" #f)
    ("Mod+Ctrl+WheelScrollRight" "Move the column right with the wheel"
     "move-column-right" #f)
    ("Mod+Ctrl+WheelScrollLeft" "Move the column left with the wheel"
     "move-column-left" #f)))

(define (wheel-binding row)
  "Return the KDL line @var{row} of `wheel-bindings' should be written as."
  (format #f "~a hotkey-overlay-title=\"~a\"~a { ~a; }"
          (car row) (cadr row)
          (if (cadddr row) " cooldown-ms=150" "")
          (caddr row)))

(define niri-suite
  (suite "Niri Configuration Suite"
    (test "Configuration Serializes To KDL"
      (assert-true (string-prefix? "// ====== Heks-Linux Niri configuration ======"
                                   (render-niri-config))
        #:name "The generated config should start with the Heks header")
      (assert-true (niri-conf-occurs? "input {")
        #:name "An input block should be emitted")
      (assert-true (niri-conf-occurs? "binds {")
        #:name "A binds block should be emitted"))

    (test "Reference And Omarchy Parity Bindings"
      (assert-true (niri-conf-occurs?
                    "Mod+slash hotkey-overlay-title=\"Open the launcher\"")
        #:name "Super+/ opens the launcher, as in Emacs")
      (assert-true (niri-conf-occurs?
                    "Mod+space hotkey-overlay-title=\"Open the launcher\"")
        #:name "And Super+Space still does, for hands that learned it there")
      (assert-true (niri-conf-occurs? "Mod+Shift+space")
        #:name "Toggling floating mode should move to Super+Shift+Space")
      (assert-true (niri-conf-occurs? "Mod+Return")
        #:name "Super+Return should open a terminal, as in Omarchy")
      (assert-true (niri-conf-occurs? "Mod+k")
        #:name "Super+K should close the focused window")
      (assert-true (niri-conf-occurs? "Mod+q")
        #:name "And Super+Q still should, for the hand that reaches for it")
      (assert-true (niri-conf-occurs? "Mod+y")
        #:name "Super+Y browses the clipboard history, where yank is")
      (assert-true (niri-conf-occurs? "heks-theme-menu")
        #:name
        "The palette chooser should be reachable from a binding")
      (assert-true (niri-conf-occurs? "heks-session-start dnd")
        #:name "Do-not-disturb should be reachable from a binding"))

    (test "The Wheel Walks The Desktops And The Columns"
      ;; A mouse reaches a scrollable tiling session through the wheel: Mod and
      ;; the wheel is a desktop, Mod and the wheel sideways is a column, and Ctrl
      ;; carries what is in front of you instead of leaving it.  `cooldown-ms' is
      ;; what makes one flick one desktop, and it is Niri's own default
      ;; configuration that binds the same four chords the same way.
      (for-each (lambda (row)
                  (assert-true (niri-conf-occurs? (wheel-binding row))
                    #:name (format #f "~a runs ~a" (car row) (caddr row))))
                wheel-bindings))

    (test "The Wallpaper Changes From A Binding"
      ;; Skýla owns the background, rotates it on its own clock and keeps the
      ;; record of what is on screen, so a key that changes it runs the engine's
      ;; own verb.  The keybinding does not sit between the two: `skyla next'
      ;; writes the state file the running engine watches.
      (assert-true (niri-conf-occurs? "skyla random")
        #:name "Super+Shift+B shuffles the pictures")
      (assert-true (niri-conf-occurs? "skyla next")
        #:name "And a second key walks to the next one in the collection")
      (assert-true (niri-conf-occurs?
                    (format #f "Mod+Ctrl+b hotkey-overlay-title=\"~a\""
                            "Show the next wallpaper picture"))
        #:name "On Super+Ctrl+B, where no other key reaches")
      (assert-true (not (niri-conf-occurs? "heks-wallpaper"))
        #:name "And nothing names the front end Skýla's verbs replaced"))

    (test "The Wallpaper Picker Needs No Window Rule"
      ;; Skyla's picker is an overlay layer surface anchored to nothing: the
      ;; protocol's spelling of "centred on the output".  A layer surface is not
      ;; a window, so nothing here should be matching one for it - and the
      ;; window the old reference opened is gone.
      (assert-true (not (niri-conf-occurs? "heks-toon"))
        #:name "No rule names the reference window any more")
      (assert-true (not (niri-conf-occurs? "open-focused true"))
        #:name "And none is left asking for the focus that window needed"))

    (test "The Wide Applications Open At The Full Width, Bar And All"
      ;; Niri lays a new window into a column two-thirds wide, which is the
      ;; wrong shape for a browser page or a video editor.  The answer is
      ;; `maximized', not `fullscreen': the window takes every column of
      ;; pixels the layout has, and the bar is still drawn above it, so the
      ;; desktop it launches the next thing from is still there.
      (assert-true (niri-app-rule-occurs? "google-chrome"
                                          "open-maximized true")
        #:name "Chrome should open at the full width")
      (assert-true (niri-app-rule-occurs? "firefox" "open-maximized true")
        #:name "Firefox should open at the full width")
      (assert-true (niri-app-rule-occurs? "org.mozilla.firefox"
                                          "open-maximized true")
        #:name "So should the Flatpak, which announces its sandbox id")
      (assert-true (niri-app-rule-occurs? "org.kde.kdenlive"
                                          "open-maximized true")
        #:name "The video editor should open at the full width")
      (assert-true (niri-app-rule-occurs? "com.obsproject.Studio"
                                          "open-maximized true")
        #:name "The live mixer should open at the full width")
      (assert-true (niri-app-rule-occurs? "mpv" "open-maximized true")
        #:name "So should the video players")
      (assert-true (niri-app-rule-occurs? "org.gnome.Nautilus"
                                          "open-maximized true")
        #:name "A file manager should take the width and keep the bar")
      ;; Fullscreen is the other answer, and it is not this one: it covers
      ;; the layer surfaces too, so nothing this desktop installs opens in
      ;; it unless a machine asks for it by id.
      (assert-true (eq? #f (string-contains (render-niri-config)
                                            "open-fullscreen"))
        #:name "Nothing should open fullscreen by default")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-fullscreen-apps
                                                 '("my-app")))
                                   (render-niri-config))
                                 "open-fullscreen true")))
        #:name "But a machine should still be able to ask for it")
      ;; A dialog is not a column, and the vault is nobody else's business.
      (assert-true (niri-app-rule-occurs? "pavucontrol" "open-floating true")
        #:name "A mixer should float over the work it is changing")
      (assert-true (niri-app-rule-occurs? "1password"
                                          "block-out-from \"screen-capture\"")
        #:name "The vault should stay out of screenshots and screencasts")
      ;; An id is a pattern to Niri, so it is anchored: `obs' must not
      ;; claim a window that merely starts with the same letters.
      (assert-equal #:expect "^obs$" #:got (niri-app-id-pattern "obs")
        #:name "Application ids should be matched whole")
      ;; Every group is a setting, read when the file is rendered.
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-maximized-apps
                                                 '("my-app")))
                                   (render-niri-config))
                                 "match app-id=\"^my-app$\"")))
        #:name "The maximized list should be a setting")
      (assert-true (eq? #f
                        (string-contains
                         (parameterize ((niri-maximized-apps '())
                                        (niri-floating-apps '())
                                        (niri-private-apps '()))
                           (render-niri-config))
                         "open-maximized"))
        #:name
        "Emptying the lists should leave no rule that matches nothing")
      (assert-true (eq? #f
                        (string-contains
                         (parameterize ((niri-private-apps '()))
                           (render-niri-config))
                         "block-out-from"))
        #:name "A machine that wants its vault in screenshots should say so"))

    (test "Kitty Is The Main Terminal"
      (assert-true (niri-conf-occurs?
                    "Mod+t hotkey-overlay-title=\"Open a terminal\"")
        #:name "Super+T should launch Kitty")
      (assert-true (niri-conf-occurs? "spawn-sh \"kitty\"")
        #:name "The terminal binding should spawn kitty")
      (assert-true (not (niri-conf-occurs? "alacritty"))
        #:name "Alacritty must no longer be referenced")
      (assert-true (not (niri-conf-occurs? "wezterm"))
        #:name "WezTerm must no longer be referenced"))

    (test "The Lock Screen Is loka's, Or The Session's Fallback"
      ;; loka owns the lock: on a compositor with ext-session-lock-v1 the
      ;; compositor holds it, and loka asks PAM for the password.  A machine
      ;; that has no loka - a Debian install that never built this tree's
      ;; packages - has swaylock instead, and `heks-power lock' picks between
      ;; them: one binding, one lock, whichever program the machine has.
      (assert-true (niri-conf-occurs? "spawn-sh \"heks-power lock\"")
        #:name "The lock binding asks the program that chooses the lock screen"))

    (test "The Clipboard Is hittir's Own"
      ;; hittir's clipboard mode reads cliphist and wl-clipboard; clipman is the
      ;; store a machine without cliphist falls back to.  One command chooses
      ;; between them, under one lock, so the session starts one watcher and
      ;; never two.
      (assert-true (niri-conf-occurs? "exec balkr")
        #:name "The bar should be started with the session, or Waybar behind it")
      (assert-true (niri-conf-occurs? "exec auga-lens")
        #:name "The overlays' daemon should be started too: the key HUD and the volume card")
      (assert-equal #:expect 1
        #:got (length (filter (lambda (line)
                                (not (eq? #f (string-contains
                                              line "heks-session-start clipboard"))))
                              (string-split (render-niri-config) #\newline)))
        #:name "One watcher, and it is the start program's verb"))

    (test "Startup Scripts Exist Under ~/.local/bin"
      (assert-true (niri-conf-occurs? "write-heks-linux-dconf-settings")
        #:name
        "The startup entry must name the script that the dconf module installs")
      (assert-true (not (niri-conf-occurs? "write-heks-dconf-settings"))
        #:name
        "The stale, non-existent startup script name must be gone"))

    (test "Springy Reference Style Motion"
      (assert-true (niri-conf-occurs? "window-open {")
        #:name "Window opening should be animated")
      (assert-true (niri-conf-occurs? "damping-ratio")
        #:name "Animations should be spring driven")
      (assert-true (niri-conf-occurs? "workspace-switch")
        #:name "Workspace switches should be animated"))

    (test "Rounded Windows And Soft Shadows"
      (assert-true (niri-conf-occurs? "geometry-corner-radius 12")
        #:name "Windows should get a rounded corner radius")
      (assert-true (niri-conf-occurs? "shadow {")
        #:name "Windows should cast a drop shadow"))

    (test "The Menu Bar Casts No Shadow And Sips The Wallpaper"
      ;; A layer surface is clipped to its own rectangle, so a bar's own
      ;; box-shadow is thrown away; the compositor has to draw one.  It does not,
      ;; by default: a menu bar is the top of the screen and not a panel floating
      ;; over it, and what separates it from what is under it is the hairline its
      ;; own stylesheet draws.  A shadow there is measurably what breaks that
      ;; illusion - on a light palette it darkened the first fourteen pixels of
      ;; every window by up to 23%.  What the compositor does draw for the bar is
      ;; the vibrancy: the backdrop is saturated under the bar's thin veil.
      (assert-true (niri-conf-occurs? "match namespace=\"^balkr$\"")
        #:name "The bar should be matched by its layer namespace")
      ;; The radius is the bar's own - `balkr-bar-radius' - because the blur
      ;; and the shadow stop where the surface stops: a rule at another number
      ;; is a square halo behind a rounded corner, and a bar that went square
      ;; would keep a rounded blur.
      (assert-true (niri-rule-occurs?
                    "balkr"
                    (format #f "geometry-corner-radius ~a" (balkr-bar-radius)))
        #:name
        "The blur behind the bar should stop at the bar's own corners")
      (assert-true (parameterize ((balkr-bar-radius 8))
                     (niri-rule-occurs? "balkr" "geometry-corner-radius 8"))
        #:name "The corner the compositor rounds should be a setting")
      (assert-true (not (niri-conf-occurs? "softness 10"))
        #:name "The bar should cast no shadow by default")
      (assert-true (parameterize ((niri-bar-shadow? #t))
                     (niri-conf-occurs? "softness 10"))
        #:name
        "A machine that wants the shadow back should get it, short and soft")
      (assert-true (niri-conf-occurs? "saturation 1.6")
        #:name "The backdrop should be saturated under the bar's veil")
      ;; The menus that drop from the bar are the same kind of surface,
      ;; and float the same way - with a longer shadow, and corners
      ;; that match the launcher's own so the shadow does not poke out
      ;; behind a rounded panel.
      (assert-true (niri-conf-occurs? "match namespace=\"^hittir$\"")
        #:name "The launcher should be matched by its layer namespace")
      (assert-true (niri-conf-occurs? "geometry-corner-radius 16")
        #:name "The launcher's shadow should follow the panel's own corners")
      (assert-true (niri-conf-occurs? "xray false")
        #:name "A menu's glass should show the window it drops over")
      ;; The shadow is not a blur effect: a machine that turns blur off
      ;; still has a menu bar with the material it asked for, and says so
      ;; explicitly.
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-blur? #f)
                                                (niri-bar-shadow? #t))
                                   (render-niri-config))
                                 "softness 10")))
        #:name "The bar should keep its shadow on a machine without blur")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-blur? #f))
                                   (render-niri-config))
                                 "blur false")))
        #:name "Turning blur off should tell the compositor, not just omit the rule")
      ;; Every number in that material is a setting too: the two
      ;; shadows, the vibrancy, and the corner the menus' shadow has to
      ;; share with the panel it belongs to.
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-bar-shadow? #t)
                                                (niri-bar-shadow-softness 4)
                                                (niri-menu-shadow-softness 6))
                                   (render-niri-config))
                                 "softness 4")))
        #:name "The bar's shadow softness should be a setting")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-menu-shadow-softness 6))
                                   (render-niri-config))
                                 "softness 6")))
        #:name "So should the menus'")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-bar-shadow? #t)
                                                (niri-bar-shadow-color
                                                 "#000000aa"))
                                   (render-niri-config))
                                 "#000000aa")))
        #:name "So should its colour")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-bar-shadow? #t)
                                                (niri-bar-shadow-offset-y 5))
                                   (render-niri-config))
                                 "offset x=0 y=5")))
        #:name "So should where it falls")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-layer-saturation 1.2))
                                   (render-niri-config))
                                 "saturation 1.2")))
        #:name "The vibrancy should be a setting")
      ;; One radius, two programs: hittir rounds its corners with
      ;; it, so the compositor rounds the shadow with the same number.
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((hittir-window-radius 10))
                                   (render-niri-config))
                                 "geometry-corner-radius 10")))
        #:name
        "The launcher's shadow should follow the panel's own radius setting"))

    (test "The Desktop's Panes Frost What They Cover"
      ;; A Wayland client cannot blur what is behind its own surface, so the
      ;; glass Gná paints on its toasts and its notification centre, and the
      ;; cards gagn draws, need the compositor's blur behind them - asked for by
      ;; the namespace each program gives its surface.  They all drop over a
      ;; window, so they are matched the way the launcher is: `xray' off,
      ;; because the window under them is what their glass should show.
      (let ((notifications "gna-(notifications|toasts)"))
        (assert-true (niri-conf-occurs?
                      (format #f "match namespace=\"^~a$\"" notifications))
          #:name "The notification centre and its toasts should be matched")
        (assert-true (niri-rule-occurs? notifications "blur true")
          #:name "The compositor should blur the desktop behind each pane")
        (assert-true (niri-rule-occurs? notifications "xray false")
          #:name "A pane's glass should show the window it drops over")
        (assert-true (niri-rule-occurs? notifications "geometry-corner-radius 14")
          #:name "and rounds the blur behind the corners Gná paints")
        (assert-true (parameterize ((heks-linux-blur? #f))
                       (niri-rule-occurs? notifications "blur false"))
          #:name
          "Turning blur off should tell the compositor, not just omit the rule"))
      ;; The cards carry gagn's own namespace, and its own radius.
      (assert-true (niri-conf-occurs? "match namespace=\"^whelk-widget$\"")
        #:name "The desktop cards should be matched by their namespace")
      (assert-true (niri-rule-occurs? "whelk-widget" "geometry-corner-radius 12")
        #:name "and round their blur at the card's own radius")
      ;; AugaLens's two cards - the volume and brightness card and the pills of
      ;; the key HUD - float the same way, at the radius their own stylesheet
      ;; paints with.  The lens, the zoom and the picker are deliberately not
      ;; matched: each covers the output with a capture of it, so a blurred
      ;; backdrop behind one is work with nothing of its own to show.
      (assert-true
        (niri-conf-occurs? "match namespace=\"^auga-lens-(osd|keyhud)$\"")
        #:name "The overlays' cards should be matched by their namespaces")
      (assert-true (niri-rule-occurs? "auga-lens-(osd|keyhud)"
                                      (format #f "geometry-corner-radius ~a"
                                              (auga-lens-radius)))
        #:name "and round their blur at the cards' own radius")
      (assert-true (parameterize ((auga-lens-radius 22))
                     (niri-rule-occurs? "auga-lens-(osd|keyhud)"
                                        "geometry-corner-radius 22"))
        #:name "The corner the compositor rounds should be a setting")
      (assert-true (niri-rule-occurs? "auga-lens-(osd|keyhud)" "xray false")
        #:name "A card's glass should show the window it drops over")
      (assert-equal #:expect #f
        #:got (niri-conf-occurs? "auga-lens-magnifier")
        #:name "No layer rule should match the overlay that is a capture of the screen")
      ;; The wallpaper surface is Skýla's, and it is the one that must
      ;; never be blurred: the glass would have nothing left to show.
      (assert-equal #:expect #f
        #:got (niri-conf-occurs? "skyla-wallpaper")
        #:name "No layer rule should match the wallpaper surface"))

    (test "The Dock's Launchpad Frosts What It Covers"
      ;; The launchpad is the dock's full screen overlay and its
      ;; backdrop is translucent, but a Wayland client cannot blur what
      ;; is behind its own surface: the frost is the compositor's,
      ;; asked for by the namespace lambdock gives the overlay.
      (assert-true (niri-conf-occurs?
                    "match namespace=\"^lambdock-launchpad$\"")
        #:name "The launchpad should be matched by its layer namespace")
      (assert-true (niri-rule-occurs? "lambdock-launchpad" "blur true")
        #:name "The compositor should frost the launchpad's backdrop")
      ;; Like the menus, and unlike the bar: the launchpad drops over
      ;; windows, so its glass shows the desktop it is covering.
      (assert-true (niri-rule-occurs? "lambdock-launchpad" "xray false")
        #:name "The launchpad's glass should show what it covers")
      ;; One switch, two halves of the look: the dock only leaves its
      ;; backdrop translucent when this desktop frosts its surfaces.
      (assert-true (parameterize ((heks-linux-blur? #f))
                     (niri-rule-occurs? "lambdock-launchpad"
                                        "blur false"))
        #:name
        "Turning blur off should tell the compositor, not just omit the rule"))

    (test "The Dock Is Started Once Per Session"
      ;; Niri re-runs the whole startup list on every config reload, and
      ;; lambdock draws a layer surface per instance, so an unguarded
      ;; entry stacked a second dock on the first each time the config
      ;; file was rewritten.  The launch holds a lock in the session's
      ;; runtime directory for as long as the dock lives instead.
      ;; The dock is a package this tree builds, so the line asks the PATH
      ;; first: a machine without it - every Debian one - starts nothing.
      (assert-true (niri-conf-occurs? "heks-session-start dock")
        #:name "The dock should start under a lock held for its lifetime")
      (assert-true (not (niri-conf-occurs? "spawn-sh-at-startup \"lambdock"))
        #:name "The dock should never be started under its bare name")
      ;; A restart is not an exception: the dock the keybinding just
      ;; killed is still holding the lock while it dies, so the
      ;; replacement queues for it rather than failing inside that
      ;; window and leaving no dock at all.
      (assert-true (niri-conf-occurs? "heks-session-start dock --wait")
        #:name "Restarting the dock should queue for the same lock"))

    (test "The Arrangement The Studio Kept Is Restored At Login"
      ;; The monitors' arrangement is the one a person kept in the studio, and
      ;; this file is rendered rather than edited: a `vindauga autostart enable'
      ;; line written by hand is gone at the next `maak install-niri'.  So the
      ;; login restore is the renderer's line, and the path is quoted as one
      ;; shell word inside the KDL string, the way the studio writes it itself.
      (assert-true (niri-conf-occurs?
                    "spawn-sh-at-startup \"\\\"/usr/bin/vindauga\\\" \
restore --if-present\"")
        #:name "Vindauga should put the kept arrangement back at login"))

    (test "The Session Is The Agent's Manager Under Runit"
      ;; Void has no per-user supervisor, so the session starts the agent and
      ;; names its socket for every program it starts.  Under systemd the user
      ;; manager owns both, and the session must not start a second agent.
      (assert-true (niri-conf-occurs?
                    (format #f "SSH_AUTH_SOCK \"~a\""
                            (ssh-agent-session-socket)))
        #:name "The session should export the agent's own socket")
      (assert-true (niri-conf-occurs? "heks-session-start ssh-agent")
        #:name "The agent should be started by the session, under its lock")
      (assert-true (parameterize ((init-system 'systemd))
                     (not (niri-conf-occurs? "SSH_AUTH_SOCK")))
        #:name "Systemd's user manager exports the socket, so Niri should not")
      (assert-true (parameterize ((init-system 'systemd))
                     (not (niri-conf-occurs? "heks-session-start ssh-agent")))
        #:name "And it starts the agent, so the session should not"))

    (test "The Session Says What It Is, And Tells D-Bus"
      ;; `niri --session` froze the console on Void - the version and config
      ;; lines on screen, nothing painted, the terminal unreachable (niri issue
      ;; 2448) - so the session is plain `niri', and the three things the flag
      ;; did are the session's:
      ;;
      ;; - the desktop and the session type are exported, because the portal
      ;;   picks its `niri-portals.conf' by `XDG_CURRENT_DESKTOP' and a toolkit
      ;;   asks `XDG_SESSION_TYPE' what it is drawing on;
      ;; - the display and the sockets are imported into the D-Bus activation
      ;;   environment, which is what the flag waited on a shell to do, and what
      ;;   a dbus-activated service reads before it starts;
      ;; - the bus itself is the wrapper's, which starts one for a machine that
      ;;   has no user manager.
      (assert-true (niri-conf-occurs? "XDG_CURRENT_DESKTOP \"niri\"")
        #:name "The session should name the desktop it is")
      (assert-true (niri-conf-occurs? "XDG_SESSION_TYPE \"wayland\"")
        #:name "and what kind of session it is")
      (let ((imported (string-append "dbus-update-activation-environment"
                                     " WAYLAND_DISPLAY DISPLAY XDG_CURRENT_DESKTOP"
                                     " XDG_SESSION_TYPE NIRI_SOCKET")))
        (assert-true (niri-conf-occurs? imported)
          #:name "The display and the sockets should reach D-Bus activation"))
      (assert-true (niri-conf-occurs? "command -v dbus-update-activation-environment")
        #:name "A machine without the program should import nothing and say nothing")
      (assert-true (parameterize ((init-system 'systemd))
                     (niri-conf-occurs? "dbus-update-activation-environment --systemd"))
        #:name "Under systemd the user manager's environment is imported too")
      ;; The interfaces themselves are the other half: niri exports its
      ;; screencast, screensaver, screenshot, introspect and keyboard-monitor
      ;; objects only in a `--session' instance, and this is not one any more.
      (assert-true (niri-conf-occurs? "dbus-interfaces-in-non-session-instances")
        #:name "So the D-Bus services a session exports should be asked for"))

    (test "The Cursor Is The Palette's, In One Size, For The Compositor And Its Clients"
      ;; Niri draws the pointer itself and hands every client the display to
      ;; draw its own on, so the two answers have to be one: a `cursor' block
      ;; naming the DMZ set and an `environment' block carrying the same theme
      ;; and the same size for GTK, Qt, Electron and XWayland.
      (assert-true (niri-conf-occurs? "xcursor-theme \"Vanilla-DMZ\"")
        #:name "A dark palette is given the light cursor, which contrasts with it")
      (assert-true (niri-conf-occurs? "xcursor-size 32")
        #:name "And the size is the session's setting")
      (assert-true (niri-conf-occurs? "XCURSOR_THEME \"Vanilla-DMZ\"")
        #:name "The clients are told the same theme")
      (assert-true (niri-conf-occurs? "XCURSOR_SIZE \"32\"")
        #:name "and the same size, so a pointer does not change across a border")
      (assert-true (parameterize ((niri-palette 'modus-operandi))
                     (niri-conf-occurs? "xcursor-theme \"Vanilla-DMZ-AA\""))
        #:name "A light palette asks for the dark cursor")
      (assert-true (parameterize ((heks-linux-cursor-size 48))
                     (and (niri-conf-occurs? "xcursor-size 48")
                       (niri-conf-occurs? "XCURSOR_SIZE \"48\"")))
        #:name "One setting moves the compositor's cursor and its clients' together"))

    (test "A Command's Backslash Survives Into The KDL String"
      ;; `niri validate' rejects `\'` and reads `\n` as a newline, while the
      ;; session's own commands quote with shell syntax: the agent's
      ;; lock-and-start line is full of `'\''`.  Written through unescaped, one
      ;; of those made the whole file unparseable, so the validator refused to
      ;; install it and a reconfigure (`hr`) failed on a config it had not been
      ;; asked to change.
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((niri-extra-startups
                                                 (list "printf '%s\\n' '\\''a'\\''")))
                                   (render-niri-config))
                                 "spawn-sh-at-startup \"printf '%s\\\\n' '\\\\''a'\\\\''\"")))
        #:name "A backslash and a quote should be escaped for the KDL string")
      (assert-true (not (invalid-kdl-escape? (render-niri-config)))
        #:name "No command should reach the file with an escape KDL rejects"))

    (test "The Desktop And The Editor Daemon Restart From A Binding"
      ;; Both the desktop's programs and the editor daemon are what a
      ;; reconfigure changes, and both are started by
      ;; the session, so the bindings name what the session starts.  The Emacs
      ;; one used to point at ~/.local/bin/user-script-restart-emacs.bash, a
      ;; file no task in this tree writes any more: the key did nothing at all.
      (assert-true (niri-conf-occurs? "Mod+Ctrl+w")
        #:name "Restarting the desktop should have a binding of its own")
      (assert-true (niri-conf-occurs? "spawn-sh \"heks-session-start restart\"")
        #:name "It should stop the running programs and start them again")
      (assert-true (niri-conf-occurs? "Mod+Ctrl+e")
        #:name "Restarting the editor daemon should keep its binding")
      (assert-true (niri-conf-occurs? "spawn-sh \"heks-session-start emacs\"")
        #:name "It should ask the running daemon to shut down, and start it")
      (assert-true (not (niri-conf-occurs? "user-script-restart-emacs.bash"))
        #:name "Not a script nothing in this tree writes"))

    (test "The Session Starts The Machine's Password Manager"
      ;; The login line and the bar's key glyph are one setting: a
      ;; machine that changed one and not the other would start a vault
      ;; it cannot click.
      ;; The line is asked for on the PATH before it runs - the first word of the
      ;; command, because the default is a Flatpak and `flatpak` is the program
      ;; it starts with - and the setting is still the one thing that decides
      ;; which manager that is.
      (assert-true (niri-conf-occurs?
                    (format #f "command -v ~a >/dev/null 2>&1 && exec ~a ~a"
                            (car (string-tokenize (heks-linux-password-command)))
                            (heks-linux-password-command)
                            (heks-linux-password-startup-args)))
        #:name
        "The session should start the password manager quietly, when it is installed")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-password-command
                                                 "keepassxc")
                                                (heks-linux-password-startup-args
                                                 "--minimized"))
                                   (render-niri-config))
                                 "&& exec keepassxc --minimized")))
        #:name "Another manager and its own quiet flag should come through")
      (assert-true (not (eq? #f (string-contains
                                 (render-niri-config)
                                 "&& exec flatpak run com.onepassword.OnePassword --silent")))
        #:name
        "The default is the Flatpak this tree installs, which is what the dock launches")
      (assert-true (not (eq? #f (string-contains
                                 (render-niri-config)
                                 "command -v flatpak >/dev/null 2>&1")))
        #:name "And the guard asks for the program the command starts with"))

    (test "Natural Scrolling Follows Its Setting"
      (assert-true (not (niri-conf-occurs? "natural-scroll"))
        #:name
        "Natural scrolling should stay off while the setting is disabled")
      (assert-true
        (not (eq? #f (string-contains
                      (parameterize ((niri-natural-scroll? #t))
                        (render-niri-config))
                      "natural-scroll")))
        #:name
        "Enabling the setting should emit natural-scroll into the config"))

    (test "The Pad Follows Its Settings"
      ;; The `touchpad' block is the pad's whole feel, and what the file says
      ;; with nothing set has to be what it always said.  Niri turns a flag on
      ;; by writing it and has no `false' spelling for most of them, so a
      ;; setting that is off writes nothing and leaves libinput's own answer -
      ;; which is why the two flags this file never wrote default to off here,
      ;; and tapping, which it always wrote, defaults to on.
      (assert-equal #:expect "  touchpad {\n    tap\n    \n  }"
        #:got (touchpad-block)
        #:name "With nothing set, the pad's block is the one the file always had")
      (assert-equal #:expect #f
        #:got (parameterize ((niri-tap? #f))
                (string-contains (touchpad-block) "tap"))
        #:name "Tapping off writes no flag at all, which niri reads as no")
      (assert-true (parameterize ((niri-tap-and-drag? #t))
                     (pad-occurs? "drag true"))
        #:name "Tap and drag is niri's `drag', which takes its answer as an argument")
      (assert-true (parameterize ((niri-disable-while-typing? #t))
                     (pad-occurs? "dwt"))
        #:name "Disable-while-typing is niri's `dwt', and the file wrote none")
      (assert-true (parameterize ((niri-click-method 'button-areas))
                     (pad-occurs? "click-method \"button-areas\""))
        #:name "The click method is written in niri's spelling")
      (assert-true (parameterize ((niri-click-method 'clickfinger))
                     (pad-occurs? "click-method \"clickfinger\""))
        #:name "and clickfinger is the other method it has")
      (assert-equal #:expect #f
        #:got (parameterize ((niri-click-method 'default))
                (string-contains (touchpad-block) "click-method"))
        #:name
        "`default' writes nothing: niri has no such value, and neither has `none'")
      (assert-true (parameterize ((niri-scroll-method 'none))
                     (pad-occurs? "scroll-method \"no-scroll\""))
        #:name "No scrolling is niri's `no-scroll'")
      (assert-true (parameterize ((niri-scroll-method 'on-button-down))
                     (pad-occurs? "scroll-method \"on-button-down\""))
        #:name "and scrolling on a button keeps the name this module gives it")
      (assert-equal #:expect #f
        #:got (parameterize ((niri-scroll-method 'default))
                (string-contains (touchpad-block) "scroll-method"))
        #:name "while the device's own method is written as nothing")
      (assert-true (parameterize ((niri-accel-speed 0.35))
                     (pad-occurs? "accel-speed 0.35"))
        #:name "The acceleration is a number niri reads as one")
      (assert-equal #:expect #f
        #:got (string-contains (touchpad-block) "accel-speed")
        #:name "and is written only when a machine sets it")
      (assert-true (parameterize ((niri-accel-profile 'flat))
                     (pad-occurs? "accel-profile \"flat\""))
        #:name "A flat acceleration curve is one of the two niri has")
      (assert-equal #:expect #f
        #:got (parameterize ((niri-accel-profile 'default))
                (string-contains (touchpad-block) "accel-profile"))
        #:name "while `default' writes nothing at all"))

    (test "Extra Keyboard Options Are Composed With Caps To Ctrl"
      (let* ((two '("lv3:ralt_switch" "esperanto:qwerty"))
             (joined "options \"esperanto:qwerty,lv3:ralt_switch,ctrl:nocaps\""))
        (assert-true (not (eq? #f
                               (string-contains
                                (parameterize ((niri-keyboard-options two))
                                  (render-niri-config))
                                joined)))
          #:name "Extra XKB options should be comma-joined with ctrl:nocaps"))
      (let* ((one '("esperanto:qwerty"))
             (joined "options \"esperanto:qwerty,ctrl:nocaps\""))
        (assert-true (not (eq? #f
                               (string-contains
                                (parameterize ((niri-keyboard-options one))
                                  (render-niri-config))
                                joined)))
          #:name "A single extra option should still compose with ctrl:nocaps"))
      (let* ((one '("esperanto:qwerty"))
             (joined "options \"esperanto:qwerty\""))
        (assert-true (not (eq? #f
                               (string-contains
                                (parameterize ((niri-caps-to-ctrl? #f)
                                               (niri-keyboard-options one))
                                  (render-niri-config))
                                joined)))
          #:name "Without ctrl:nocaps the extra options stand alone"))
      (let* ((caps '("ctrl:nocaps"))
             (joined "options \"ctrl:nocaps\""))
        (assert-true (not (eq? #f
                               (string-contains
                                (parameterize ((niri-keyboard-options caps))
                                  (render-niri-config))
                                joined)))
          #:name "Repeated configuration does not generate redundancies")))

    (test "New Windows Take The Focus"
      ;; A window that opens takes the keyboard.  That is niri's own heuristic
      ;; auto-focus and this desktop's default: the config says nothing about
      ;; the policy, and nothing watches for a window that opened behind you,
      ;; because there is none to announce.
      (assert-true (eq? #f
                        (string-contains (render-niri-config)
                                         "strict-new-window-focus-policy"))
        #:name "Niri's heuristic auto-focus should be left alone")
      (assert-true (eq? #f
                        (string-contains (render-niri-config)
                                         "heks-window-notify"))
        #:name "A window that takes the focus has nothing to announce")
      ;; No window this desktop opens asks for the focus by rule: the reference
      ;; that did is gone, and the pickers are layer surfaces.
      (assert-true (not (niri-conf-occurs? "open-focused true"))
        #:name "No window rule asks for the focus any more")
      ;; A machine that would rather not be interrupted turns the policy on:
      ;; `strict-new-window-focus-policy' leaves the focus to windows that
      ;; activate themselves with a valid xdg-activation token - what a window
      ;; launched from a keybinding or the launcher does - and the watcher names
      ;; the rest.
      (let ((quiet (parameterize ((niri-steal-focus? #f))
                     (render-niri-config))))
        (assert-true (not (eq? #f
                               (string-contains quiet
                                                "strict-new-window-focus-policy")))
          #:name "The policy should be stated in a debug block when it is on")
        (assert-true
          (not (eq? #f
                    (string-contains
                     quiet
                     "spawn-sh-at-startup \"flock -n \
${XDG_RUNTIME_DIR:-/tmp/heks-linux-$USER}/heks-window-notify.lock")))
          #:name
          "The watcher should start under a session lock, so a reload starts no second one")))))

(define (spec)
  ;; Niri's startup list follows the init system; the suite pins the target's.
  (parameterize ((init-system 'runit))
    (veritas-run niri-suite)))
