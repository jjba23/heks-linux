;;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; Unit tests for (heks-linux waybar).

;;; IMPORTANT contributor note:
;;;
;;; `assert-true' and friends are *pure constructors*: they return a closure
;;; that the veritas runner later applies to a context.  When such a call sits
;;; in a non-final position of a body (typically inside a `let'), its return
;;; value is unused and Guile's optimizer deletes the call entirely, so the
;;; assertion silently never runs.  Always pass assertions as direct arguments
;;; to `test', as this file does.

;;; Code:

(define-module (veritas unit waybar-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux waybar)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (menu-rows)
  "Return the rows of the system menu that can be picked.

A row is a @code{(label icon command)} list; the rule between two groups of rows
is a plain string, because a rule nobody can select must not look like a row
somebody can."
  (filter list? (waybar-system-menu-entries)))

(define (row-labelled label)
  "Return the system menu row whose label is @var{label}, or @code{#f}."
  (find (lambda (row)
          (equal? (car row) label)) (menu-rows)))

(define (module-option module key)
  "Return @var{key}'s value from the option list of @var{module}, or @code{#f}.

A custom item is a list whose first element names it and whose rest is an alist
of options, so this is how a test asks what the bar will tell waybar about it."
  (assoc-ref (cdr module) key))

(define (css-rule-for id)
  "Return the declaration list of the CSS rule that selects @var{id}, or @code{#f}.

The bar's stylesheet groups modules that share a role into one rule - the
appearance buttons, the readouts, the quiet states - so the selector a given id
appears in changes whenever the grouping does.  Looking the id up inside the
selectors, rather than restating the whole selector here, keeps these tests
about what the bar does and not about how the rules happen to be spelled."
  (let loop ((rules (waybar-css)))
    (cond [(null? rules) #f]
          [(and (pair? (car rules))
             (string? (car (car rules)))
             (string-contains (car (car rules)) id))
           (cdr (car rules))]
          [else (loop (cdr rules))])))

(define (css-values key)
  "Return every value the stylesheet declares under @var{key}.

A menu bar is read as one row, so what matters about its ink is a property of
the whole row: \"every item is painted in the palette's text colour\" is a claim
about this list, not about any one rule."
  (filter-map (lambda (rule)
                (and (pair? rule)
                  (list? (cdr rule))
                  (let ((entry (assoc key (cdr rule))))
                    (and entry (cdr entry)))))
              (waybar-css)))

(define (bar-ink)
  "Return the ink the bar paints its items in.

It is the colour the stylesheet declares on @code{module}, which every item
inherits: taking it from the stylesheet rather than from the palette keeps the
test about one ink rather than about which palette happens to be in use."
  (assoc-ref (assoc-ref (waybar-css)
                        'module)
             'color))

(define waybar-suite
  (suite "Waybar Configuration Suite"
    (test "System Menu At The Far Left"
      ;; A menu bar carries its mark at the far left; this bar
      ;; carries the desktop's own mark there, and the session that
      ;; used to hang off the right edge of the row hangs off that mark
      ;; instead.
      (assert-equal #:expect 'custom/heks-system-menu
        #:got
        (vector-ref (assoc-ref (waybar-conf)
                               'modules-left)
                    0)
        #:name
        "The system menu should be the first thing on the bar")
      (assert-equal #:expect #f
        #:got
        (member 'custom/power
                (vector->list (assoc-ref (waybar-conf)
                                         'modules-right)))
        #:name
        "The power glyph at the end of the row should be gone")
      (assert-equal #:expect #f
        #:got (css-rule-for "#custom-power")
        #:name
        "Its stylesheet rule should be gone with it")
      (assert-equal #:expect (format #f "<span font_family=\"~a\">~a</span>"
                                     (waybar-system-menu-face)
                                     (waybar-system-menu-label))
        #:got
        (assoc-ref (waybar-system-menu-button)
                   'format)
        #:name
        "The first item should wear the machine's mark")
      (assert-equal #:expect "<span font_family=\"DejaVu Sans\">🐧\ufe0e</span>"
        #:got
        (parameterize ((waybar-system-menu-label "🐧\ufe0e")
                       (waybar-system-menu-face "DejaVu Sans"))
          (assoc-ref (waybar-system-menu-button)
                     'format))
        #:name
        "A machine should be able to wear a penguin instead")
      (assert-equal #:expect "Heks"
        #:got
        (parameterize ((waybar-system-menu-label "Heks"))
          (assoc-ref (waybar-system-menu-button)
                     'format))
        #:name
        "A word is left to the bar's own font, not wrapped in the mark's")
      (assert-equal #:expect 1
        #:got
        (length (waybar-mark-characters "🐮\ufe0e"))
        #:name
        "The variation selector should not count as a second character")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-system-menu-button)
                                            'on-click)
                                 "heks-system-menu")))
        #:name "A click should open the system menu")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-system-menu-button)
                                            'on-click-right)
                                 "rofi -replace -show power")))
        #:name
        "The right button should still reach the session in one click")
      (assert-true (not (eq? #f (css-rule-for
                                 "#custom-heks-system-menu")))
        #:name
        "The machine's own item should be styled by a rule of its own"))

    (test "System Menu Rows"
      ;; The system menu's shape: what this machine is, the ways into
      ;; it, then the ways out of the session.  The session rows are
      ;; the power menu's own, so the two menus cannot drift apart.
      (assert-true (not (eq? #f (row-labelled "About This Heks")))
        #:name
        "The menu should answer what this machine is")
      (assert-equal #:expect "heks-about"
        #:got
        (caddr (row-labelled "About This Heks"))
        #:name
        "About should open the generated About window")
      (assert-true (not (eq? #f (row-labelled "Search")))
        #:name
        "Search should be reachable from the menu too")
      (assert-true (not (eq? #f (string-contains
                                 (caddr (row-labelled "Search"))
                                 "rofi -replace -show drun")))
        #:name "Search should open the Rofi launcher")
      (assert-true (not (eq? #f (string-contains
                                 (caddr (row-labelled "Search"))
                                 "sleep")))
        #:name
        "The second Rofi should wait for the menu to close")
      (assert-equal #:expect "heks-power poweroff"
        #:got
        (caddr (row-labelled "Shut Down"))
        #:name
        "The session rows are the power menu's own, and they name heks-power")
      (assert-true (not (eq? #f (row-labelled "Lock")))
        #:name "Locking the session should be one row away")
      (assert-true (not (eq? #f (row-labelled "Log Out")))
        #:name "So should logging out")
      (assert-true (not (eq? #f (any string?
                                     (waybar-system-menu-entries))))
        #:name
        "The groups should be separated by rules nobody can pick")
      (assert-true (not (eq? #f (string-contains (waybar-system-menu)
                                                 "nonselectable")))
        #:name
        "A rule should be printed as a row Rofi cannot select")
      ;; `nonselectable' stops the Return but not the highlight: Rofi's listview
      ;; moves onto any row and asks nobody.  So the pointer is kept from moving
      ;; the selection at all - a click still accepts the row it lands on, which
      ;; is all one click ever did.
      (assert-true (not (eq? #f (string-contains (waybar-system-menu)
                                                 "-no-hover-select")))
        #:name
        "The pointer should not be able to select a rule")
      (assert-true (not (eq? #f (string-contains (waybar-system-menu)
                                                 "ROFI_RETV")))
        #:name "The menu should be a Rofi script-mode menu")
      (assert-true (not (eq? #f (string-contains (waybar-system-menu)
                                                 "-modi")))
        #:name
        "The script should hand itself to Rofi as the mode it opens")
      (assert-true (not (eq? #f (string-contains (waybar-system-menu)
                                                 "location: north west")))
        #:name
        "The menu should drop from the top left, under the logo")
      (assert-true (not (eq? #f (string-contains
                                 (waybar-system-menu)
                                 (format #f "lines: ~a"
                                         (length (waybar-system-menu-entries))))))
        #:name
        "The window should be exactly as tall as its rows")
      (assert-true (not (eq? #f (string-contains (waybar-system-menu)
                                                 "setsid")))
        #:name
        "Every action should be detached from the menu's stdout"))

    (test "About This Heks"
      ;; The first row of the system menu answers what the reference answers
      ;; with its About dialog: what the machine says it is, and not what
      ;; this configuration guesses.
      (assert-true (not (eq? #f (string-contains (waybar-about)
                                                 "/etc/os-release")))
        #:name
        "The window should read what the machine says it runs")
      (assert-true (not (eq? #f (string-contains (waybar-about)
                                                 (format #f "~a"
                                                         (heks-linux-palette)))))
        #:name
        "It should name the palette the desktop is wearing")
      (assert-true (not (eq? #f (string-contains (waybar-about)
                                                 "/proc/uptime")))
        #:name
        "The uptime should not depend on a flag uptime may not have")
      (assert-true (not (eq? #f (string-contains (waybar-about)
                                                 "zenity")))
        #:name
        "It should open a window rather than a second Rofi menu")
      (assert-true (not (eq? #f (string-contains (waybar-about)
                                                 "fyi")))
        #:name
        "A machine with no GTK dialog should still say something")
      (assert-true (not (eq? #f (string-contains (waybar-about)
                                                 "-i applications-system-symbolic")))
        #:name
        "The notification should carry the system icon"))

    (test "Search Glyph"
      ;; Rofi used to hide behind the bar's own label.  It keeps a glyph of its
      ;; own so it is no further away than it was - and it is a status item,
      ;; where the reference keeps its search: at the right end of the row, beside the
      ;; clock, not among the left-hand menus.
      (assert-true (not (eq? #f (member 'custom/heks-search
                                        (vector->list
                                         (assoc-ref (waybar-conf)
                                                    'modules-right)))))
        #:name
        "The launcher should be a status item on the right")
      (assert-equal #:expect #f
        #:got
        (member 'custom/heks-search
                (vector->list (assoc-ref (waybar-conf)
                                         'modules-left)))
        #:name
        "The left of the bar is the machine's menu and what is open, as in the reference")
      (assert-equal #:expect 'custom/heks-search
        #:got
        (let ((modules (vector->list (assoc-ref (waybar-conf)
                                                'modules-right))))
          (list-ref modules
                    (- (length modules)
                       2)))
        #:name
        "It should sit immediately before the clock")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-search)
                                            'format)
                                 "\uf002")))
        #:name
        "It should be the magnifier the search glyph wears")
      (assert-equal #:expect (waybar-icon "\uf002")
        #:got
        (assoc-ref (waybar-search)
                   'format)
        #:name
        "It should name the solid face instead of trusting fallback")
      ;; The solid face is the first choice, and the fallbacks are the faces a
      ;; Debian machine can actually install: trixie carries Font Awesome 4.7
      ;; under the family `FontAwesome' and no Font Awesome 6 at all, so a bar
      ;; that named only the solid face drew boxes on a machine that had every
      ;; glyph in another font.
      (assert-true (string-prefix? "Font Awesome 6 Free Solid" waybar-icon-face)
        #:name "The solid face is the first family the glyphs ask for")
      (assert-true (not (eq? #f (string-contains waybar-icon-face
                                                 "Symbols Nerd Font")))
        #:name "A machine with the symbols font can answer with it")
      (assert-true (not (eq? #f (string-contains waybar-icon-face
                                                 "FontAwesome")))
        #:name "And Font Awesome 4.7's own family name is the last fallback")
      (assert-true (not (eq? #f (assoc-ref (assoc-ref (waybar-css)
                                                      "*")
                                           'font-family)))
        #:name
        "The family belongs on the rule waybar's labels carry")
      (assert-equal #:expect #f
        #:got
        (assoc-ref (assoc-ref (waybar-css)
                              'module)
                   'font-family)
        #:name
        "A family on the module never reaches the labels")
      (assert-equal #:expect #f
        #:got
        (string-contains
         (assoc-ref (assoc-ref (waybar-css)
                               "*")
                    'font-family)
         "Font Awesome")
        #:name
        "A quoted comma list is one family name, so icons are left to fallback")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-search)
                                            'on-click)
                                 "rofi -replace -show drun")))
        #:name "A click should open the launcher")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-search)
                                            'on-click)
                                 "-replace")))
        #:name
        "An open launcher should be replaced, not left to refuse the click")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-search)
                                            'on-click-right)
                                 "rofi -replace -show window")))
        #:name
        "The right button should be the window switcher")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((waybar-search-command
                                                 "fuzzel"))
                                   (assoc-ref (waybar-search)
                                              'on-click))
                                 "fuzzel")))
        #:name
        "The launcher should be pointable at another one from the settings file")
      (assert-equal #:got (css-rule-for "#custom-heks-search")
        #:expect (css-rule-for "#custom-media")
        #:name
        "The magnifier should wear the actions' style"))

    (test "Every Item Explains Itself On Hover"
      ;; On a custom module `tooltip' is a bool and the text lives in
      ;; `tooltip-format' - a string in `tooltip' is silently ignored.
      ;; Most of this bar carried its hover text there, which is exactly
      ;; why most of it had nothing to say.
      (assert-equal #:expect #f
        #:got (module-option (waybar-palette)
                             'tooltip)
        #:name
        "A string in tooltip is a bool waybar ignores")
      (assert-true (not (eq? #f (module-option (waybar-palette)
                                               'tooltip-format)))
        #:name
        "The palette button says which palette is on")
      (assert-true (not (eq? #f (module-option (waybar-clipboard)
                                               'tooltip-format)))
        #:name "So does the clipboard")
      (assert-true (not (eq? #f (module-option (waybar-system-menu-button)
                                               'tooltip-format)))
        #:name "So does the system menu's logo")
      (assert-true (not (eq? #f (module-option (waybar-search)
                                               'tooltip-format)))
        #:name "So does the launcher")
      (assert-true (not (eq? #f (module-option (waybar-wallpaper)
                                               'tooltip-format)))
        #:name "So does the wall picker")
      ;; The readouts that waybar does not document a tooltip for.
      (assert-equal #:expect '()
        #:got
        (filter (lambda (option)
                  (eq? #f (module-option option
                                         'tooltip-format)))
                (list (waybar-backlight)
                      (waybar-battery)
                      (waybar-audio-icon)
                      (waybar-power-profiles)
                      (waybar-clock))))
      ;; The wheel and the spare buttons: a menu bar item that cannot
      ;; be adjusted without opening something is a label, not a control.
      (assert-true (not (eq? #f (module-option (waybar-audio-icon)
                                               'on-scroll-up)))
        #:name "The volume follows the wheel")
      (assert-true (not (eq? #f (module-option (waybar-backlight)
                                               'on-scroll-up)))
        #:name "So does the brightness")
      (assert-true (not (eq? #f (module-option (waybar-media)
                                               'on-click-right)))
        #:name "The music glyph can play and pause without a menu")
      (assert-true (not (eq? #f (module-option (waybar-battery)
                                               'on-click)))
        #:name "The battery reaches the session menu"))

    (test "The Battery Warning Reads On Every Bar"
      ;; The amber and the red are the bar's only colours that are not the
      ;; palette's, and a shade written out by hand cannot know what the bar
      ;; under it is: gruvbox-light's warning sat at 4.25:1.  So the shade is
      ;; measured against the bar's own base and gives way when it cannot be
      ;; read, which is what this pins.
      (assert-equal #:expect '()
        #:got
        (append-map (lambda (name)
                      (parameterize ((heks-linux-palette name))
                        (filter-map
                         (lambda (kind)
                           (let ((ratio (contrast-ratio (waybar-alert-ink kind)
                                                        (waybar-bar-base))))
                             (and (< ratio 4.5) (list name kind ratio))))
                         '(warning critical))))
                    (palette-names))
        #:name "A warning should clear 4.5:1 on every palette's bar"))

    (test "Main Configuration (JSON Source)"
      (assert-true (list? (waybar-conf))
        #:name
        "Waybar config should be a list (convertible to JSON)")
      (assert-equal #:expect 'top
        #:got (assoc-ref (waybar-conf) 'position)
        #:name "Waybar position should be top by default")
      (assert-true (vector? (assoc-ref (waybar-conf)
                                       'modules-left))
        #:name
        "Modules should be represented as vectors for JSON arrays")
      (assert-true (not (eq? #f (member 'custom/mako-dnd
                                        (vector->list
                                         (assoc-ref (waybar-conf)
                                                    'modules-right)))))
        #:name
        "The do-not-disturb indicator should sit on the bar")
      ;; `niri/mode' is not a module waybar has, and `wlr/taskbar' was defined
      ;; but never named in either module list - a block the bar never built.
      (assert-equal #:expect '(#f #f)
        #:got (list (assoc-ref (waybar-conf) 'niri/mode)
                    (assoc-ref (waybar-conf) 'wlr/taskbar))
        #:name
        "Only modules waybar implements should be in the config"))

    (test "Wallpaper Button"
      (assert-true (not (eq? #f (member 'custom/heks-wallpaper
                                        (vector->list
                                         (assoc-ref (waybar-conf)
                                                    'modules-right)))))
        #:name
        "The wallpaper button should sit beside the palette")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-wallpaper) 'on-click)
                                 "skyla pick")))
        #:name
        "Clicking it should open the engine's picker")
      (assert-true (string? (assoc-ref (waybar-wallpaper) 'format))
        #:name "The button is a glyph, not a label")
      (assert-equal #:expect (waybar-icon "\uf03e")
        #:got (assoc-ref (waybar-wallpaper) 'format)
        #:name
        "The glyph should be the picture icon, named in the solid face")
      (assert-true (not (eq? #f (css-rule-for "#custom-heks-palette")))
        #:name
        "The appearance buttons should share one rule")
      (assert-equal #:got (css-rule-for "#custom-heks-palette")
        #:expect (css-rule-for "#custom-heks-wallpaper")
        #:name
        "The palette and the wall chooser should wear one style"))

    (test "Clipboard Button"
      ;; The clipboard glyph is the bar's way into the history the
      ;; compositor keeps: the same picker the keybinding opens.
      (assert-true (not (eq? #f (member 'custom/heks-clipboard
                                        (vector->list
                                         (assoc-ref (waybar-conf)
                                                    'modules-right)))))
        #:name
        "The clipboard button should sit on the bar")
      (assert-equal #:expect 'custom/heks-clipboard
        #:got (car (waybar-clipboard))
        #:name
        "The button should be the bar's own custom item")
      (assert-equal #:expect (waybar-icon "\uf328")
        #:got (assoc-ref (waybar-clipboard) 'format)
        #:name
        "The glyph should be the clipboard, named in the solid face")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-clipboard) 'on-click)
                                 "clipman pick --tool=rofi")))
        #:name
        "Clicking it should browse the clipboard history")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-clipboard) 'on-click)
                                 "pkill -x rofi")))
        #:name
        "An open rofi should be replaced, not left to refuse the click")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((waybar-clipboard-command
                                                 "wl-paste | fzf"))
                                   (assoc-ref (waybar-clipboard)
                                              'on-click))
                                 "wl-paste | fzf")))
        #:name
        "The picker should be pointable at another one from the settings file")
      (assert-equal #:got (css-rule-for "#custom-heks-clipboard")
        #:expect (css-rule-for "#custom-media")
        #:name
        "The clipboard glyph should wear the actions' style"))

    (test "Password Manager Button"
      ;; The reference keeps its passwords in a window nobody puts on the menu
      ;; bar; this desktop keeps them one glyph away, and the glyph
      ;; opens the machine's own password manager rather than one the
      ;; bar hard-codes.
      (assert-true (not (eq? #f (member 'custom/heks-password
                                        (vector->list
                                         (assoc-ref (waybar-conf)
                                                    'modules-right)))))
        #:name
        "The password manager should have a glyph on the bar")
      (assert-equal #:expect 'custom/heks-password
        #:got (car (waybar-password))
        #:name
        "The button should be the bar's own custom item")
      (assert-equal #:expect (waybar-icon "\uf084")
        #:got (assoc-ref (waybar-password) 'format)
        #:name
        "The glyph should be the key, in the solid face that has it")
      ;; The default is the machine's setting, which is also what the
      ;; session starts: one command, two places that cannot drift.
      (assert-equal #:expect (heks-linux-password-command)
        #:got (waybar-password-program)
        #:name
        "The bar should open the machine's password manager")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-password)
                                            'on-click)
                                 (heks-linux-password-command))))
        #:name "Clicking it should open that manager")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-password)
                                            'on-click)
                                 "pkill -x rofi")))
        #:name
        "An open launcher should be replaced, not left to swallow the click")
      ;; The manager starts at login with --silent, so the window is
      ;; already there and has to be raised: only the compositor can
      ;; hand out the activation token that takes.
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-password)
                                            'on-click)
                                 "niri msg action spawn")))
        #:name
        "It should ask the compositor to raise the window it opens")
      (assert-equal #:expect "keepassxc"
        #:got
        (parameterize ((waybar-password-command "keepassxc"))
          (waybar-password-program))
        #:name
        "The bar should be able to choose its own manager")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-password-command
                                                 "flatpak run com.onepassword.OnePassword"))
                                   (assoc-ref (waybar-password)
                                              'on-click))
                                 "flatpak run com.onepassword.OnePassword")))
        #:name
        "A Flatpak install should come through the same setting")
      (assert-equal #:expect (waybar-icon "\uf023")
        #:got
        (parameterize ((waybar-password-icon "\uf023"))
          (assoc-ref (waybar-password) 'format))
        #:name
        "The glyph itself should be a setting too")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((waybar-password-label
                                                 "KeePassXC"))
                                   (assoc-ref (waybar-password)
                                              'tooltip-format))
                                 "KeePassXC")))
        #:name
        "The tooltip should name whichever manager the glyph opens")
      (assert-true (not (eq? #f (module-option (waybar-password)
                                               'tooltip-format)))
        #:name
        "The key should say what it opens")
      (assert-equal #:got (css-rule-for "#custom-heks-password")
        #:expect (css-rule-for "#custom-media")
        #:name
        "The key should wear the actions' style")
      (assert-equal #:got (css-rule-for "#custom-heks-password:hover")
        #:expect (css-rule-for "#custom-media:hover")
        #:name
        "So should its hover"))

    (test "The Bar Wears The Menu Bar Material"
      ;; The reference menu bar: a sheen of light, a lit top edge, a
      ;; hairline at the foot, and text with a shadow so it survives
      ;; the wallpaper.
      (assert-true (not (eq? #f (assoc-ref (assoc-ref (waybar-css)
                                                      "window#waybar")
                                           'background-image)))
        #:name "The bar should carry a sheen, not a flat fill")
      (assert-true (not (eq? #f (assoc-ref (assoc-ref (waybar-css)
                                                      "window#waybar")
                                           'border-top)))
        #:name "The top edge should be lit")
      (assert-true (not (eq? #f (assoc-ref (assoc-ref (waybar-css)
                                                      "window#waybar")
                                           'border-bottom)))
        #:name "The foot of the bar should be drawn")
      (assert-true (not (eq? #f (string-contains
                                 (format #f "~a"
                                         (assoc-ref (assoc-ref (waybar-css)
                                                               'module)
                                                    'text-shadow))
                                 "rgba")))
        #:name
        "The items should carry the menu bar's text shadow")
      (assert-equal #:expect "0px 8px"
        #:got (assoc-ref (css-rule-for "#cpu") 'padding)
        #:name
        "Items should keep the menu bar's tight spacing"))

    (test "The Bar Is A Material, Not A White Slab"
      ;; The bar is the blurred, saturated wallpaper under a tinted
      ;; veil.  These are the numbers that make it one - and the ones
      ;; that stop it from being a milky strip with a grey band under
      ;; it, which is what a strong gloss over a palette background
      ;; drew.
      (assert-equal #:expect "rgba(242, 243, 245, 0.48)"
        #:got
        (parameterize ((heks-linux-palette 'golden-gate-light)
                       (waybar-bar-tint 0))
          (assoc-ref (waybar-bar-bg) 'background))
        #:name
        "A tint of zero should leave the neutral material")
      (assert-equal #:expect "rgba(245, 245, 247, 0.48)"
        #:got
        (parameterize ((heks-linux-palette 'golden-gate-light)
                       (waybar-bar-tint 1))
          (assoc-ref (waybar-bar-bg) 'background))
        #:name
        "A tint of one should leave the palette's own background")
      (assert-equal #:expect "rgba(242, 243, 245, 0.8)"
        #:got
        (parameterize ((heks-linux-palette 'golden-gate-light)
                       (waybar-bar-tint 0)
                       (waybar-bar-opacity 0.8))
          (assoc-ref (waybar-bar-bg) 'background))
        #:name
        "The bar's own opacity should override the palette's")
      (assert-equal #:expect #f
        #:got
        (parameterize ((heks-linux-palette 'golden-gate-light))
          (string-contains
           (assoc-ref (waybar-bar-bg) 'background-image)
           "rgba(0, 0, 0,"))
        #:name
        "The light bar should not darken toward its foot")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-palette
                                                 'catppuccin-mocha))
                                   (assoc-ref (waybar-bar-bg)
                                              'background-image))
                                 "rgba(0, 0, 0,")))
        #:name
        "The smoked bar should keep a shade at its foot")
      ;; A warm palette still gives a light menu bar, not a beige one:
      ;; that is what the tint toward the neutral material is for.
      (assert-equal #:expect "rgba(238, 231, 212, 0.68)"
        #:got
        (parameterize ((heks-linux-palette 'gruvbox-light)
                       (waybar-bar-tint 0.5))
          (assoc-ref (waybar-bar-bg) 'background))
        #:name
        "A beige palette should give a warm-white bar")
      ;; Every number in that material is a setting, not a literal:
      ;; the two neutral greys, the strength of the sheen, and the
      ;; hover veil are the bar's whole look.
      (assert-equal #:expect "rgba(10, 20, 30, 0.48)"
        #:got
        (parameterize ((heks-linux-palette 'golden-gate-light)
                       (waybar-bar-tint 0)
                       (waybar-bar-neutral-light "#0a141e"))
          (assoc-ref (waybar-bar-bg) 'background))
        #:name
        "The light material's grey should be a setting")
      (assert-equal #:expect "rgba(40, 50, 60, 0.68)"
        #:got
        (parameterize ((heks-linux-palette 'catppuccin-mocha)
                       (waybar-bar-tint 0)
                       (waybar-bar-neutral-dark "#28323c"))
          (assoc-ref (waybar-bar-bg) 'background))
        #:name
        "So should the smoked material's")
      (assert-equal
        #:expect
        (string-append "linear-gradient(180deg, rgba(255, 255, 255, 0.000) 0%, "
                       "rgba(255, 255, 255, 0.000) 50%, rgba(255, 255, 255, 0.000) 100%)")
        #:got
        (parameterize ((heks-linux-palette 'golden-gate-light)
                       (waybar-bar-sheen 0))
          (assoc-ref (waybar-bar-bg) 'background-image))
        #:name
        "A sheen of zero should leave a flat strip")
      (assert-equal #:expect "rgba(56, 58, 66, 0.3)"
        #:got
        (parameterize ((heks-linux-palette 'doom-one-light)
                       (waybar-hover-opacity 0.3))
          (assoc-ref (css-rule-for "#cpu:hover")
                     'background))
        #:name
        "The hover veil's strength should be a setting")
      (assert-equal #:expect "3px"
        #:got
        (parameterize ((waybar-hover-radius "3px"))
          (assoc-ref (css-rule-for "#cpu:hover")
                     'border-radius))
        #:name
        "So should its corner radius")
      ;; The escape hatch: CSS nobody wrote a parameter for still has
      ;; a way into the generated file, and it comes last.
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((waybar-extra-css
                                                 "#clock { letter-spacing: 1px; }"))
                                   (waybar-style))
                                 "#clock { letter-spacing: 1px; }")))
        #:name
        "Extra CSS should be appended to the stylesheet")
      (assert-true (string-suffix? "#clock { letter-spacing: 1px; }"
                                   (parameterize ((waybar-extra-css
                                                   "#clock { letter-spacing: 1px; }"))
                                     (waybar-style)))
        #:name
        "The machine's CSS should be the stylesheet's last word"))

    (test "Every Control Lights Up Under The Pointer"
      ;; The menu bar does not tint the item it is about to open,
      ;; it darkens the material under the pointer.  Every item that
      ;; answers a click (or a wheel) should answer the pointer the
      ;; same way, and the ones that answer nothing should not.
      (assert-true (not (eq? #f (css-rule-for "#cpu:hover")))
        #:name "A readout that opens a menu should light up")
      (assert-equal #:got (css-rule-for "#cpu:hover")
        #:expect (css-rule-for "#clock:hover")
        #:name "The clock should wear the same highlight")
      (assert-equal #:got (css-rule-for "#custom-heks-password:hover")
        #:expect (css-rule-for "#custom-media:hover")
        #:name
        "An action should wear the same highlight as its neighbours")
      (assert-equal #:got (css-rule-for "#custom-heks-system-menu:hover")
        #:expect (css-rule-for "#custom-media:hover")
        #:name "The wordmark included")
      (assert-equal #:expect #f
        #:got (css-rule-for "#tray:hover")
        #:name
        "The tray belongs to other programs, so the bar leaves it alone"))

    (test "Do Not Disturb Indicator"
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (waybar-mako-dnd)
                                            'on-click)
                                 "makoctl mode -t do-not-disturb")))
        #:name
        "Clicking the indicator should toggle the mako DND mode"))

    (test "One Ink, No Accent"
      ;; The reference menu bar has no accent colour in it at all: the
      ;; brightest thing there is the frontmost application's name, and
      ;; it is bright because it is bold.  The bar follows that, so the
      ;; palette's accent appears nowhere and every item is painted in
      ;; the same ink - the two battery alarms excepted, which are not
      ;; decoration but the same red the reference turns its battery to.  Each
      ;; alarm has a shade per kind of palette, and both shades are
      ;; allowed here: which one is in the file is decided by the theme,
      ;; not by the test.
      (assert-equal #:expect #f
        #:got (string-contains (format #f "~s"
                                       (waybar-css))
                               "primary")
        #:name
        "The palette's accent should appear nowhere in the bar")
      (assert-equal #:expect #f
        #:got (string-contains (format #f "~s"
                                       (waybar-css))
                               "text-l")
        #:name
        "The bar should not keep a second, dimmer ink")
      (assert-equal #:expect '()
        #:got (remove (lambda (value)
                        (member value
                                (append (list (bar-ink))
                                        (map cdr
                                             (waybar-battery-warning-color))
                                        (map cdr
                                             (waybar-battery-critical-color)))))
                      (css-values 'color))
        #:name
        "Every item should be painted in the palette's one ink")
      (assert-true (not (eq? #f (assoc 'color (css-rule-for "#battery.warning"))))
        #:name
        "The low battery should still be the one exception")
      ;; Hovers are a veil of the bar's own ink, never a colour of their
      ;; own: the power button used to flash red at the cursor.
      (assert-equal #:expect '()
        #:got (remove (lambda (value)
                        (let ((text (format #f "~a" value)))
                          (or (string=? text "transparent")
                            (string-contains text "rgba("))))
                      (css-values 'background))
        #:name
        "Every background should be the strip or a veil of the ink"))

    (test "Keyboard Layout Item"
      ;; A menu bar names a layout in two letters.  Waybar's own
      ;; niri/language module only knows the full name, which is why
      ;; this is a custom item with a label script and a menu behind it.
      (assert-equal #:expect 'custom/heks-language
        #:got (car (waybar-language))
        #:name "The layout should be the bar's own custom item")
      (assert-equal #:expect 8
        #:got (assoc-ref (waybar-language) 'signal)
        #:name
        "The label should repaint on the bar's layout signal")
      (assert-equal #:expect "once"
        #:got (assoc-ref (waybar-language) 'interval)
        #:name
        "The label is not a poll: the menu pokes it")
      ;; The pair are programs of this tree's now, so what is worth asserting
      ;; here is the wiring: the files the bar runs are launchers for
      ;; `(heks-linux layout-menu)', and each carries the setting it cannot read
      ;; on the machine - the codes the label prints, and the offset the menu is
      ;; pinned by.  The reading and the arithmetic have their own cases in
      ;; `layout-menu-spec'.
      (assert-true (not (eq? #f (string-contains (waybar-language-label)
                                                 "heks-linux layout-menu")))
        #:name "The label is the launcher for the module that reads the layouts")
      (assert-true (not (eq? #f (string-contains (waybar-language-label)
                                                 "layout-label-main")))
        #:name "And it calls the label's own entry point")
      ;; The codes travel in the launcher's own expression, and that they survive
      ;; the double-quoted shell assignment is what the execution case below
      ;; proves: it asks a four-layout machine for "NL" and gets it.
      (assert-true (not (eq? #f (string-contains (waybar-language-label)
                                                 "#:codes")))
        #:name "The label is told the codes it prints")
      (assert-true (not (eq? #f (string-contains
                                 (waybar-language-label)
                                 (car (string-split (heks-linux-keyboard-layout)
                                                    #\,)))))
        #:name
        "And the codes are the ones the desktop declares, in the compositor's order")
      (assert-true (not (eq? #f (string-contains (waybar-language-menu)
                                                 "heks-linux layout-menu")))
        #:name "The menu is the launcher for the module that switches")
      (assert-true (not (eq? #f (string-contains
                                 (waybar-language-menu)
                                 (format #f "#:offset ~a"
                                         (waybar-popover-offset)))))
        #:name "And it is pinned by the bar's own offset, not a number of its own"))

    (test "Rounded Bar Styling"
      (assert-equal #:expect "0px"
        #:got
        (assoc-ref (assoc-ref (waybar-css)
                              "window#waybar")
                   'border-radius)
        #:name
        "The floating bar should carry the configured corner radius")
      (assert-equal #:expect "0px"
        #:got
        (parameterize ((waybar-border-radius "0px"))
          (assoc-ref (assoc-ref (waybar-css)
                                "window#waybar")
                     'border-radius))
        #:name
        "The bar corner radius should be overridable"))

    (test "CSS Rules Generation"
      (assert-true (not (null? (waybar-css)))
        #:name "CSS list should not be empty")
      (assert-true (not (eq? #f (assoc-ref (waybar-css)
                                           "window#waybar")))
        #:name "CSS should contain a rule for the waybar window")
      (assert-equal #:expect 'transparent
        #:got (assoc-ref (assoc-ref (waybar-css)
                                    'module)
                         'background)
        #:name
        "Module background should be transparent in CSS"))

    (test "The Bar Keeps The Reference's Proportions"
      ;; The reference menu bar was 22 pixels tall and its menus were set in 13
      ;; pixel type, so the text filled 0.59 of the bar.  Eleven points of the
      ;; same face is 14.7 pixels, but the row also carries icons and a mark
      ;; taller than its text, so the bar is measured against the tallest glyph
      ;; rather than against the letters: 32 holds the row with more air above
      ;; and below it than a letter needs.
      (assert-equal #:expect 32
        #:got (waybar-height)
        #:name "The bar should hold the row without crowding it")
      (assert-true (< (* 14 (/ 96.0 72)) (waybar-height))
        #:name
        "The bar should be taller than the text it carries")
      (assert-equal #:expect 36
        #:got (waybar-popover-offset)
        #:name
        "The windows the bar opens should hang off its bottom edge")
      (assert-equal #:expect 38
        #:got
        (parameterize ((waybar-height 34))
          (waybar-popover-offset))
        #:name
        "And follow it when a machine makes the bar taller"))

    (test "Every Window The Bar Opens Hangs Off The Bar"
      ;; The bar and its menus are two programs, and the only thing they share
      ;; is this offset, so it is computed from the bar rather than written out
      ;; in each of the three menus.
      (assert-true (not (eq? #f (string-contains
                                 (waybar-system-menu)
                                 (format #f "yoffset: ~apx"
                                         (waybar-popover-offset)))))
        #:name "The system menu should be pinned under the bar")
      (assert-true (not (eq? #f (string-contains
                                 (waybar-media-menu)
                                 (format #f "yoffset: ~apx"
                                         (waybar-popover-offset)))))
        #:name "So should the media popover")
      (assert-true (not (eq? #f (string-contains
                                 (waybar-language-menu)
                                 (format #f "#:offset ~a"
                                         (waybar-popover-offset)))))
        #:name "And so should the layout menu, by the offset its launcher carries")
      (assert-equal #:expect #f
        #:got (string-contains (waybar-system-menu)
                               "yoffset: 46px")
        #:name
        "No menu should carry an offset that outlives the bar's height"))

    (test "The Window Module Names What Is In Front"
      ;; The title goes on the bar as plain text and the application's id in the
      ;; tooltip.  Bold markup was tried and is unsafe - the module puts the title
      ;; into its label unescaped, so a title with an angle bracket in it becomes
      ;; an unterminated tag and Pango draws the row unformatted - and the CSS
      ;; weight never reaches this module's label at all.  The row's one heavy item
      ;; is therefore the wordmark at the far left.
      (assert-equal #:expect "{title}"
        #:got
        (assoc-ref (assoc-ref (waybar-conf)
                              'niri/window)
                   'format)
        #:name
        "The title should be plain text, with no markup a window can break")
      (assert-true (not (eq? #f (string-contains
                                 (assoc-ref (assoc-ref (waybar-conf)
                                                       'niri/window)
                                            'tooltip-format)
                                 "{app_id}")))
        #:name
        "The application's id should be reachable in the tooltip")
      ;; The row's one heavy item used to be a wordmark; it is a mark now - a
      ;; picture, which is heavy because it is drawn - and the weight is the
      ;; ordinary one so that a machine which puts a wordmark back gets a word at
      ;; the row's size rather than a bold one beside it.
      (assert-equal #:expect 400
        #:got (assoc-ref (assoc-ref (waybar-css)
                                    "#custom-heks-system-menu")
                         'font-weight)
        #:name
        "The mark is a picture: the row keeps the ordinary weight"))

    (test "The Alarm Colours Follow The Palette"
      ;; The two battery alarms are the only colours on the bar that are not the
      ;; palette's, and a warning is a contrast problem before it is a colour:
      ;; the amber that shouts on a smoked bar disappears into a pale one.
      (assert-true (not (equal? (cdr (assoc 'dark
                                            (waybar-battery-warning-color)))
                                (cdr (assoc 'light
                                            (waybar-battery-warning-color)))))
        #:name "The two shades of the warning should differ")
      (assert-true (not (equal? (cdr (assoc 'dark
                                            (waybar-battery-critical-color)))
                                (cdr (assoc 'light
                                            (waybar-battery-critical-color)))))
        #:name "And the two shades of the alarm")
      (assert-true (parameterize ((heks-linux-palette 'modus-operandi))
                     (not (eq? #f (string-contains
                                   (waybar-style)
                                   (waybar-alert-color
                                    (waybar-battery-warning-color))))))
        #:name
        "A light palette should paint the warning in its own shade"))))

(define (pickable-rows)
  "Return the system menu's rows a person can click, as label and command pairs."
  (map (lambda (row) (list (car row) (caddr row))) (menu-rows)))

(define (menu-line machine label)
  "Return the line @var{machine}'s system menu printed for @var{label}, if any."
  (find (lambda (line) (string-prefix? (string-append label (string (integer->char 0)))
                                       line))
        (string-split (cdr (machine-run machine
                                        (render-script! machine "heks-system-menu"
                                                        (waybar-system-menu))
                                        '()
                                        #:env '("ROFI_RETV=0")))
                      #\newline)))

(define (system-menu-execution)
  (suite "The System Menu, Executed"
    (test "The Bar's Click Opens Rofi On This Very Program"
      ;; The break: a `-modi' that names another file, and a window declared one
      ;; row shorter than the menu it draws - which is a last row nobody can
      ;; reach, and the reason the count is generated rather than written.
      (let* ((machine (test-machine "system-menu-open"))
             (script (render-script! machine "heks-system-menu"
                                     (waybar-system-menu)))
             (run (machine-run machine script '()
                               #:stubs '(("rofi" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The click starts Rofi")
        (let ((call (car (machine-calls machine))))
          (assert-true (not (eq? #f (member "-replace" call)))
            #:name "The menu replaces an open one instead of racing it")
          (assert-true (not (eq? #f (member "-no-hover-select" call)))
            #:name "A pointer cannot land on a rule")
          (assert-true (not (eq? #f (member (format #f "Heks:~a" script) call)))
            #:name "Rofi is handed this file as its own script-mode module")
          (assert-true (not (eq? #f
                                 (find (lambda (word)
                                         (and (string? word)
                                           (string-contains word
                                                            "lines: ")))
                                       call)))
            #:name "The window is sized from the row count"))))

    (test "Every Row The Menu Shows Is One It Can Run"
      ;; The break: a label printed with the icon of the row below it, or a rule
      ;; that Rofi can select and run.  A rule is `nonselectable'; every other
      ;; row carries the icon its entry names.
      (let* ((machine (test-machine "system-menu-rows"))
             (rows (pickable-rows)))
        (assert-equal #:expect (length rows)
          #:got (length (filter (lambda (label)
                                  (not (eq? #f (menu-line machine label))))
                                (map car rows)))
          #:name "Each row the menu lists is printed, by its own label")
        (let ((about (menu-line machine "About This Heks"))
              (wallpaper (menu-line machine "Wallpaper")))
          (assert-true (and about (string-contains about "icon") #t)
            #:name "A row carries the icon its entry names")
          (assert-true (and wallpaper
                         (string-contains wallpaper
                                          "preferences-desktop-wallpaper")
                         #t)
            #:name "And the icon of the row, not of its neighbour"))))

    (test "The Row A Person Chooses Is The Command It Runs"
      ;; The action table is a `case` of shell strings, so the only honest
      ;; question is what a row hands the shell: `run' detaches every action, so
      ;; it is `setsid' that records what a row decided to start.
      (let* ((machine (test-machine "system-menu-action"))
             (script (render-script! machine "heks-system-menu"
                                     (waybar-system-menu)))
             (run (machine-run machine script '("Wallpaper")
                               #:env '("ROFI_RETV=1")
                               #:stubs '(("setsid" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The row runs")
        (assert-equal #:expect '(("setsid" "bash" "-c" "skyla pick"))
          #:got (machine-calls-until machine
                                     (lambda (calls) (pair? calls)))
          #:name "And the command it hands the shell is the row's own")))

    (test "A Row No Menu Has Runs Nothing"
      (let* ((machine (test-machine "system-menu-unknown"))
             (script (render-script! machine "heks-system-menu"
                                     (waybar-system-menu)))
             (run (machine-run machine script '("Frobnicate")
                               #:env '("ROFI_RETV=1")
                               #:stubs '(("setsid" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "An unknown answer is not an error Rofi has to report")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And nothing is started")))))

(define (call-to machine program)
  "Return the call @var{machine} recorded to @var{program}, waiting for a detached one."
  (find (lambda (call)
          (equal? (car call) program))
        (machine-calls-until
         machine
         (lambda (calls)
           (and (find (lambda (call)
                        (equal? (car call) program))
                      calls)
             #t)))))

(define (about-execution)
  (suite "The About Window, Executed"
    (test "It Shows The Machine In The Words The Machine Uses"
      ;; The break: a row that opens a second Rofi, or a field that reads
      ;; `unknown' on the machine it is describing.  The window is a dialog when
      ;; there is one, and its text is what the case reads.
      (let* ((machine (test-machine "about-dialog"))
             (script (render-script! machine "heks-about" (waybar-about)))
             (run (machine-run machine script '()
                               #:stubs '(("zenity" "exit 0")
                                         ("setsid" "exit 0")
                                         ("niri" "printf 'niri 25.08\n'")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The window opens")
        ;; The dialog is started detached through `setsid', so that is the call
        ;; carrying the whole argument vector - and the part a substring
        ;; assertion cannot see.
        (let ((dialog (call-to machine "setsid")))
          (assert-true (not (eq? #f dialog))
            #:name "A machine with zenity gets the dialog, detached")
          (assert-equal #:expect '("setsid" "zenity" "--info")
            #:got (and dialog (list-head dialog 3))
            #:name "It is zenity, in its info mode")
          (assert-true (and dialog
                         (find (lambda (word)
                                 (and (string? word)
                                   (string-contains word
                                                    "--title=About This Heks")))
                               dialog)
                         #t)
            #:name "It is the About window, by title"))))

    (test "A Machine With No Dialog Still Says What It Is"
      ;; The fallback is the notification daemon, and its text is the dialog's
      ;; with the markup taken out: a notification showing <b> tags is a
      ;; fallback that reads as a bug.
      (let* ((machine (test-machine "about-fallback"))
             (script (render-script! machine "heks-about" (waybar-about)))
             (run (machine-run machine script '()
                               #:without '("zenity")
                               #:stubs '(("fyi" "exit 0")
                                         ("niri" "printf 'niri 25.08\n'")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The fallback runs")
        (let* ((notification (call-to machine "fyi"))
               (text (if notification (last notification) "")))
          (assert-true (not (eq? #f notification))
            #:name "The notification daemon is what says it")
          (assert-true (and (string-contains text "Kernel") #t)
            #:name "The fields are there")
          (assert-true (eq? #f (string-contains text "<b>"))
            #:name "And the markup is not"))))

    (test "With Neither, The Fields Still Reach A Person"
      (let* ((machine (test-machine "about-stdout"))
             (script (render-script! machine "heks-about" (waybar-about)))
             (run (machine-run machine script '()
                               #:without '("zenity" "fyi")
                               #:stubs '(("niri" "printf 'niri 25.08\n'")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "It prints instead of failing")
        (assert-true (not (eq? #f (string-contains (cdr run) "Startup Disk")))
          #:name "And the startup disk is one of the fields")))
    (test "The Palette It Shows Is The One That Was Rendered"
      (let* ((machine (test-machine "about-palette"))
             (script (parameterize ((heks-linux-palette 'nord))
                       (render-script! machine "heks-about" (waybar-about))))
             (run (machine-run machine script '()
                               #:without '("zenity")
                               #:stubs '(("fyi" "exit 0")
                                         ("niri" "printf 'niri 25.08\n'")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The window opens")
        (let* ((notification (call-to machine "fyi"))
               (text (if notification (last notification) "")))
          (assert-true (and (string-contains text "nord") #t)
            #:name "The palette is the one the render baked in"))))))

(define (playerctl-stub track)
  "Return a @command{playerctl} stub that reports @var{track} and a playing state."
  (format #f "case \"$1\" in
    metadata) printf '%s\\n' ~a ;;
    status) printf 'Playing\\n' ;;
esac
exit 0"
          (format #f "'~a'" track)))

(define (rofi-answering answer)
  "Return a @command{rofi} stub that answers every menu with @var{answer}."
  (format #f "printf '%s\\n' ~a
exit 0"
          (if (string-null? answer) "''" (format #f "'~a'" answer))))

(define (niri-layouts listing)
  "Return a @command{niri} stub whose keyboard-layouts is @var{listing}.

The listing is the shape the label and its menu parse: a header line, then one
row per layout, the one in use marked with a star in the second column."
  (format #f "case \"$*\" in
    'msg keyboard-layouts') printf '%s\\n' ~a ;;
esac
exit 0"
          (format #f "'~a'" listing)))

(define (media-execution)
  (suite "The Media Popover, Executed"
    (test "The Row A Person Picks Is The Player Command It Runs"
      ;; The break: a menu whose row labels and commands disagree, which a
      ;; substring assertion cannot see - both strings are in the file either
      ;; way.  What the player is asked is the assertion.
      (let* ((machine (test-machine "media-next"))
             (script (render-script! machine "heks-media-menu"
                                     (waybar-media-menu)))
             (run (machine-run machine script '()
                               #:stubs (list (list "playerctl"
                                                   (playerctl-stub "Song — Band"))
                                             (list "rofi" (rofi-answering "Next track"))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The popover closes")
        (assert-true (not (eq? #f (member '("playerctl" "next")
                                          (machine-calls machine))))
          #:name "The chosen row asks the player for the next track")))

    (test "A Closed Popover Skips Nothing"
      (let* ((machine (test-machine "media-cancel"))
             (script (render-script! machine "heks-media-menu"
                                     (waybar-media-menu)))
             (run (machine-run machine script '()
                               #:stubs (list (list "playerctl"
                                                   (playerctl-stub "Song — Band"))
                                             (list "rofi" (rofi-answering ""))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Closing the menu is not an error")
        (assert-true (eq? #f (member '("playerctl" "next")
                                     (machine-calls machine)))
          #:name "And nothing is skipped")))

    (test "The Headline Has No Markup For A Theme To Misread"
      ;; The track is somebody else's text: a title carrying angle brackets is
      ;; a title, not an instruction to the theme's markup renderer.
      (let* ((machine (test-machine "media-markup"))
             (script (render-script! machine "heks-media-menu"
                                     (waybar-media-menu)))
             (run (machine-run machine script '()
                               #:stubs (list (list "playerctl"
                                                   (playerctl-stub "<b>Loud</b> & Fast"))
                                             (list "rofi" (rofi-answering ""))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The popover opens")
        (let* ((menu (find (lambda (call) (equal? (car call) "rofi"))
                           (machine-calls machine)))
               (headline (and menu (list-ref menu 6))))
          (assert-true (and headline (eq? #f (string-contains headline "<")) #t)
            #:name "The angle brackets are gone")
          (assert-true (and headline (eq? #f (string-contains headline "&")) #t)
            #:name "And so is the ampersand"))))))

(define (language-execution)
  (suite "The Keyboard Layout Pair, Executed"
    (test "The Label Prints The Two Letters Of The Layout In Use"
      (let* ((machine (test-machine "language-label"))
             (script (parameterize ((heks-linux-keyboard-layout "us,nl,de"))
                       (render-script! machine "heks-language-label"
                                       (waybar-language-label))))
             (tree (format #f "HEKS_LINUX_CLONE=~a"
                           (dirname (source-tree "heks-linux/layout-menu"))))
             (run (machine-run machine script '()
                               #:env (list tree)
                               #:stubs (list (list "niri"
                                                   (niri-layouts "Keyboard layouts
  0 English (US)
 * 1 Dutch
  2 German"))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The label answers")
        (assert-equal #:expect "NL"
          #:got (cdr run)
          #:name "The layout in use is named in the two letters a bar has room for")))

    (test "A Layout Nobody Configured Is Named, Not Numbered"
      ;; The fallback: somebody edited niri by hand and the bar does not know
      ;; the code - showing the compositor's name beats showing nothing.
      (let* ((machine (test-machine "language-unknown"))
             (script (parameterize ((heks-linux-keyboard-layout "us,nl"))
                       (render-script! machine "heks-language-label"
                                       (waybar-language-label))))
             (tree (format #f "HEKS_LINUX_CLONE=~a"
                           (dirname (source-tree "heks-linux/layout-menu"))))
             (run (machine-run machine script '()
                               #:env (list tree)
                               #:stubs (list (list "niri"
                                                   (niri-layouts "Keyboard layouts
  0 English (US)
 * 2 Français"))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The label answers")
        (assert-equal #:expect "Français"
          #:got (string-trim-both (cdr run))
          #:name "A layout the list does not know is shown by the name niri gives it")))

    (test "Picking The Last Layout Steps Back Once, Not Forward Twice"
      ;; The break: a menu that always steps `next' walks the whole list to
      ;; reach the layout before the first one - three switch commands where one
      ;; reads the same and feels broken.
      (let* ((machine (test-machine "language-menu-back"))
             (script (parameterize ((heks-linux-keyboard-layout "us,nl,de"))
                       (render-script! machine "heks-language-menu"
                                       (waybar-language-menu))))
             (tree (format #f "HEKS_LINUX_CLONE=~a"
                           (dirname (source-tree "heks-linux/layout-menu"))))
             (run (machine-run machine script '()
                               #:env (list tree)
                               #:stubs (list (list "niri"
                                                   (niri-layouts "Keyboard layouts
 * 0 English (US)
  1 Dutch
  2 German"))
                                             (list "rofi" (rofi-answering "  German"))
                                             (list "pkill" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The menu closes")
        (assert-equal #:expect '(("niri" "msg" "action" "switch-layout" "prev"))
          #:got (filter (lambda (call)
                          (equal? (list-head call 3) '("niri" "msg" "action")))
                        (machine-calls machine))
          #:name "One step back is the short way to the last layout")))

    (test "The Menu Pokes The Bar So The Label Repaints"
      (let* ((machine (test-machine "language-menu-poke"))
             (script (parameterize ((heks-linux-keyboard-layout "us,nl"))
                       (render-script! machine "heks-language-menu"
                                       (waybar-language-menu))))
             (tree (format #f "HEKS_LINUX_CLONE=~a"
                           (dirname (source-tree "heks-linux/layout-menu"))))
             (run (machine-run machine script '()
                               #:env (list tree)
                               #:stubs (list (list "niri"
                                                   (niri-layouts "Keyboard layouts
 * 0 English (US)
  1 Dutch"))
                                             (list "rofi" (rofi-answering "  Dutch"))
                                             (list "pkill" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The menu closes")
        (assert-true (not (eq? #f (member '("pkill" "-RTMIN+8" "waybar")
                                          (machine-calls machine))))
          #:name "The bar is poked, so the label is not a poll")))))

(define (spec)
  (veritas-run waybar-suite (system-menu-execution) (about-execution)
    (media-execution) (language-execution)))
