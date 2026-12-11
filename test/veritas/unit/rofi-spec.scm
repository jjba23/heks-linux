;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux rofi).
;;
;; Assertions are passed straight to `test' on purpose: `assert-*' returns a
;; closure whose value is dropped in a non-final position, which lets Guile's
;; optimizer delete the call before the runner can execute it.  See the note
;; in waybar-spec.scm for the full explanation.

;;; Code:

(define-module (veritas unit rofi-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux power-menu)
  #:use-module (heks-linux rofi)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux palette)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 string-fun)
  #:export (spec))

(define (string-occurs? haystack needle)
  "Return @code{#t} when @var{needle} appears inside @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (stages-in-order? script stages)
  "Whether @var{stages} occur in @var{script} in that order."
  (let loop ((rest stages) (at 0))
    (if (null? rest)
      #t
      (let ((index (string-contains script (car rest) at)))
        (and index (loop (cdr rest) index))))))

(define rofi-suite
  (suite "Rofi Configuration and Theming"
    (test "A Launcher Click Replaces An Open Launcher"
      ;; `pkill rofi || rofi ...' ran the launcher only when none was open:
      ;; pressing the key twice closed the launcher and opened nothing.
      (assert-equal #:expect "rofi -replace -show drun"
        #:got (rofi-relaunch-command "rofi -show drun")
        #:name "Rofi's own -replace takes the seat in one step")
      (assert-true (string-occurs? (rofi-relaunch-command "heks-media-menu")
                                   "pkill -x rofi")
        #:name "A script menu asks the open launcher to leave first")
      (assert-true (string-occurs? (rofi-relaunch-command "heks-media-menu")
                                   "heks-media-menu")
        #:name "The command always runs, launcher open or not"))

    (test "The Selected Row Keeps Its Ink"
      ;; A selected row is drawn on the palette's accent.  Using the background
      ;; as its ink works on a dark palette and disappears on a light one, so
      ;; the theme asks the palette which ink reads.
      (let ((ink (get-color (heks-linux-palette)
                            (if (is-dark-palette (heks-linux-palette))
                              'background
                              'text))))
        (assert-equal #:expect ink
          #:got
          (assoc-ref (assoc-ref (rofi-theme) "element selected")
                     'text-color)
          #:name
          "The selection's text takes the ink that reads on the accent")
        (assert-equal #:expect ink
          #:got
          (assoc-ref (assoc-ref (rofi-theme) "button selected")
                     'text-color)
          #:name "So does the mode pill in use")
        (assert-equal #:expect #f
          #:got
          (assoc-ref (assoc-ref (rofi-theme) "element-text") 'text-color)
          #:name
          "Row text inherits the selection's ink rather than overriding it")))

    (test "Every Launcher Surface Reads Under Every Palette"
      ;; Contrast is a measurement, not a guess: whether a palette is dark says
      ;; nothing about how light its accent is, so fifteen palettes drew the
      ;; selected row at 1.5:1 and a dozen drew the prompt label - the accent on
      ;; its own panel - below 4.5:1.  Each ink is chosen by measurement now and
      ;; the floors are pinned here: 4.5:1 for text, 3:1 for the one control
      ;; drawn as a dot rather than as a word.
      (assert-equal #:expect '()
        #:got
        (append-map (lambda (name)
                      (parameterize ((heks-linux-palette name))
                        (let* ((theme (rofi-theme))
                               (palette (heks-linux-palette))
                               (panel (get-color palette 'background))
                               ;; The search field is `background-l' at 0.42
                               ;; over the panel: a lighter surface than the
                               ;; panel, and the one the field's ink sits on.
                               (field (mix-colors panel
                                                  (get-color palette
                                                             'background-l)
                                                  #:weight 0.42))
                               (row (lambda (surface)
                                      (assoc-ref theme surface)))
                               (ink (lambda (surface)
                                      (assoc-ref (row surface)
                                                 'text-color)))
                               (checks
                                (list (list "selected row"
                                            (ink "element selected")
                                            (assoc-ref (row "element selected")
                                                       'background-color)
                                            4.5)
                                      (list "selected pill"
                                            (ink "button selected")
                                            (assoc-ref (row "button selected")
                                                       'background-color)
                                            4.5)
                                      (list "prompt" (ink "prompt") panel 4.5)
                                      (list "message" (ink "message") panel 4.5)
                                      (list "entry" (ink "entry") field 4.5)
                                      (list "close dot"
                                            (ink "button-light-close")
                                            field
                                            3.0))))
                          (filter-map
                           (lambda (check)
                             (let ((ratio (contrast-ratio (second check)
                                                          (third check))))
                               (and (< ratio (fourth check))
                                 (list name (first check) ratio))))
                           checks))))
                    (palette-names))
        #:name "Every ink should clear its floor on every palette"))

    (test "The List Has A Slim Scrollbar"
      (assert-equal #:expect "5px"
        #:got
        (assoc-ref (assoc-ref (rofi-theme) "scrollbar") 'handle-width)
        #:name "The scrollbar should be a hairline, not a cage")
      (assert-equal #:expect "true"
        #:got (assoc-ref (assoc-ref (rofi-theme) "listview") 'scrollbar)
        #:name "The list should show where it ends"))

    (test "Rofi Config String Template"
      (assert-true (string-occurs?
                    (rofi-configuration)
                    (format #f "font: \"~a 14\""
                            (heks-linux-sans-font)))
        #:name
        "Configuration should inject the configured sans font")
      (assert-true (string-occurs? (rofi-configuration)
                                   "show-icons: true")
        #:name "Icons should be enabled by default")
      (assert-true (string-occurs? (rofi-configuration)
                                   "@theme \"./sss-theme.rasi\"")
        #:name "Config must reference the generated theme file")
      ;; The command-line mode opens a terminal.  `wezterm' was one person's
      ;; machine written into the launcher: neither distribution's list carries
      ;; it, and the terminal the session and every keybinding start is Kitty.
      (assert-true (string-occurs? (rofi-configuration) "terminal: \"kitty\"")
        #:name "The command-line mode opens the session's terminal"))

    (test "The Config Names No Keys Rofi Ignores"
      ;; `fullscreen' and `hide-scrollbar' are Rofi 1 options Rofi 2 still
      ;; accepts and no widget reads.  Written out, they say the launcher's
      ;; window and list are configured when nothing has read either value.
      (assert-equal #:expect '(#f #f)
        #:got (list (string-occurs? (rofi-configuration) "fullscreen:")
                    (string-occurs? (rofi-configuration) "hide-scrollbar:"))
        #:name "A key that reaches no widget should not be in the config"))

    (test "Rofi Script Modes Registered"
      (assert-true (string-occurs? (rofi-configuration)
                                   "drun,run,ssh,window,power:")
        #:name
        (string-append "The launcher, command line, hosts, window switcher and "
                       "power modes should be registered"))
      (assert-true (string-occurs? (rofi-configuration)
                                   (rofi-theme-menu-filename))
        #:name "The theme picker mode should be registered")
      (assert-true (string-occurs? (rofi-configuration)
                                   (rofi-power-menu-filename))
        #:name "The power mode should point at the generated script"))

    (test "Every Mode Is A Clickable Button"
      ;; The display names are not decoration: Rofi draws the mode switcher out
      ;; of them, so a mode without one is a mode whose button has no label -
      ;; which is how a launcher ends up with six functionalities and one
      ;; discoverable one.
      (assert-true (string-occurs? (rofi-configuration) "display-drun:")
        #:name "The launcher mode should have a name")
      (assert-true (string-occurs? (rofi-configuration) "display-run:")
        #:name "So should the command-line mode")
      (assert-true (string-occurs? (rofi-configuration) "display-ssh:")
        #:name "So should the hosts mode")
      (assert-true (string-occurs? (rofi-configuration) "display-window:")
        #:name "So should the window switcher")
      (assert-true (string-occurs? (rofi-configuration) "display-power:")
        #:name "So should the session menu")
      (assert-true (string-occurs? (rofi-configuration) "display-theme:")
        #:name "So should the palette picker")
      ;; The row is drawn only if the widget is in the mainbox's children.
      (assert-equal #:expect "[ inputbar, mode-switcher, message, listview ]"
        #:got
        (assoc-ref (assoc-ref (rofi-theme)
                              "mainbox")
                   'children)
        #:name "The mode row should sit under the search field")
      (assert-true (not (eq? #f (assoc-ref (rofi-theme)
                                           "mode-switcher")))
        #:name "The mode row should have a rule of its own")
      (assert-equal #:expect "pointer"
        #:got
        (assoc-ref (assoc-ref (rofi-theme)
                              "button")
                   'cursor)
        #:name "A mode button should say it can be clicked")
      (assert-true (not (eq? #f (assoc-ref (rofi-theme)
                                           "button selected")))
        #:name "The mode in use should be told apart from the others")
      ;; Rofi 2 drew the border twice - a second inset pill on the shorter
      ;; labels - so the pill is a fill now, with no stroke to double.
      (assert-equal #:expect "18px"
        #:got
        (assoc-ref (assoc-ref (rofi-theme) "button") 'border-radius)
        #:name "The mode pill radius should be a literal, not an oversized one")
      (assert-equal #:expect "0px"
        #:got (assoc-ref (assoc-ref (rofi-theme) "button") 'border)
        #:name "The pill should have no border for Rofi 2 to draw twice")
      (assert-equal #:expect
        (hex-to-rgba (get-color (heks-linux-palette)
                                'background-l)
                     #:alpha 0.35)
        #:got (assoc-ref (assoc-ref (rofi-theme) "button") 'background-color)
        #:name "An unselected pill should be a translucent fill"))

    (test "Rofi Theme (AList Structure)"
      (assert-true (list? (rofi-theme))
        #:name "Theme should be a list (AList)")
      (assert-true (not (eq? #f (assoc-ref (rofi-theme) "*")))
        #:name "Should contain a global wildcard '*' section")
      (assert-equal #:expect "transparent"
        #:got
        (assoc-ref (assoc-ref (rofi-theme)
                              "*")
                   'background-color)
        #:name "Global background-color should be transparent")
      ;; The rows have no text colour of their own: `element-text' inherits the
      ;; one on the root rule.  Rofi resolves that inheritance through
      ;; `text-color' and falls back on black for anything unset, so a theme
      ;; that spells the ink `foreground' leaves every row black - readable on a
      ;; light palette and invisible on a dark one.
      (assert-equal #:expect (get-color (heks-linux-palette) 'text)
        #:got
        (assoc-ref (assoc-ref (rofi-theme) "*") 'text-color)
        #:name
        "The global ink should be the palette's text colour, via text-color")
      (assert-equal #:expect #f
        #:got
        (assoc-ref (assoc-ref (rofi-theme) "*") 'foreground)
        #:name "The legacy foreground name should be gone")
      (assert-equal #:expect "18px"
        #:got
        (assoc-ref (assoc-ref (rofi-theme)
                              "window")
                   'border-radius)
        #:name "The search panel should be softly rounded")
      ;; The launcher wears the same hairline as a mako banner: one
      ;; pixel of the palette's secondary text colour at 15% opacity.
      ;; A zero-pixel border left the panel edgeless against a
      ;; wallpaper of its own tone, and a full-opacity colour turned
      ;; it into the hard frame the rest of the system avoids.
      (assert-equal #:expect "1px"
        #:got
        (assoc-ref (assoc-ref (rofi-theme)
                              "window")
                   'border)
        #:name
        "The launcher should carry a one-pixel hairline")
      (assert-equal #:expect (hex-to-rgba (get-color (heks-linux-palette)
                                                     'text-l)
                                          #:alpha 0.15)
        #:got
        (assoc-ref (assoc-ref (rofi-theme)
                              "window")
                   'border-color)
        #:name
        "The hairline should be the secondary text colour at 15% opacity"))

    (test "The Inputbar Carries One Button"
      ;; A window's controls have three dots; this one keeps only the red
      ;; one.  Clearing the line and cycling modes are keystrokes
      ;; (C-u, Shift+Tab), not dots to click, and a window with one
      ;; button in it says "this closes" instead of offering a row of
      ;; controls nobody reaches for.
      (assert-true (string-occurs?
                    (assoc-ref (assoc-ref (rofi-theme) "inputbar")
                               'children)
                    "button-light-close")
        #:name "The inputbar should carry the red close dot")
      (assert-equal #:expect #f
        #:got
        (string-occurs?
         (assoc-ref (assoc-ref (rofi-theme) "inputbar")
                    'children)
         "button-light-clear")
        #:name "The yellow clear dot should be gone")
      (assert-equal #:expect #f
        #:got
        (string-occurs?
         (assoc-ref (assoc-ref (rofi-theme) "inputbar")
                    'children)
         "button-light-mode")
        #:name "The green mode dot should be gone")
      (assert-equal #:expect #f
        #:got (assoc-ref (rofi-theme) "button-light-clear")
        #:name "The clear dot's rule should be gone too")
      (assert-equal #:expect #f
        #:got (assoc-ref (rofi-theme) "button-light-mode")
        #:name "The mode dot's rule should be gone too")
      (assert-true (not (eq? #f (assoc-ref (rofi-theme)
                                           "button-light-close")))
        #:name "The close dot should still be a real button"))

    (test "Power Menu Script"
      ;; The rows are `(heks-linux power-menu)'s, and its own cases read them; what
      ;; is worth asserting here is the wiring: the file Rofi runs is the launcher
      ;; for that table, so the rows Rofi lists and the rows a case reads are the
      ;; same rows.
      (assert-true (string-occurs? (make-rofi-power-menu-script)
                                   "heks-linux power-menu")
        #:name "The file Rofi runs is the launcher for the table")
      (assert-true (string-occurs? (make-rofi-power-menu-script) "#!/usr/bin/env bash")
        #:name "And it is a program a script mode can start"))

    (test "Theme Picker Script"
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "#!/usr/bin/env bash")
        #:name "The theme picker must be a Bash script")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "maak install-theme")
        #:name
        "Choosing a palette must re-render the palette-dependent configs")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "local-settings.scm")
        #:name
        "Choosing a palette must persist itself as a local override"))

    (test "Theme Picker Offers Every Palette With A Swatch"
      ;; One row per palette plus the `*' fallback that keeps an
      ;; unknown name from rendering an empty swatch.
      (assert-equal #:expect (1+ (length (palette-names)))
        #:got
        (length (filter (lambda (line)
                          (string-occurs? line
                                          "printf '%s %s %s %s'"))
                        (string-split
                         (make-rofi-theme-menu-script)
                         #\newline)))
        #:name
        "Every registered palette should get a swatch table row")
      (assert-true (every (lambda (p)
                            (string-occurs? (make-rofi-theme-menu-script)
                                            (format #f "\"~a\"" p)))
                          (palette-names))
        #:name "Every registered palette should be listed")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   (format #f
                                           "~a) printf '%s %s %s %s' '~a' '~a' '~a' '~a'"
                                           'heavy-metal
                                           (get-color 'heavy-metal
                                                      'background)
                                           (get-color 'heavy-metal
                                                      'primary)
                                           (get-color 'heavy-metal
                                                      'background-l)
                                           (get-color 'heavy-metal
                                                      'text)))
        #:name
        "A swatch should be painted from the palette's own colours"))

    (test "Theme Picker Wears The Right Emacs Theme"
      (assert-true (string-occurs?
                    (make-rofi-theme-menu-script)
                    "heavy-metal) printf '%s' 'ef-tritanopia-dark'")
        #:name
        "A palette should carry the Emacs theme it wears, not a rename of its own name")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "emacsclient --eval")
        #:name
        "The running Emacs should be told about the theme instead of waiting for a restart"))

    (test "Theme Picker Caches Its Swatches"
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "SWATCH_DIR=")
        #:name
        "The swatches should be cached outside the config")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "SWATCH_SIG=")
        #:name
        "A palette change should invalidate the cached swatches exactly once")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "magick")
        #:name "ImageMagick should draw the swatches"))

    (test "Theme Picker Knows Which Palette Is Running"
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   (format #f "CURRENT=\"~a\""
                                           (heks-linux-palette)))
        #:name
        "The picker should know which palette is currently active"))

    (test "Theme Picker Reports Its Progress"
      ;; A switch takes seconds; silence for seconds reads as a hang.
      (assert-true (stages-in-order? (make-rofi-theme-menu-script)
                                     '("progress settings"
                                       "progress rendering"
                                       "progress wallpaper"
                                       "progress emacs"
                                       "progress done"))
        #:name
        "The picker should write its stages in the order it does them")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "progress failed")
        #:name "A switch that fails should say so")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "heks-theme-progress")
        #:name
        "The stage should be written where the gallery page reads it")

      ;; One notification, edited as the work happens: two
      ;; notifications for one switch is a stack to clear afterwards.
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "fyi -p")
        #:name
        "The picker should keep the id of the notification it opened")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "fyi -r")
        #:name
        "The picker should edit that notification rather than add another")
      ;; fyi prints "id=33", not "33": handing that straight to -r is
      ;; rejected as an invalid id.
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "${NOTIFICATION#id=}")
        #:name
        "The id prefix fyi prints should be stripped before reuse")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "-i applications-graphics-symbolic")
        #:name "A palette switch should carry the palette icon")
      (assert-true (string-occurs? (make-rofi-theme-menu-script)
                                   "-i dialog-error-symbolic")
        #:name "A failed switch should carry the error icon"))))

(define (power-menu-execution)
  (suite "The Power Menu, Executed"
    (test "Every Row Ends The Session Through Heks-Power"
      ;; The break this catches: a row naming `systemctl' on Void, where the
      ;; command does not exist - the menu closes, nothing happens, and the
      ;; person clicks it again.  The lock row is the session's own command.
      ;;
      ;; A case that sets something up returns its assertions as a list: an
      ;; assertion built inside `for-each` is a closure whose value is dropped,
      ;; and Guile's optimizer deletes the call before the runner applies it.
      (let* ((machine (test-machine "rofi-power"))
             (script (render-script! machine "heks-rofi-power-menu"
                                     (make-rofi-power-menu-script)))
             (tree (format #f "HEKS_LINUX_CLONE=~a" (dirname (source-tree))))
             (expected '(("Lock" . ("loka" "--lock"))
                         ("Log Out" . ("heks-power" "logout"))
                         ("Suspend" . ("heks-power" "suspend"))
                         ("Hibernate" . ("heks-power" "hibernate"))
                         ("Reboot" . ("heks-power" "reboot"))
                         ("Shut Down" . ("heks-power" "poweroff")))))
        (append (map (lambda (entry)
                       (machine-run machine script (list (car entry))
                                    #:env (list "ROFI_RETV=1" tree)
                                    #:stubs '(("heks-power" "exit 0")
                                              ("loka" "exit 0")))
                       (assert-equal #:expect (list (cdr entry))
                         #:got (machine-calls machine)
                         #:name (format #f "~a runs ~a"
                                        (car entry)
                                        (string-join (cdr entry) " "))))
                     expected)
                (list (begin
                        (machine-run machine script '("Frobnicate")
                                     #:env (list "ROFI_RETV=1" tree)
                                     #:stubs '(("heks-power" "exit 0")))
                        (assert-equal #:expect '()
                          #:got (machine-calls machine)
                          #:name "A row no menu has runs nothing"))))))

    (test "The Rows It Lists Are The Rows It Can Run"
      (let* ((machine (test-machine "rofi-power-list"))
             (script (render-script! machine "heks-rofi-power-menu"
                                     (make-rofi-power-menu-script)))
             (run (machine-run machine script '()
                               #:env (list "ROFI_RETV=0"
                                           (format #f "HEKS_LINUX_CLONE=~a"
                                                   (dirname (source-tree)))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Listing the menu succeeds")
        (assert-equal #:expect (map car (rofi-power-menu-entries))
          #:got (remove string-null?
                        (map (lambda (line)
                               (car (string-split line (integer->char 0))))
                             (string-split (cdr run) #\newline)))
          #:name "One line per entry, labelled the way the row is chosen")))))

(define (source-tree)
  "Return the `src` directory the modules under test are loaded from.

The launcher takes the checkout's root, which is this directory's parent: a
launcher told about `src` looks for `src/src`, and that is what the first version
of this case said to it.


The rendered power menu is a launcher now, and a launcher that is run in a case
has to be told which tree to read its module from - the same answer the machine's
own `heks-rofi-power-menu' finds by looking.
  "
  (or (find (lambda (directory)
              (file-exists? (format #f "~a/heks-linux/power-menu.scm" directory)))
            %load-path)
    "src"))

(define (spec)
  (veritas-run rofi-suite (power-menu-execution)))
