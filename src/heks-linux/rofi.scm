;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux rofi)
  #:declarative? #t
  #:use-module (heks-linux bridges)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 string-fun)
  #:use-module (srfi srfi-1)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (install-rofi-config rofi-theme
                                rofi-icon-theme
                                rofi-configuration
                                rofi-config-filename
                                rofi-theme-filename
                                rofi-config-dir
                                rofi-power-menu-filename
                                rofi-power-menu-dir
                                make-rofi-power-menu-script
                                rofi-theme-menu-filename
                                rofi-theme-menu-dir
                                rofi-window-radius
                                rofi-opacity-scale
                                rofi-relaunch-command
                                make-rofi-theme-menu-script))

(define s
  (scriba-auto-logger))

(define rofi-icon-theme
  (make-parameter (get-icon-theme (heks-linux-palette))))

;; The launcher's rim: one pixel of the palette's secondary text colour.  It is
;; the same trick the mako banners use - @code{mako-border-size} is the same one
;; pixel and @code{mako-border-alpha}'s @code{26} is this alpha as a two-digit
;; hex suffix - so a notification and the launcher share one edge language.
;; Mako takes @code{#RRGGBBAA} and rofi takes @code{rgba()}, which is why the
;; value is spelled twice; keep the two in step.
(define rofi-border-size "1px")
(define rofi-border-alpha 0.15)

;; The launcher's window radius, as a number of pixels.  One value because two
;; programs need it: this stylesheet rounds the panel with it, and the
;; compositor rounds the panel's *shadow* with it (`geometry-corner-radius').
;; A shadow drawn at a different radius from the panel pokes out behind the
;; corners, which is the one way a floating panel can look broken.
(define rofi-window-radius
  (make-parameter 18))

;; How much of the opacity a palette declares survives in the launcher, as a
;; 0-1 multiplier.  A palette says 0.80; three quarters of that is 0.60, which
;; lets the wallpaper read through the panel instead of showing it as a wash.
;; One value for every palette, so the switch changes the accent and not how
;; solid the panel is.
(define rofi-opacity-scale
  (make-parameter 0.75))

(define (rofi-panel-opacity)
  "Return the launcher panel's background alpha.

The palette declares the opacity and `rofi-opacity-scale' takes it down; the
product is rounded to two decimals because the number is written into an
`rgba()' call, where 0.6000000000000001 is correct and reads as a bug."
  (exact->inexact (/ (round (* 100
                               (get-rofi-opacity (heks-linux-palette))
                               (rofi-opacity-scale)))
                     100)))

(define (rofi-relaunch-command command)
  "Return COMMAND phrased so it replaces a launcher that is already open.

Rofi's @code{-replace} hands the seat to the new instance in one step, so a
second press of a launcher key never opens a window that is left without the
keyboard.  A menu that is a script of its own - the media, clipboard and session
menus, which run rofi from inside - cannot take the flag, so it starts once the
launcher has left instead.  Both forms always run COMMAND: the old
@code{pkill rofi || command} idiom ran it only when no launcher was open, which
is why pressing a menu key with the launcher up closed the launcher and opened
nothing."
  (if (string-prefix? "rofi " command)
    (string-append "rofi -replace " (substring command 5))
    (format #f "pkill -x rofi 2>/dev/null; sleep 0.15; ~a" command)))

;; The contrast the launcher's text is held to: WCAG AA for body text.  Below
;; it a row is drawn in ink that is there but unreadable.
(define rofi-min-contrast 4.5)

;; WCAG 1.4.11: a control drawn as a shape needs 3:1, not the 4.5:1 of a word.
(define rofi-graphic-contrast 3.0)

(define* (rofi-panel-ink candidates #:key (floor rofi-min-contrast) field)
  "Return the first of @var{candidates} that reads on the launcher's panel.

The panel is the palette's own background at @code{rofi-opacity}, so that
colour is what an ink is measured against - or @var{field} when the caller is
painting on a filled field instead of the bare panel.  @var{candidates} are
tried in the order the caller would prefer them, so the palette's own inks come
before the plain black or white @code{readable-ink} falls back on: a launcher
that reads is what matters, but a launcher that reads in one palette and in a
foreign black in the next is two launchers."
  (readable-ink (or field (get-color (heks-linux-palette) 'background))
                candidates
                #:floor floor))

(define (rofi-field)
  "Return the colour of the launcher's filled fields.

The search field and the mode pills are the panel's own @code{background-l} at
a fraction over the panel, so they are lighter than the panel is.  Measuring an
ink on the bare panel therefore measures the wrong surface: solarized-dark's own
text clears 4.5:1 on its panel and fell to 4.48:1 on the field."
  (let ((palette (heks-linux-palette)))
    (mix-colors (get-color palette 'background)
                (get-color palette 'background-l)
                #:weight 0.42)))

(define (rofi-accent-ink)
  "Return the colour of text drawn on the palette's accent.

Which of the palette's inks reads on the accent is a measurement, not a guess:
whether the palette is dark says nothing about how light its accent is, and
painting the text colour on a mid-tone accent put the selected row at 1.5:1 -
visibly there, unreadable. So the palette's own ink is preferred in the order
that palette suggests, and the first one that clears @code{rofi-min-contrast}
wins.  When neither does - an accent sitting in the middle of the range -
plain black or white is chosen by the same measurement."
  (let ((palette (heks-linux-palette)))
    (readable-ink (get-color palette 'primary)
                  (map (lambda (key)
                         (get-color palette key))
                       (if (is-dark-palette palette)
                         '(background text)
                         '(text background)))
                  #:floor rofi-min-contrast)))

(define* (rofi-configuration)
  "Render the Rofi @file{config.rasi} file.

The launcher is registered with six modes: @code{drun} (applications),
@code{run} (a command line), @code{ssh} (the hosts this machine's
@file{~/.ssh/config} names), @code{window} (the Cmd-Tab style switcher),
@code{power} (session actions) and @code{theme} (the palette picker).  The two
script modes live in @file{~/.local/bin} next to this configuration.

Every mode has a display name, because the display names are also the labels of
the mode buttons the theme draws under the search field: a row of clickable
pills, one per mode, with the one in use in the palette's accent.  Clicking one
switches what the field searches - the same thing Shift+Tab does from the
keyboard - which is the difference between a launcher with six functionalities
and one with one and five secrets.

The mouse is a first-class way to pick an entry, not a second one.  Rofi's
default is that a click only moves the selection and a second click (or Return)
accepts it, which on a launcher reads as a double click that sometimes works.
The three options below are Rofi's own recipe for the other behaviour - the
selection follows the pointer, and one click accepts - so a launcher can be used
with one hand on the mouse and no Return at all."
  (let ((bin-dir (format #f "~a/.local/bin"
                         (or (getenv "HOME") "/tmp"))))
    (format #f
            "configuration {
    font: \"~a 14\";
    show-icons: true;
    icon-theme: \"~a\";
    terminal: \"kitty\";
    display-drun: \"Apps\";
    display-run: \"Commands\";
    display-ssh: \"Hosts\";
    display-window: \"Windows\";
    display-power: \"Session\";
    display-theme: \"Palette\";
    drun-display-format: \"{name}   <span weight='light' size='small'><i>{comment}</i></span>\";
    disable-history: false;
    sidebar-mode: false;
    hover-select: true;
    me-select-entry: \"\";
    me-accept-entry: \"MousePrimary\";
    modi: \"drun,run,ssh,window,power:~a/~a,theme:~a/~a\";
}

@theme \"./sss-theme.rasi\""
            (heks-linux-sans-font)
            (rofi-icon-theme)
            bin-dir
            (rofi-power-menu-filename)
            bin-dir
            (rofi-theme-menu-filename))))

(define* (rofi-theme)
  "Return the Rofi theme as a list of CSS rulesets.
Every colour is looked up in the current palette, so the launcher follows the
theme.  The result is rendered with @code{mk-css-conf-lines}."
  `(("*" (text-color unquote
                     ;; `text-color' is the name Rofi reads; the old text
                     ;; theme's `foreground' now reaches no widget, which left
                     ;; every row that inherits its ink from here black.
                     (get-color (heks-linux-palette)
                                'text))
     (background-color . "transparent")
     (highlight . "bold")
     (font unquote
           (format #f "\"~a 14\""
                   (heks-linux-sans-font))))

    ("window" (location . "center")
     (anchor . "center")
     (transparency . "\"real\"")
     (width . "50%")
     (padding . "20px")
     ;; A soft translucent rounded panel, edged with a hairline
     ;; instead of framed with a border.  The rim is what separates the panel
     ;; from a wallpaper of the same tone; at full opacity it would read as a
     ;; frame, which is exactly what this palette system avoids.
     (border unquote rofi-border-size)
     (border-color unquote
                   (hex-to-rgba (get-color (heks-linux-palette)
                                           'text-l)
                                #:alpha rofi-border-alpha))
     (border-radius unquote
                    (format #f "~apx"
                            (rofi-window-radius)))
     (background-color unquote
                       (hex-to-rgba (get-color (heks-linux-palette)
                                               'background)
                                    #:alpha
                                    (rofi-panel-opacity)))
     (children . "[ mainbox ]"))

    ("mainbox" (spacing . "12px")
     (children . "[ inputbar, mode-switcher, message, listview ]"))

    ;; The mode row: one pill per functionality, under the search field.  The
    ;; labels are the display names from `config.rasi', so the row is written
    ;; once, here, and follows whatever modes the configuration registers.  It is
    ;; the mouse's way into the five things this launcher can search, which used
    ;; to be five keyboard states nobody was told about.
    ("mode-switcher" (spacing . "6px")
     (padding . "0px 2px")
     (children . "[ button ]"))

    ;; A filled pill, not an outlined one.  Rofi 2 strokes a button's border
    ;; and fills its background on different paths, and here the stroke lands
    ;; twice: a second, inset pill around the shorter labels (Session,
    ;; Palette).  A translucent fill draws once and keeps the row intact.
    ("button" (cursor . "pointer")
     (padding . "7px 16px")
     (border-radius . "18px")
     (border . "0px")
     (background-color unquote
                       (hex-to-rgba (get-color (heks-linux-palette)
                                               'background-l)
                                    #:alpha 0.35))
     (text-color unquote
                 (get-color (heks-linux-palette)
                            'text)))

    ("button selected" (background-color unquote
                                         (get-color (heks-linux-palette)
                                                    'primary))
     (text-color unquote (rofi-accent-ink)))

    ("message" (border . "0px")
     (padding . "6px")
     ;; `text-l' is the palette's quiet ink, and quiet is not the same as
     ;; unreadable: rose-pine-dawn drew it at 4.0:1 on its own panel.  The
     ;; quiet ink stays unless the panel cannot carry it, and then the louder
     ;; one takes over.
     (text-color unquote
                 (rofi-panel-ink (list (get-color (heks-linux-palette)
                                                  'text-l)
                                       (get-color (heks-linux-palette)
                                                  'text)))))

    ("inputbar" (spacing . "8px")
     (padding . "14px 18px 14px 12px")
     (border-radius . "12px")
     (background-color unquote
                       (hex-to-rgba (get-color (heks-linux-palette)
                                               'background-l)
                                    #:alpha 0.42))
     (text-color unquote
                 (get-color (heks-linux-palette)
                            'text))
     ;; The red dot of a window's controls, before the field: close, and nothing else.
     ;; The yellow and green dots went away - clearing the line and cycling modes
     ;; are one keystroke each (C-u, Shift+Tab), and a window with one button in
     ;; it says "this closes" rather than offering a row of controls nobody
     ;; clicks.
     ;;
     ;; There is no prompt label: the mode row under this field already says
     ;; which mode is being searched, in the palette's accent, and a word that
     ;; repeats the pill above it costs a slot the search text could use.  The
     ;; `prompt' rule below is still here for the menus that do want one - the
     ;; media popover and the layout menu pass their own `-p NAME'.
     (children . "[ button-light-close, entry ]"))

    ("button-light-close" unquote
     `((action . "\"kb-cancel\"")
       (content . "\"???\"")
       (expand . "false")
       (font unquote (format #f "\"~a 17\"" (heks-linux-sans-font)))
       ;; The one red dot a window carries.  It is a shape rather than a word,
       ;; so 3:1 is the floor - and on a pale palette the fixed red sat at
       ;; 2.4:1 against its own field, which is a dot only if you know it is
       ;; there.
       (text-color unquote
                   (rofi-panel-ink (list "#ff5f57"
                                         (get-color (heks-linux-palette)
                                                    'primary))
                                   #:floor rofi-graphic-contrast
                                   #:field (rofi-field)))
       (padding . "0px 2px")
       (vertical-align . 0.5)
       (cursor . "pointer")))

    ("prompt" (text-color unquote
                          (rofi-panel-ink (list (get-color (heks-linux-palette)
                                                           'primary)
                                                (get-color (heks-linux-palette)
                                                           'text)))))

    ("entry" (placeholder . "\"Search...\"")
     (font unquote
           (format #f "\"~a 15\""
                   (heks-linux-sans-font)))
     (placeholder-color unquote
                        (hex-to-rgba (get-color (heks-linux-palette)
                                                'text)
                                     #:alpha 0.5))
     (text-color unquote
                 (rofi-panel-ink (list (get-color (heks-linux-palette)
                                                  'text))
                                 #:field (rofi-field))))

    ("listview" (scrollbar . "true")
     (cycle . "true")
     (dynamic . "true")
     (spacing . "4px")
     ;; Fewer rows than before, because each row is taller: the icon grew, and a
     ;; launcher that runs past the bottom of the screen is a list, not a search
     ;; field.
     (lines . "14"))

    ;; A list that runs past the window says so with a hairline in the accent
    ;; rather than a bar down the side.
    ("scrollbar" (handle-width . "5px")
     (border-radius . "999px")
     (background-color . "transparent")
     (handle-color unquote
                   (hex-to-rgba (get-color (heks-linux-palette)
                                           'primary)
                                #:alpha 0.6)))

    ("element" (padding . "6px 12px")
     (spacing . "12px")
     (border-radius . "10px")
     (background-color . "transparent"))

    ;; No text colour of its own: the row inherits the ink from `*`, and the
    ;; selected row's colour reaches it.  A colour written here would pin every
    ;; row to the same ink and paint the selection unreadable.
    ("element-text" (background-color . "transparent")
     (vertical-align . "0.5"))

    ;; The icons are what a launcher is scanned for - a grid of logos is read
    ;; before a column of names - so they are a size up from the 32px this used
    ;; to be, and named in pixels rather than in ems so they do not move when the
    ;; font does.
    ("element-icon" (size . "40px")
     (background-color . "transparent")
     (vertical-align . "0.5"))

    ("element selected" (background-color unquote
                                          (get-color (heks-linux-palette)
                                                     'primary))
     (text-color unquote (rofi-accent-ink)))))

(define rofi-config-filename
  (make-parameter "config.rasi"))

(define rofi-theme-filename
  (make-parameter "sss-theme.rasi"))

(define rofi-config-dir
  (make-parameter (format #f "~a/.config/rofi"
                          (or (getenv "HOME") "/tmp"))))

;; ===========================================
;; Rofi Power Menu (script mode)
;; ===========================================

(define (make-rofi-power-menu-script)
  "Return @file{heks-rofi-power-menu}: Rofi's script-mode power menu.

Rofi calls it with @code{ROFI_RETV} unset to list the rows and with
@code{ROFI_RETV=1} and the chosen label as its argument to run that row.  The
program is @code{(heks-linux power-menu)} - a table and a dispatch, with a case of
its own in the spec - and this is the launcher that finds the tree it lives in."
  (machine-launcher "heks-rofi-power-menu" "heks-linux power-menu"))

(define rofi-power-menu-filename
  (make-parameter "heks-rofi-power-menu"))

(define rofi-power-menu-dir
  (make-parameter (format #f "~a/.local/bin"
                          (or (getenv "HOME") "/tmp"))))

;; ===========================================
;; Rofi Theme (palette) Picker (script mode)
;; ===========================================

(define rofi-theme-menu-filename
  (make-parameter "heks-rofi-theme-menu"))

(define rofi-theme-menu-dir
  (make-parameter (format #f "~a/.local/bin"
                          (or (getenv "HOME") "/tmp"))))

(define* (make-rofi-theme-menu-script)
  "Return @file{heks-rofi-theme-menu}: Rofi's @code{theme} mode, as a launcher.

The picker is @code{(heks-linux palette-picker)}'s - the swatch cache, the rows,
and the switch - and this is the second file that runs it.  Rofi asks it the way
hittir does, with the return code in @env{ROFI_RETV} instead of
@env{WHELK_RETV}, and the program answers both: one program, two menus, so the
palette a person picks from Rofi and the one the bar's glyph applies are the same
palette and the same switch.

The bar's palette glyph opens @code{heks-theme-menu}; this is the same program
under the name Rofi's config names in its @code{modi} line."
  (machine-launcher (rofi-theme-menu-filename) "heks-linux palette-picker"))

(define* (install-rofi-config)
  "Write the launcher config and theme, plus the power and theme-picker scripts.
Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/rofi-settings.scm} first.  The two generated
scripts are what make @code{rofi -show power} and @code{rofi -show theme} work."
  (log-info s "Installing Rofi configuration")
  (load-local-overrides '(heks-linux rofi)
                        'rofi-settings)
  (install-config-file! #:name (rofi-config-filename)
                        #:dir (rofi-config-dir)
                        #:contents (rofi-configuration))
  (install-config-file! #:name (rofi-theme-filename)
                        #:dir (rofi-config-dir)
                        #:contents (mk-css-conf-lines (rofi-theme)))
  (install-config-file! #:name (rofi-power-menu-filename)
                        #:dir (rofi-power-menu-dir)
                        #:contents (make-rofi-power-menu-script)
                        #:perms 493)
  (install-config-file! #:name (rofi-theme-menu-filename)
                        #:dir (rofi-theme-menu-dir)
                        #:contents (make-rofi-theme-menu-script)
                        #:perms 493)
  (log-success s "Installed Rofi configuration"))
