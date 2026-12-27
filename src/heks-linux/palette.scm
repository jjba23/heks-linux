;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux palette)
  #:declarative? #t
  #:use-module (ice-9 exceptions)
  #:use-module (heks-linux icons)
  #:use-module (heks-linux services)
  #:use-module (heks-linux user-settings)
  #:export (raise-unknown-palette-exception get-color
                                            get-gtk-theme
                                            is-dark-palette
                                            get-gtk-accent-color
                                            get-icon-theme
                                            get-emacs-theme
                                            get-btop-theme
                                            palette-emacs-themes
                                            palette-btop-themes
                                            palette-lambdock-themes
                                            btop-theme-names
                                            lambdock-theme-names
                                            get-lambdock-theme
                                            get-cursor-theme
                                            get-cursor-size
                                            get-terminal-opacity
                                            get-surface-opacity
                                            get-rofi-opacity
                                            get-waybar-opacity
                                            get-mako-opacity
                                            ansi-color-escapes
                                            get-ansi-color
                                            hex-to-decimal
                                            relative-luminance
                                            contrast-ratio
                                            readable-ink
                                            mix-colors
                                            hex-to-rgba
                                            everforest-light
                                            everforest-dark
                                            kaolin-dark
                                            heavy-metal
                                            modus-vivendi
                                            modus-operandi
                                            modus-vivendi-tinted
                                            modus-operandi-tinted
                                            modus-vivendi-deuteranopia
                                            modus-operandi-deuteranopia
                                            modus-vivendi-tritanopia
                                            modus-operandi-tritanopia
                                            solarized-light
                                            solarized-dark
                                            nord
                                            tokyo-night
                                            rose-pine
                                            rose-pine-moon
                                            rose-pine-dawn
                                            ef-autumn
                                            ef-cyprus
                                            ef-bio
                                            ef-dream
                                            ef-melissa-light
                                            hex-to-rgb
                                            ef-day
                                            ef-kassio
                                            doom-tomorrow-night
                                            doom-molokai
                                            doom-one
                                            doom-one-light
                                            dracula
                                            gruvbox-dark
                                            gruvbox-light
                                            catppuccin-latte
                                            catppuccin-frappe
                                            catppuccin-macchiato
                                            catppuccin-mocha
                                            ayu-dark
                                            ayu-mirage
                                            ayu-light
                                            kanagawa
                                            monokai
                                            golden-gate-light
                                            golden-gate-dark
                                            palette-registry
                                            palette-names))

;; --- Core Utilities & Constants ---

(define (raise-unknown-palette-exception palette)
  "Raise an exception naming an unknown palette.
Called by @code{lookup-palette} so that an unrecognised palette stops the run
with a message saying which name was wrong."
  (raise-exception (make-exception-with-message (format #f
                                                        "unknown palette selected: ~a"
                                                        palette))))

(define ansi-color-escapes
  `((yellow . "\x1b[0;33m") (magenta . "\x1b[0;35m")
    (green . "\x1b[0;32m")
    (default . "\x1b[0;39m")
    (red . "\x1b[0;31m")
    (blue . "\x1b[0;34m")
    (cyan . "\x1b[0;36m")
    (reset . "\x1b[0m")))

(define-syntax-rule (hex-to-decimal n)
  (string->number (string-append "#x" n)))

(define* (hex-to-rgba hex
                      #:key (alpha 1))
  "Convert a @code{#rrggbb} colour string to a CSS @code{rgba()} colour.
@var{alpha} is a 0-1 fraction and defaults to 1, so a plain colour becomes fully
opaque.  As with @code{hex-to-rgb}, input that is not a colour string falls back
to opaque black."
  (if (and (string? hex)
        (>= (string-length hex) 7)
        (char=? (string-ref hex 0) #\#))
    (let* ((digits (string-drop hex 1))
           (red (hex-to-decimal (string-take digits 2)))
           (green (hex-to-decimal (string-take (string-drop digits 2) 2)))
           (blue (hex-to-decimal (string-drop digits 4))))
      (format #f
              "rgba(~a, ~a, ~a, ~a)"
              red
              green
              blue
              alpha)) "rgba(0, 0, 0, 1)"))

(define* (hex-to-rgb hex)
  "Convert a @code{#rrggbb} colour string to a CSS @code{rgb()} colour.
@var{hex} is rendered with its components as decimal integers.  Input that is
not a colour string falls back to opaque black, which keeps a malformed palette
from aborting a whole render."
  (if (and (string? hex)
        (>= (string-length hex) 7)
        (char=? (string-ref hex 0) #\#))
    (let* ((digits (string-drop hex 1))
           (red (hex-to-decimal (string-take digits 2)))
           (green (hex-to-decimal (string-take (string-drop digits 2) 2)))
           (blue (hex-to-decimal (string-drop digits 4))))
      (format #f "rgb(~a, ~a, ~a)" red green blue)) "rgb(0, 0, 0)"))

(define (colour-channels hex)
  "Return the red, green and blue channels of a @code{#rrggbb} colour.

@var{hex} that is not a colour string returns @code{#f}, so a caller can fall
back on the colour it already had instead of failing on a malformed palette."
  (if (and (string? hex)
        (>= (string-length hex) 7)
        (char=? #\# (string-ref hex 0)))
    (let ((digits (substring hex 1 7)))
      (list (hex-to-decimal (substring digits 0 2))
            (hex-to-decimal (substring digits 2 4))
            (hex-to-decimal (substring digits 4 6))))
    #f))

(define (colour-to-hex channels)
  "Return three 0-255 @var{channels} as a @code{#rrggbb} colour string.

Each channel is padded to two digits, so a colour with a low channel keeps its
shape - @code{#0a0b0c} and not @code{#abc}."
  (string-append "#"
                 (string-pad (number->string (list-ref channels 0) 16) 2 #\0)
                 (string-pad (number->string (list-ref channels 1) 16) 2 #\0)
                 (string-pad (number->string (list-ref channels 2) 16) 2 #\0)))

(define* (mix-colors base over #:key (weight 0.5))
  "Return @var{base} moved @var{weight} of the way toward @var{over}.

@var{weight} is a 0-1 fraction: 0 leaves @var{base} untouched, 1 returns
@var{over}, and 0.5 is the colour halfway between them.  This is how the bar
takes a palette's own background and moves it toward the neutral grey the
menu bar is made of, so that a warm or a blue palette still reads as a menu bar
rather than as a coloured strip taped to the screen.

Both arguments are @code{#rrggbb} strings and the result is one too.  Input that
is not a colour string falls back on @var{base}, the same tolerance
@code{hex-to-rgba} has.  The fraction is clamped to 0-1, so a setting written as
1.2 cannot produce a colour that is not a colour."
  (let* ((from (colour-channels base))
         (to (colour-channels over))
         (w (max 0 (min 1 weight))))
    (if (and from to)
      (colour-to-hex (map (lambda (a b)
                            (inexact->exact
                             (round (+ (* a (- 1 w)) (* b w)))))
                          from to))
      base)))

(define (relative-luminance hex)
  "Return @var{hex}'s WCAG relative luminance: 0 for black, 1 for white.

This is the measure a contrast ratio is built from, and it is not the same as
brightness: the eye is far more sensitive to green than to blue, so a saturated
blue scores low and reads as dark even when its channels are high.  Input that
is not a colour string has no luminance and answers 0."
  (let ((channels (colour-channels hex)))
    (define (linear value)
      (let ((fraction (/ value 255.0)))
        (if (<= fraction 0.03928)
          (/ fraction 12.92)
          (expt (/ (+ fraction 0.055) 1.055) 2.4))))
    (if channels
      (+ (* 0.2126 (linear (list-ref channels 0)))
         (* 0.7152 (linear (list-ref channels 1)))
         (* 0.0722 (linear (list-ref channels 2))))
      0)))

(define (contrast-ratio first second)
  "Return the WCAG contrast ratio between two @code{#rrggbb} colours.

The ratio runs from 1 (one colour on itself) to 21 (black on white).  WCAG's
AA floor is 4.5 for body text and 3 for a control drawn as a shape."
  (let* ((one (relative-luminance first))
         (other (relative-luminance second))
         (lighter (max one other))
         (darker (min one other)))
    (/ (+ lighter 0.05) (+ darker 0.05))))

(define* (readable-ink background candidates #:key (floor 4.5))
  "Return the first of @var{candidates} that clears @var{floor} on @var{background}.

@var{candidates} are @code{#rrggbb} strings, in the order the caller would
prefer them.  When none of them clears the floor - an ink sitting in the middle
of the range - plain black or white is returned, whichever measures better, so
the answer is legible whatever the palette did."
  (let ((fallback (if (>= (contrast-ratio "#000000" background)
                          (contrast-ratio "#ffffff" background))
                    "#000000"
                    "#ffffff")))
    (let loop ((rest candidates))
      (cond [(null? rest) fallback]
            [(>= (contrast-ratio (car rest) background) floor) (car rest)]
            [else (loop (cdr rest))]))))

;; --- Palette Definitions ---

(define ef-day
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . default)
    (primary . "#c06000")
    (primary-l . "#da7800")
    (text . "#3b3b3b")
    (text-l . "#4c4c4c")
    (background . "#fefcf4")
    (background-l . "#f4f0e0")))

(define ef-kassio
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . cyan)
    (ansi-color . cyan)
    (primary . "#007a9a")
    (primary-l . "#0096bc")
    (text . "#203235")
    (text-l . "#32484c")
    (background . "#f4f9fa")
    (background-l . "#e5eff1")))

(define ef-melissa-light
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . yellow)
    (ansi-color . yellow)
    (primary . "#efbf00")
    (primary-l . "#ba5205")
    (text . "#484431")
    (text-l . "#585542")
    (background . "#fff6d8")
    (background-l . "#f5e9cb")))

(define ef-dream
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . magenta)
    (primary . "#675072")
    (primary-l . "#b0a0cf")
    (text . "#efd5c5")
    (text-l . "#dec4b4")
    (background . "#232025")
    (background-l . "#322f34")))

(define ef-bio
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . green)
    (ansi-color . green)
    (primary . "#00552f")
    (primary-l . "#3fb83f")
    (text . "#dfefe6")
    (text-l . "#cfdfd5")
    (background . "#111111")
    (background-l . "#222522")))

(define ef-cyprus
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . green)
    (ansi-color . green)
    (primary . "#b3d19d")
    (primary-l . "#4fc94f")
    (text . "#242521")
    (text-l . "#353632")
    (background . "#fcf7ef")
    (background-l . "#f0ece0")))

(define ef-autumn
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . yellow)
    (primary . "#7a3b23")
    (primary-l . "#c0620e")
    (text . "#dfcdcb")
    (text-l . "#cfbcba")
    (background . "#26211d")
    (background-l . "#36322f")))

(define solarized-light
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . default)
    (primary . "#f9a25a")
    (primary-l . "#e89149")
    (text . "#142a31")
    (text-l . "#253b42")
    (background . "#fdf6e3")
    (background-l . "#eee8d5")))

(define heavy-metal
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . red)
    (ansi-color . red)
    (primary . "#b02930")
    (primary-l . "#f47360")
    (text . "#ffe6d6")
    (text-l . "#efd5c5")
    (background . "#111111")
    (background-l . "#222522")))

(define everforest-dark
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . green)
    (ansi-color . green)
    (primary . "#a7c080")
    (primary-l . "#b8d191")
    (text . "#d3c6aa")
    (text-l . "#e4d7bb")
    (background . "#272e33")
    (background-l . "#1e2326")))

(define everforest-light
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . green)
    (ansi-color . default)
    (primary . "#a7c080")
    (primary-l . "#b8d191")
    (text . "#272e33")
    (text-l . "#383f44")
    (background . "#fffbef")
    (background-l . "#eeeade")))

(define gruvbox-dark
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . yellow)
    (primary . "#fe8019")
    (primary-l . "#d65d0e")
    (text . "#ebdbb2")
    (text-l . "#fbf1c7")
    (background . "#1d2021")
    (background-l . "#282828")))

(define gruvbox-light
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . default)
    (primary . "#d65d0e")
    (primary-l . "#d75f00")
    (text . "#1d2021")
    (text-l . "#282828")
    (background . "#ebdbb2")
    (background-l . "#fbf1c7")))

(define dracula
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#bd93f9")
    (primary-l . "#ff79c6")
    (text . "#f8f8f2")
    (text-l . "#e7e8e1")
    (background . "#282a36")
    (background-l . "#44475a")))

(define catppuccin-latte
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . yellow)
    (ansi-color . magenta)
    (primary . "#8839ef")
    (primary-l . "#ea76cb")
    (text . "#4c4f69")
    (text-l . "#5c5f77")
    (background . "#eff1f5")
    (background-l . "#e6e9ef")))

(define catppuccin-mocha
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#cba6f7")
    (primary-l . "#f5c2e7")
    (text . "#cdd6f4")
    (text-l . "#bac2de")
    (background . "#1e1e2e")
    (background-l . "#181825")))

;; The two flavours between Latte and Mocha.  A family with four flavours and
;; two of them in the registry is a family whose users are told their flavour is
;; not the one that ships.
(define catppuccin-frappe
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#ca9ee6")
    (primary-l . "#f4b8e4")
    (text . "#c6d0f5")
    (text-l . "#b5bfe2")
    (background . "#303446")
    (background-l . "#292c3c")))

(define catppuccin-macchiato
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#c6a0f6")
    (primary-l . "#f5bde6")
    (text . "#cad3f5")
    (text-l . "#b8c0e0")
    (background . "#24273a")
    (background-l . "#1e2030")))

(define modus-vivendi
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#feacd0")
    (primary-l . "#caa6df")
    (text . "#ffffff")
    (text-l . "#989898")
    (background . "#000000")
    (background-l . "#1e1e1e")))

(define modus-operandi
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . magenta)
    (primary . "#feacd0")
    (primary-l . "#caa6df")
    (text . "#000000")
    (text-l . "#1e1e1e")
    (background . "#ffffff")
    (background-l . "#cbcbcb")))

(define modus-vivendi-tinted
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . magenta)
    (primary . "#feacd0")
    (primary-l . "#caa6df")
    (text . "#ffffff")
    (text-l . "#989898")
    (background . "#1d2021")
    (background-l . "#282a2b")))

(define modus-operandi-tinted
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . magenta)
    (primary . "#feacd0")
    (primary-l . "#caa6df")
    (text . "#000000")
    (text-l . "#1e1e1e")
    (background . "#fbf7ee")
    (background-l . "#f3ede2")))

(define modus-vivendi-deuteranopia
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . blue)
    (primary . "#6495ed")
    (primary-l . "#79a8ff")
    (text . "#ffffff")
    (text-l . "#989898")
    (background . "#000000")
    (background-l . "#1e1e1e")))

(define modus-operandi-deuteranopia
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . blue)
    (primary . "#0031a9")
    (primary-l . "#2544bb")
    (text . "#000000")
    (text-l . "#1e1e1e")
    (background . "#ffffff")
    (background-l . "#cbcbcb")))

(define modus-vivendi-tritanopia
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . cyan)
    (primary . "#00bcff")
    (primary-l . "#54d5ff")
    (text . "#ffffff")
    (text-l . "#989898")
    (background . "#000000")
    (background-l . "#1e1e1e")))

(define modus-operandi-tritanopia
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . cyan)
    (primary . "#005f88")
    (primary-l . "#007ea7")
    (text . "#000000")
    (text-l . "#1e1e1e")
    (background . "#ffffff")
    (background-l . "#cbcbcb")))

(define kaolin-dark
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . green)
    (ansi-color . green)
    (primary . "#80bcb6")
    (primary-l . "#4d9391")
    (text . "#e6e6e8")
    (text-l . "#f2f2f2")
    (background . "#18181B")
    (background-l . "#222225")))

(define doom-tomorrow-night
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . magenta)
    (primary . "#de935f")
    (primary-l . "#dd9955")
    (text . "#c5c8c6")
    (text-l . "#c5c5c5")
    (background . "#1d1f21")
    (background-l . "#161719")))

(define doom-molokai
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . yellow)
    (primary . "#fd971f")
    (primary-l . "#dd9955")
    (text . "#dfdfdf")
    (text-l . "#d6d6d4")
    (background . "#1c1e1f")
    (background-l . "#222323")))

(define doom-one
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . magenta)
    (primary . "#c678dd")
    (primary-l . "#a9a1e1")
    (text . "#dfdfdf")
    (text-l . "#bfbfbf")
    (background . "#282c34")
    (background-l . "#21242b")))

(define doom-one-light
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . magenta)
    (primary . "#b751b6")
    (primary-l . "#a626a4")
    (text . "#383a42")
    (text-l . "#424242")
    (background . "#fafafa")
    (background-l . "#f0f0f0")))

(define solarized-dark
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . blue)
    (ansi-color . blue)
    (primary . "#268bd2")
    (primary-l . "#2aa198")
    (text . "#839496")
    (text-l . "#93a1a1")
    (background . "#002b36")
    (background-l . "#073642")))

(define nord
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . blue)
    (ansi-color . cyan)
    (primary . "#88c0d0")
    (primary-l . "#81a1c1")
    (text . "#eceff4")
    (text-l . "#d8dee9")
    (background . "#2e3440")
    (background-l . "#3b4252")))

(define tokyo-night
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . purple)
    (ansi-color . blue)
    (primary . "#7aa2f7")
    (primary-l . "#bb9af7")
    (text . "#c0caf5")
    (text-l . "#a9b1d6")
    (background . "#1a1b26")
    (background-l . "#24283b")))

(define rose-pine-moon
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#ea9a97")
    (primary-l . "#c4a7e7")
    (text . "#e0def4")
    (text-l . "#908caa")
    (background . "#232136")
    (background-l . "#2a283e")))

;; The original Rosé Pine, and the reason the pair above has "moon" in its
;; name: ~rose-pine-moon~ is a variant of this one, not the family's default.
(define rose-pine
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#ebbcba")
    (primary-l . "#c4a7e7")
    (text . "#e0def4")
    (text-l . "#908caa")
    (background . "#191724")
    (background-l . "#1f1d2e")))

(define rose-pine-dawn
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#d7827e")
    (primary-l . "#907aa9")
    (text . "#575279")
    (text-l . "#797593")
    (background . "#faf4ed")
    (background-l . "#fffaf3")))

(define kanagawa
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . blue)
    (ansi-color . blue)
    (primary . "#7e9cd8")
    (primary-l . "#a3b8ef")
    (text . "#dcd7ba")
    (text-l . "#c8c093")
    (background . "#1f1f28")
    (background-l . "#2a2a37")))

(define ayu-dark
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . yellow)
    (primary . "#ff9940")
    (primary-l . "#ffb454")
    (text . "#e6e1cf")
    (text-l . "#b3b1ad")
    (background . "#0f1419")
    (background-l . "#131721")))

(define ayu-mirage
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . yellow)
    (primary . "#ffae57")
    (primary-l . "#ffcc66")
    (text . "#cbccc6")
    (text-l . "#707a8c")
    (background . "#212733")
    (background-l . "#242936")))

(define ayu-light
  `((dark? . #f)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . orange)
    (ansi-color . default)
    (primary . "#ff9940")
    (primary-l . "#f29718")
    (text . "#5a6c75")
    (text-l . "#6d7277")
    (background . "#fafafa")
    (background-l . "#f3f3f3")))

;; The Golden Gate pair follows a system palette rather than a third-party
;; theme: the window backgrounds, the ink and the secondary label greys are the
;; system's own values, and so is the system blue.  The two variants differ only
;; in where the light comes from, which is what keeps them a pair.
;;
;; System translucency is the other half of the look: the Golden Gate pair asks
;; every app for a lower opacity than the rest of the registry, so its windows
;; and panels let more of the wallpaper through.
;; Monokai, as the editor that made it draws it: the warm charcoal ground the
;; palette is recognised by, the pink the eye lands on and the green a string is
;; written in.  The ink is the original's off-white - the one value a "dark
;; theme" copying the hexes usually replaces, and the reason a copy reads grey.
(define monokai
  `((dark? . #t)
    (terminal-opacity . 0.82)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.68)
    (mako-opacity . 0.86)
    (gtk-accent . pink)
    (ansi-color . magenta)
    (primary . "#f92672")
    (primary-l . "#a6e22e")
    (text . "#f8f8f2")
    (text-l . "#c5c5bc")
    (background . "#272822")
    (background-l . "#3e3d32")))

(define golden-gate-light
  `((dark? . #f)
    (terminal-opacity . 0.68)
    (waybar-opacity . 0.48)
    (rofi-opacity . 0.70)
    (surface-opacity . 0.48)
    (mako-opacity . 0.78)
    (gtk-accent . blue)
    (ansi-color . blue)
    (primary . "#007aff")
    (primary-l . "#0a84ff")
    (text . "#1d1d1f")
    (text-l . "#6e6e73")
    (background . "#f5f5f7")
    (background-l . "#e5e5ea")))

(define golden-gate-dark
  `((dark? . #t)
    (terminal-opacity . 0.68)
    (waybar-opacity . 0.48)
    (rofi-opacity . 0.70)
    (surface-opacity . 0.48)
    (mako-opacity . 0.78)
    (gtk-accent . blue)
    (ansi-color . blue)
    (primary . "#0a84ff")
    (primary-l . "#409cff")
    (text . "#f5f5f7")
    (text-l . "#a1a1a6")
    (background . "#1e1e1e")
    (background-l . "#2c2c2e")))

;; --- Master Unified Registry ---

;; Windows XP's Luna, kept rather than modernised: a blue title bar over a beige
;; window face, with the dialog black of the period as the ink.  The text is
;; measured against the face, not the blue - 14:1 - so a terminal or an editor in
;; this palette reads as text on paper, and the blue stays the accent it was:
;; a title bar, a selected item, a start button.
(define windows-xp
  `((dark? . #f)
    (terminal-opacity . 0.9)
    (waybar-opacity . 0.68)
    (rofi-opacity . 0.80)
    (surface-opacity . 0.82)
    (mako-opacity . 0.86)
    (gtk-accent . blue)
    (ansi-color . blue)
    (primary . "#0056d6")
    (primary-l . "#316ac5")
    (text . "#1b1b1b")
    (text-l . "#4a4a4a")
    (background . "#ece9d8")
    (background-l . "#f7f4ea")))

(define palette-registry
  `((ef-melissa-light unquote ef-melissa-light)
    (ef-dream unquote ef-dream)
    (ef-bio unquote ef-bio)
    (ef-cyprus unquote ef-cyprus)
    (ef-autumn unquote ef-autumn)
    (ef-day unquote ef-day)
    (ef-kassio unquote ef-kassio)
    (solarized-light unquote solarized-light)
    (heavy-metal unquote heavy-metal)
    (everforest-dark unquote everforest-dark)
    (everforest-light unquote everforest-light)
    (gruvbox-dark unquote gruvbox-dark)
    (gruvbox-light unquote gruvbox-light)
    (dracula unquote dracula)
    (catppuccin-latte unquote catppuccin-latte)
    (catppuccin-frappe unquote catppuccin-frappe)
    (catppuccin-macchiato unquote catppuccin-macchiato)
    (catppuccin-mocha unquote catppuccin-mocha)
    (modus-vivendi unquote modus-vivendi)
    (modus-operandi unquote modus-operandi)
    (modus-vivendi-tinted unquote modus-vivendi-tinted)
    (modus-operandi-tinted unquote modus-operandi-tinted)
    (modus-vivendi-deuteranopia unquote modus-vivendi-deuteranopia)
    (modus-operandi-deuteranopia unquote modus-operandi-deuteranopia)
    (modus-vivendi-tritanopia unquote modus-vivendi-tritanopia)
    (modus-operandi-tritanopia unquote modus-operandi-tritanopia)
    (kaolin-dark unquote kaolin-dark)
    (doom-tomorrow-night unquote doom-tomorrow-night)
    (doom-molokai unquote doom-molokai)
    (doom-one unquote doom-one)
    (doom-one-light unquote doom-one-light)
    (solarized-dark unquote solarized-dark)
    (nord unquote nord)
    (tokyo-night unquote tokyo-night)
    (rose-pine unquote rose-pine)
    (rose-pine-moon unquote rose-pine-moon)
    (rose-pine-dawn unquote rose-pine-dawn)
    (kanagawa unquote kanagawa)
    (monokai unquote monokai)
    (ayu-dark unquote ayu-dark)
    (ayu-mirage unquote ayu-mirage)
    (ayu-light unquote ayu-light)
    (golden-gate-light unquote golden-gate-light)
    (golden-gate-dark unquote golden-gate-dark)
    (windows-xp unquote windows-xp)))

(define (palette-names)
  "Return the list of every palette name supported by Heks Linux, in
registry order.

This is what powers the palette picker and any other UI that needs to
enumerate the available palettes without hardcoding them.

@example
(palette-names)
@result{} (ef-melissa-light ef-dream ... kanagawa)
@end example"
  (map car palette-registry))

(define (lookup-palette palette-sym)
  "Return the association list for @var{palette-sym}.
This is the single entry point into the palette registry and every other getter
is a thin wrapper over it.  An unknown palette raises rather than returning
@code{#f}, so a typo fails loudly at render time instead of producing a
half-configured system."
  (let ((res (assoc-ref palette-registry palette-sym)))
    (if res res
      (raise-unknown-palette-exception palette-sym))))

;; --- Functional Engine / Getters ---

(define (get-color palette-sym sym)
  "Look up one semantic colour in a palette.
@var{palette-sym} names a registered palette and @var{sym} one of its keys, such
as @code{text}, @code{primary} or @code{background}.  Every renderer goes
through this procedure, which is why all of them follow the selected palette."
  (cdr (assoc sym
              (lookup-palette palette-sym))))

(define (is-dark-palette palette-sym)
  "Return @code{#t} when @var{palette-sym} is a dark palette.
Reads the @code{dark?} key that every palette declares; consumers use it to pick
between the light and dark variant of a theme."
  (cdr (assoc 'dark?
              (lookup-palette palette-sym))))

;; --- Surfaces the palette does not name ---
;;
;; A palette carries colours.  The surfaces below want names from vocabularies
;; the palette has no word for, and the map from one to the other is genuinely
;; lossy: there is no Emacs theme for every palette, btop and the dock ship a
;; handful of looks between them, and GTK ships one theme this desktop installs.
;;
;; So the answer is a rule, not a hand-filled field.  Each surface takes the
;; nearest thing it ships for the palette's brightness, and a table below holds
;; the palettes whose own colours are close enough to a named theme to be worth
;; the exception.  Adding a palette therefore needs no surface work at all: it
;; lands on the defaults, and the suite says so.

;; The palettes the editor has no theme named after.  The value is the nearest
;; one it does have; every other palette loads @code{'<its own name>}.
(define palette-emacs-themes
  '((heavy-metal . "'ef-tritanopia-dark")
    (everforest-dark . "'everforest-hard-dark")
    (everforest-light . "'everforest-hard-light")
    (gruvbox-dark . "'gruvbox-dark-hard")
    (gruvbox-light . "'gruvbox-light-hard")
    (ayu-mirage . "'ayu-grey")
    (golden-gate-light . "'modus-operandi")
    (golden-gate-dark . "'modus-vivendi")
    (windows-xp . "'modus-operandi")))

;; The themes btop ships, as btop spells them (quotes included).  The default
;; for a palette is @code{"Default"} when it is dark and @code{"solarized-light"}
;; when it is not, unless the palette is in @code{palette-btop-themes}.
(define btop-theme-names
  '("\"Default\"" "\"default\"" "\"solarized-light\"" "\"solarized-dark\""
    "\"dracula\"" "\"dusklight\"" "\"monokai\"" "\"everforest-dark-medium\""
    "\"everforest-light-medium\"" "\"gruvbox_dark_v2\"" "\"gruvbox_light\""
    "\"gruvbox_light_v2\"" "\"matcha-dark-sea\"" "\"nord\"" "\"tokyo-night\""))

(define palette-btop-themes
  '((ef-dream . "\"dracula\"")
    (ef-autumn . "\"dusklight\"")
    (ef-melissa-light . "\"everforest-light-medium\"")
    (ef-cyprus . "\"everforest-light-medium\"")
    (ef-day . "\"everforest-light-medium\"")
    (heavy-metal . "\"monokai\"")
    (everforest-dark . "\"everforest-dark-medium\"")
    (everforest-light . "\"everforest-light-medium\"")
    (gruvbox-dark . "\"gruvbox_dark_v2\"")
    (gruvbox-light . "\"gruvbox_light\"")
    (dracula . "\"dracula\"")
    (catppuccin-frappe . "\"dracula\"")
    (catppuccin-macchiato . "\"dracula\"")
    (catppuccin-mocha . "\"dracula\"")
    (kaolin-dark . "\"matcha-dark-sea\"")
    (monokai . "\"monokai\"")
    (doom-tomorrow-night . "\"dracula\"")
    (doom-molokai . "\"gruvbox_dark_v2\"")
    (doom-one . "\"dracula\"")
    (doom-one-light . "\"gruvbox_light_v2\"")
    (solarized-dark . "\"solarized-dark\"")
    (nord . "\"nord\"")
    (tokyo-night . "\"tokyo-night\"")
    (rose-pine . "\"default\"")
    (rose-pine-moon . "\"default\"")
    (kanagawa . "\"default\"")
    (ayu-dark . "\"default\"")
    (ayu-mirage . "\"default\"")
    (golden-gate-dark . "\"default\"")))

;; The looks lambdock ships.  The default is @code{vanilla} for a dark palette
;; and @code{vanilla-light} for a light one, unless the palette is in
;; @code{palette-lambdock-themes}.
(define lambdock-theme-names
  '(vanilla vanilla-light solarized-light nature ambiance snow-leopard none))

(define palette-lambdock-themes
  '((ef-melissa-light . solarized-light)
    (ef-bio . nature)
    (solarized-light . solarized-light)
    (ef-autumn . ambiance)
    (everforest-dark . nature)
    (gruvbox-light . solarized-light)
    (rose-pine-dawn . solarized-light)
    (golden-gate-light . snow-leopard)))

(define (get-emacs-theme palette-sym)
  "Return the Emacs theme a palette wants loaded.
The value is the Lisp form the palette passes to @code{load-theme}.  A palette
with a theme of its own name uses it; one without takes the nearest from
@code{palette-emacs-themes}, so every palette has an answer."
  (or (assoc-ref palette-emacs-themes palette-sym)
    (format #f "'~a" palette-sym)))

(define (get-btop-theme palette-sym)
  "Return the btop colour theme a palette uses.
The value is the quoted theme name btop expects.  btop ships a fixed set, so
this is the nearest look for the palette's brightness, or the closer match named
in @code{palette-btop-themes}."
  (or (assoc-ref palette-btop-themes palette-sym)
    (if (is-dark-palette palette-sym)
      "\"Default\""
      "\"solarized-light\"")))

(define (get-lambdock-theme palette-sym)
  "Return the lambdock theme a palette uses.
The dock ships a handful of looks, so this is its brightness default or the
closer match named in @code{palette-lambdock-themes}."
  (or (assoc-ref palette-lambdock-themes palette-sym)
    (if (is-dark-palette palette-sym)
      'vanilla
      'vanilla-light)))

(define (get-gtk-accent-color palette-sym)
  "Return the GTK accent colour a palette declares.
A palette names its accent as a bare symbol, while dconf stores a quoted
keyword, so this is where the quotes are added.  The same symbol picks the
palette's icon theme, via @code{get-icon-theme}."
  (format #f "'~a'"
          (cdr (assoc 'gtk-accent
                      (lookup-palette palette-sym)))))

(define (get-ansi-color palette-sym)
  "Return the terminal escape sequence for a palette's ANSI colour.
The palette names one colour from the small ANSI set; this maps that name to
the escape sequence used when colouring terminal output."
  (let* ((palette (lookup-palette palette-sym))
         (color-sym (cdr (assoc 'ansi-color palette))))
    (assoc-ref ansi-color-escapes color-sym)))

(define (get-gtk-theme palette-sym)
  "Return the GTK theme the desktop wears.
There is no per-palette GTK theme: Adwaita is the one this desktop installs, and
a palette reaches it through @code{get-gtk-accent-color} and the dark preference
GTK is given.  @var{palette-sym} is accepted so every palette getter can be
called alike."
  "Adwaita")

(define (get-icon-theme palette-sym)
  "Return the icon theme a palette wears.
Derived from the palette instead of declared by it: @code{gtk-accent} picks the
Tela colour variant and @code{dark?} picks the matching brightness, so the icons
always match the accent and the contrast the rest of the desktop is asked for."
  (tela-icon-theme (cdr (assoc 'gtk-accent
                               (lookup-palette palette-sym)))
                   #:dark? (is-dark-palette palette-sym)))

;; The two DMZ cursor sets, as each distribution names the directory it installs
;; them into.  Void's `xcursor-vanilla-dmz' installs DMZ-White's artwork as
;; @file{Vanilla-DMZ} and its `xcursor-vanilla-dmz-aa' installs DMZ-Black's as
;; @file{Vanilla-DMZ-AA}; Debian's `dmz-cursor-theme' keeps upstream's own two
;; directories.  A compositor and a toolkit load a cursor theme by directory name
;; and fall back to whatever they find when the name is not there, so this table
;; is the difference between the cursor a palette asked for and an accidental
;; one.
(define cursor-theme-names
  '((void . ((light . "Vanilla-DMZ")
             (dark . "Vanilla-DMZ-AA")))
    (debian . ((light . "DMZ-White")
               (dark . "DMZ-Black")))))

(define (cursor-distribution)
  "Return which distribution's cursor names this machine's packages install.
Read from the init system, as the application list and the package backends read
it: runit is Void's, systemd is Debian's."
  (case (init-system)
    [(runit) 'void]
    [(systemd) 'debian]
    [else (error "no cursor theme names for this init system:" (init-system))]))

(define (get-cursor-theme palette-sym)
  "Return the cursor theme the desktop wears.
DMZ, in the shade that contrasts with the palette: a dark desktop gets the light
cursor and a light desktop the dark one, because a cursor is read against the
surface it is over and a white cursor on a white window is a cursor nobody can
find.  It follows @code{dark?} and not the accent, which is what
@code{palette-registry} holds no entry for.  @var{palette-sym} is accepted so
every palette getter can be called alike."
  (let* ((names (cdr (assoc (cursor-distribution) cursor-theme-names)))
         (shade (if (is-dark-palette palette-sym) 'light 'dark)))
    (cdr (assoc shade names))))

(define (get-cursor-size palette-sym)
  "Return the cursor size used with a palette.
The machine's @code{heks-linux-cursor-size}, in logical pixels, which is one
number for the compositor, GTK and every client that reads
@env{XCURSOR_SIZE} - the argument exists so that all palette getters can be
called alike."
  (number->string (heks-linux-cursor-size)))

;; --- App Opacities ---
;;
;; Opacity is a palette property, not an application default: a theme that wants
;; more of the wallpaper to show through lowers these fractions, and the surface
;; follows.  Each value is the alpha of that app's main background, so 1 means
;; fully opaque and 0 fully transparent.

(define (get-terminal-opacity palette-sym)
  "Return the terminal window background opacity a palette declares.
The value is a 0-1 fraction used for Kitty's @code{background_opacity}; the
Golden Gate pair asks for a lower value so the compositor blur shows through."
  (cdr (assoc 'terminal-opacity
              (lookup-palette palette-sym))))

(define (get-rofi-opacity palette-sym)
  "Return the Rofi window background opacity a palette declares.
The value is a 0-1 fraction applied to the launcher panel behind the search
results, so the wallpaper shows through the menu the same way it shows through
the terminal."
  (cdr (assoc 'rofi-opacity
              (lookup-palette palette-sym))))

(define (get-waybar-opacity palette-sym)
  "Return the Waybar bar background opacity a palette declares.
The value is a 0-1 fraction applied to the bar's own background, for the machines
whose session draws Waybar instead of Bálkr."
  (cdr (assoc 'waybar-opacity
              (lookup-palette palette-sym))))

(define (get-surface-opacity palette-sym)
  "Return the shell bar's background opacity a palette declares.
The value is a 0-1 fraction applied to the bar's background, over the material
@code{balkr-bar-base} mixes.  One entry per palette: the launcher, the
notification centre and the cards are separate surfaces and take their material
from the
same theme."
  (cdr (assoc 'surface-opacity
              (lookup-palette palette-sym))))

(define (get-mako-opacity palette-sym)
  "Return the notification banner's background opacity a palette declares.
The value is a 0-1 fraction applied to the banner panel behind its text.  It is
a little more opaque than the bar's, because a notification is read at a glance
over whatever wallpaper is behind it and is then gone; the palette still decides
how much of the picture shows through."
  (cdr (assoc 'mako-opacity
              (lookup-palette palette-sym))))
