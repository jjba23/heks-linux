;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders @file{~/.config/balkr/settings.scm}, the configuration of
;; [[https://github.com/jjba23/balkr][Bálkr]], the GTK4 layer-shell bar.
;;
;; The bar used to be one surface of a larger shell.  Bálkr is the bar alone:
;; one process, one settings file, no daemon and no control socket, so this
;; module writes exactly what that program reads and nothing else.  The
;; readings that belong to other programs - notifications to gna, the launcher
;; and the clipboard to hittir, the wallpaper to skyla, the night light to
;; kveld - stay there and are reached by a click on a custom reading.
;;
;; The output is a program, not a data file, which is why it is built as an
;; S-expression and printed with @code{pretty-print}: the spec can @code{read}
;; the rendered text back and assert on the tree rather than on a substring of a
;; template.  The tree is what Bálkr evaluates; a substring is what a template
;; hopes.

;;; Code:

(define-module (heks-linux balkr)
  #:declarative? #t
  #:use-module (ice-9 pretty-print)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux toon)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (balkr-config install-balkr-config
                         balkr-config-dir balkr-config-filename
                         balkr-bar-height balkr-bar-radius
                         balkr-bar-tint balkr-bar-neutral-light
                         balkr-bar-neutral-dark balkr-bar-base balkr-bar-ink
                         balkr-icon-font balkr-extra-css
                         balkr-rows balkr-overflow-rows balkr-settings))

(define s
  (scriba-auto-logger))

;; The bar's thickness, in pixels.  One value because the bar is drawn at it and
;; a floating panel has to clear it; Bálkr itself keeps the exclusive zone.
(define balkr-bar-height
  (make-parameter 32))

;; The corner radius of the bar, in pixels.  Niri rounds the blur and the shadow
;; behind the bar with the same number, so a rule at another radius would leave
;; a square patch of blur past a rounded corner.
(define balkr-bar-radius
  (make-parameter 10))

;; How much of the palette's own background survives in the bar, as a 0-1
;; fraction: 0 leaves the neutral menu-bar grey, 1 leaves the palette's colour
;; untouched.  A window background is not a menu bar, so the default moves
;; halfway between them.
(define balkr-bar-tint
  (make-parameter 0.5))

(define balkr-bar-neutral-light
  (make-parameter "#f2f3f5"))

(define balkr-bar-neutral-dark
  (make-parameter "#1b1b1d"))

;; The face the bar's glyphs are drawn from.  Font Awesome Free is in the
;; distribution's font list, and the icon set below is written against it.
(define balkr-icon-font
  (make-parameter "Font Awesome 6 Free Solid"))

;; CSS written in place of the theme's own rule, for the one property the keys
;; above cannot express.  Empty by default, which is rendered as @code{#f}.
(define balkr-extra-css
  (make-parameter ""))

(define* (balkr-bar-base #:key (palette (heks-linux-palette)))
  "Return the bar's own background colour for @var{palette}, without alpha.

@var{palette} is a name from the registry, defaulting to the one the desktop
wears.  Its @code{background} is moved @code{balkr-bar-tint} of the way toward
the neutral grey of its kind, so a warm palette stays warm and a cool one stays
cool while neither becomes a coloured strip."
  (mix-colors (get-color palette 'background)
              (if (is-dark-palette palette)
                (balkr-bar-neutral-dark)
                (balkr-bar-neutral-light))
              #:weight (balkr-bar-tint)))

(define* (balkr-bar-ink #:key (palette (heks-linux-palette)))
  "Return the ink the bar's own text is drawn in on @var{palette}.

The palette's text colour is preferred, but it is measured against the bar's
actual background rather than the palette's: the two differ by
@code{balkr-bar-tint}.  The accent is the second candidate because a palette
that cannot carry its own ink on its own bar is a palette whose accent was
picked to sit on that bar."
  (readable-ink (balkr-bar-base #:palette palette)
                (list (get-color palette 'text)
                      (get-color palette 'primary))))

;; --- The readings ---

(define (balkr-icon icon)
  "Return the command that prints @var{icon}, for a reading with nothing to poll."
  (format #f "printf '~a'" icon))

(define (balkr-media-command)
  "Return the command a custom reading uses when it needs one line of a player."
  (string-append "playerctl metadata --format '{{title}} — {{artist}}'"
                 " 2>/dev/null || echo 'Nothing playing'"))

(define (balkr-rows)
  "Return the right half of the bar: the readings that stay on screen.

Every reading carries its clicks.  What belongs to another program is a
@code{custom} reading whose glyph opens that program - the launcher, the
notification centre, the clipboard, the night light - because one bar is not a
second shell."
  `((mpris #:icon "\uf025"
           #:format "{icon} {title}"
           #:max-length 40
           #:interval 2
           #:tooltip "Now playing: {title} — {artist}
Click: open Orpheus · Right-click: play or pause · Middle: next track"
           #:on-click "emacsclient -c -a '' --eval \"(progn (require 'orpheus) (orpheus))\""
           #:on-click-right "playerctl play-pause"
           #:on-click-middle "playerctl next")
    (custom #:exec ,(balkr-icon "\uf328")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Clipboard history
Click: browse the history"
            #:on-click "hittir --mode clipboard")
    (custom #:exec ,(balkr-icon "\uf084")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Passwords, passkeys and one-time codes
Click: open the password manager"
            #:on-click ,(heks-linux-password-command))
    (custom #:exec ,(balkr-icon "\uf0f3")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Notifications
Click: the centre · Right-click: do not disturb"
            #:on-click "gna --show"
            #:on-click-right "gna --toggle")
    (custom #:exec ,(balkr-icon "\uf030")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Capture — screenshot, GIF or video
Click: choose what to take · Right-click: edit the last capture"
            #:on-click "heks-capture choose"
            #:on-click-right "heks-capture studio")
    (memory #:icon "\uf0c9"
            #:format "{icon} {percentage}%"
            #:interval 5
            #:tooltip "RAM: {used} GiB of {total} GiB ({percentage}%)
Available: {avail} GiB
Swap: {swap-used} GiB of {swap-total} GiB
Click: btop"
            #:on-click "kitty btop")
    (audio #:icon "\uf028"
           #:muted-icon "\uf026"
           #:format "{icon}"
           #:muted-format "{icon}"
           #:interval 2
           #:tooltip "Volume: {volume}%
Click: mixer · Right-click: mute · Middle: mute the microphone · Scroll: volume"
           #:on-click "pavucontrol"
           #:on-click-right "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"
           #:on-click-middle "wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"
           #:on-scroll-up "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%+"
           #:on-scroll-down "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-")
    (keyboard #:format "⇪"
              #:interval 1
              #:tooltip "Caps Lock is on")
    (battery #:icon "\uf240"
             #:charging-icon "\uf0e7"
             #:format "{icon} {capacity}%"
             #:warning 30
             #:critical 15
             #:interval 30
             #:tooltip "Battery: {capacity}% — {state}
Click: the session menu"
             #:on-click "hittir --session-menu")
    (power-profile #:icon "\uf0e7"
                   #:format "{icon}"
                   #:interval 5
                   #:tooltip "Power profile: {profile}
Click: next profile"
                   #:on-click "powerprofilesctl cycle")
    (wifi #:icon "\uf1eb"
          #:disabled-format "{icon} off"
          #:interval 5)
    (bluetooth #:icon "\uf293"
               #:format "{icon}"
               #:disabled-format "{icon} off"
               #:interval 10
               #:tooltip "Bluetooth: {count} device(s)
Click: devices")
    (tray #:spacing 6 #:max-items 6)
    (custom #:exec ,(balkr-icon "\uf002")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Search applications
Click: the launcher · Right-click: switch windows"
            #:on-click "hittir --launcher"
            #:on-click-right "hittir --mode window")
    (clock #:format "%a %d %b  %H:%M"
           #:interval 5
           #:tooltip "{calendar}
Click: calendar · Right-click: copy the time"
           #:on-click "gnome-calendar"
           #:on-click-right "wl-copy \"$(date '+%Y-%m-%d %H:%M:%S')\"")))

(define (balkr-overflow-rows)
  "Return the readings kept behind the chevron at the end of the right half.

Folding these away is what keeps the right half the width a menu bar has: a tile
for every program is a bar where the clock, the one reading that has to be found
without looking, ends up somewhere in the middle."
  `((cpu #:icon "\uf2db"
         #:format "{icon} {usage}%"
         #:interval 2
         #:tooltip "CPU: {usage}% of every core
Click: btop"
         #:on-click "kitty btop")
    (disk #:icon "\uf0a0"
          #:format "{icon} {percentage}%"
          #:path "/"
          #:interval 60
          #:tooltip "Disk: {used} of {total} ({percentage}%)")
    (temperature #:icon "\uf2c9"
                 #:format "{icon} {temperature}°C"
                 #:interval 5
                 #:tooltip "{sensor}: {temperature}°C")
    (custom #:exec ,(balkr-icon "\uf518")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Every keyboard shortcut
Click: the reference · Right-click: the documentation"
            #:on-click ,(toon-spawn-command (toon-keys-command))
            #:on-click-right ,(toon-spawn-command (toon-docs-command)))
    (custom #:exec ,(balkr-icon "\uf53f")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Palette: browse the palettes
Click: browse · Right-click: the quick picker"
            #:on-click ,(toon-spawn-command (toon-palettes-command))
            #:on-click-right ,(palette-picker-command))
    (custom #:exec ,(balkr-icon "\uf03e")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Wallpaper: pick one
Click: the wallpapers · Right-click: shuffle"
            #:on-click ,(toon-spawn-command (toon-walls-command))
            #:on-click-right "heks-wallpaper random")
    (custom #:exec ,(balkr-icon "\uf186")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Night light
Click: warm the screen · Right-click: leave it neutral"
            #:on-click "kveld --toggle")
    (language #:codes ,(heks-linux-keyboard-layout)
              #:interval 2
              #:format " {text}"
              #:tooltip "Keyboard layout: {text}
Click: next layout · Right-click: previous layout"
              #:on-click "niri msg action switch-layout next"
              #:on-click-right "niri msg action switch-layout prev")
    (backlight #:icon "\uf185"
               #:format "{icon}"
               #:interval 2
               #:tooltip "Brightness: {percent}%
Click: brighter · Right-click: full · Scroll: adjust"
               #:on-click "brightnessctl set 5%+"
               #:on-click-right "brightnessctl set 100%"
               #:on-scroll-up "brightnessctl set 5%+"
               #:on-scroll-down "brightnessctl set 5%-")))

;; --- The settings file ---

(define* (balkr-settings #:key (palette (heks-linux-palette))
                         (sans-font (heks-linux-sans-font)))
  "Return the Bálkr settings file as one S-expression.

@var{palette} names the palette the bar's colours come from and
@var{sans-font} the face its text is set in; both default to what the desktop
wears."
  `(balkr!
    #:bars
    (list (bar #:name 'main
               #:edge 'top
               ;; A menu bar belongs on the top layer: niri keeps top-layer
               ;; surfaces fixed while the workspaces zoom out in its overview.
               #:layer 'top
               #:monitor "all"
               #:monitors '()
               #:when 'always
               #:height ,(balkr-bar-height)
               #:spacing 6
               #:padding 12
               #:exclusive? #t
               #:font ,sans-font
               #:font-size "11pt"
               #:icon-font ,(balkr-icon-font)
               #:foreground ,(balkr-bar-ink #:palette palette)
               #:background ,(hex-to-rgba (balkr-bar-base #:palette palette)
                                          #:alpha
                                          (get-surface-opacity palette))
               #:accent ,(get-color palette 'primary)
               #:border-color ,(hex-to-rgba (get-color palette 'text-l)
                                            #:alpha 0.15)
               #:radius ,(balkr-bar-radius)
               #:blur 18
               #:shine 0.38
               #:reflection 0.10
               #:flare 0.12
               #:css ,(let ((css (balkr-extra-css)))
                        (if (string-null? css) #f css))
               ;; A menu bar's left half: the machine's own menu behind a mark,
               ;; then that application's File, Edit and View.
               #:left (list (start)
                            (menu #:shortcuts? #t
                                  #:app-name? #t
                                  #:accelerator-style 'emacs))
               #:center '()
               #:right (list ,@(balkr-rows))
               #:overflow (list ,@(balkr-overflow-rows))
               #:overflow-expanded? #f))))

(define* (balkr-config #:key (palette (heks-linux-palette))
                       (sans-font (heks-linux-sans-font)))
  "Render the Bálkr @file{settings.scm} file as text."
  (call-with-output-string
    (lambda (port)
      (format port
              ";;; balkr -- generated by heks-linux, do not edit
;;;
;;; Rendered from (heks-linux balkr); edit that module, or set a value in
;;; ~a
;;; and run `maak install-balkr' again.  Bálkr re-reads this file whenever it
;;; is saved, so a render lands in the running bar without a restart.
;;;
;;; The colours, the fonts and the commands come from the palette in
;;; ~a
;;; and from the settings in (heks-linux user-settings).

"
              (format #f "~a/heks-linux/balkr-settings.scm"
                      (or (getenv "XDG_CONFIG_HOME")
                        (format #f "~a/.config"
                                (or (getenv "HOME") "/tmp"))))
              (format #f "~a/heks-linux/local-settings.scm"
                      (or (getenv "XDG_CONFIG_HOME")
                        (format #f "~a/.config"
                                (or (getenv "HOME") "/tmp")))))
      (display "(use-modules (balkr config))\n\n" port)
      (pretty-print (balkr-settings #:palette palette #:sans-font sans-font)
                    port)
      (newline port))))

(define balkr-config-filename
  (make-parameter "settings.scm"))

(define balkr-config-dir
  (make-parameter (format #f "~a/.config/balkr"
                          (or (getenv "HOME") "/tmp"))))

(define* (install-balkr-config)
  "Write the Bálkr settings file to @code{balkr-config-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/balkr-settings.scm} first.  A running bar
picks the settings up on its own, so nothing here has to signal it."
  (log-info s "Installing balkr configuration")
  (load-local-overrides '(heks-linux balkr)
                        'balkr-settings)
  (install-config-file! #:name (balkr-config-filename)
                        #:dir (balkr-config-dir)
                        #:contents (balkr-config #:palette (heks-linux-palette)
                                                 #:sans-font (heks-linux-sans-font)))
  (log-success s "Installed balkr configuration"))

;;; balkr.scm ends here
