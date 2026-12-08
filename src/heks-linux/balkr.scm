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
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (balkr-config install-balkr-config
                         balkr-config-dir balkr-config-filename
                         balkr-bar-height balkr-bar-radius
                         balkr-bar-tint balkr-bar-neutral-light
                         balkr-bar-neutral-dark balkr-bar-base balkr-bar-ink
                         balkr-icon-font balkr-extra-css
                         balkr-tasks
                         balkr-rows balkr-overflow-rows balkr-settings
                         balkr-stacking-config-filename
                         balkr-stacking-command))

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
  (make-parameter 0))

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

;; The face the bar's glyphs *would* be drawn from.  Nothing below names a
;; glyph any more: every mark is a name in Balkr's own bundled set, written into
;; a private icon theme and drawn in the bar's ink at the output's scale - so a
;; bar this module renders has no font dependency at all.  The parameter stays
;; because a machine that adds a row of its own with a private-use character
;; still has somewhere to say which face draws it.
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
  "Return the command that prints @var{icon}, for a reading with nothing to poll.

@var{icon} is a name in Balkr's bundled set - @code{balkr-wallpaper-symbolic}
and the rest - not a character: the bar draws the artwork it ships, in its own
ink, at whatever scale the output uses, so the mark needs no font."
  (format #f "printf '~a'" icon))

(define (balkr-media-command)
  "Return the command a custom reading uses when it needs one line of a player."
  (string-append "playerctl metadata --format '{{title}} — {{artist}}'"
                 " 2>/dev/null || echo 'Nothing playing'"))

(define (balkr-tasks)
  "Return the window tracking reading: the bar's taskbar, grouped by workspace.

It is the reading that makes the bar a taskbar, and the one a floating session
uses instead of a dock.  Bálkr asks the session for the list: Niri has
@command{niri msg -j windows}, and LabWC announces every toplevel through
@code{wlr-foreign-toplevel-management}, which the bar's own tracker follows.  A
compositor that publishes neither leaves the row empty rather than breaking the
bar.

Clicking a window focuses it and the middle button closes it, so the bar and
the dock's window tracking are one vocabulary rather than two."
  `(tasks #:max-length 28
          #:show-workspaces? #t
          #:hide-empty-workspaces? #t
          #:show-icons? #t
          #:expand? #f))

(define (balkr-rows)
  "Return the right half of the bar: the readings that stay on screen.

Every reading carries its clicks.  What belongs to another program is a
@code{custom} reading whose bundled mark opens that program - the launcher, the
notification centre, the palette, the wallpapers, the night light - because one
bar is not a second shell.

Not every action is a row: the clipboard and the capture menu have marks in
that set (=balkr-clipboard-symbolic= and =balkr-capture-symbolic=), but this
desktop keeps them on keys (@code{Mod+V} and @code{Mod+A}) - a row on the bar
is for what is read all day, and a capture menu is opened by the key your hands
already know.  A row of this module's own names a name in that set; a character
here would put the font back on the whole bar."
  `((mpris #:format "{icon} {title}"
           #:max-length 40
           #:interval 2
           #:tooltip "Now playing: {title} — {artist}
Click: open Orpheus · Right-click: play or pause · Middle: next track"
           #:on-click "emacsclient -c -a '' --eval \"(progn (require 'orpheus) (orpheus))\""
           #:on-click-right "playerctl play-pause"
           #:on-click-middle "playerctl next")
    (custom #:exec ,(balkr-icon "balkr-lock-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Passwords, passkeys and one-time codes
Click: open the password manager"
            #:on-click ,(heks-linux-password-command))
    (custom #:exec ,(balkr-icon "balkr-notifications-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Notifications
Click: the centre · Right-click: do not disturb"
            #:on-click "gna --show"
            #:on-click-right "gna --toggle")
    (memory #:format "{icon} {percentage}%"
            #:interval 5
            #:tooltip "RAM: {used} GiB of {total} GiB ({percentage}%)
Available: {avail} GiB
Swap: {swap-used} GiB of {swap-total} GiB
Click: btop"
            #:on-click "kitty btop")
    (audio #:format "{icon}"
           #:muted-format "{icon}"
           #:interval 2
           #:tooltip "Volume: {volume}%
Click: mixer · Right-click: mute · Middle: mute the microphone · Scroll: volume"
           #:on-click "pavucontrol"
           #:on-click-right "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"
           #:on-click-middle "wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"
           #:on-scroll-up "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%+"
           #:on-scroll-down "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-")
    (keyboard #:format "{icon}"
              #:interval 1
              #:tooltip "Caps Lock is on")
    (battery #:format "{icon} {capacity}%"
             #:warning 30
             #:critical 15
             #:interval 30
             #:tooltip "Battery: {capacity}% — {state}
Click: the session menu"
             #:on-click ,(hittir-session-menu-command))
    ;; The way out, on the bar and not only behind the battery: a desktop has no
    ;; battery row at all, and a laptop with its readings folded away has no
    ;; click that ends the session.  The row is the tree's own session menu, so
    ;; its rows run `heks-power' - one answer per init system - rather than a
    ;; chain compiled into another program.
    (custom #:exec ,(balkr-icon "balkr-shut-down-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "The session: log out, restart or shut down
Click: the session menu"
            #:on-click ,(hittir-session-menu-command))
    (power-profile #:format "{icon}"
                   #:interval 5
                   #:tooltip "Power profile: {profile}
Click: next profile"
                   #:on-click "powerprofilesctl cycle")
    (wifi #:disabled-format "{icon} off"
          #:interval 5)
    (bluetooth #:format "{icon}"
               #:disabled-format "{icon} off"
               #:interval 10
               #:tooltip "Bluetooth: {count} device(s)
Click: devices")
    (tray #:spacing 6 #:max-items 6)
    (custom #:exec ,(balkr-icon "balkr-search-symbolic")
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
  `((cpu #:format "{icon} {usage}%"
         #:interval 2
         #:tooltip "CPU: {usage}% of every core
Click: btop"
         #:on-click "kitty btop")
    (disk #:format "{icon} {percentage}%"
          #:path "/"
          #:interval 60
          #:tooltip "Disk: {used} of {total} ({percentage}%)")
    (temperature #:format "{icon} {temperature}°C"
                 #:interval 5
                 #:tooltip "{sensor}: {temperature}°C")
    (custom #:exec ,(balkr-icon "balkr-palette-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Palette: pick one
Click: the palette list"
            #:on-click ,(palette-picker-command))
    (custom #:exec ,(balkr-icon "balkr-wallpaper-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Wallpaper: pick one
Click: the grid · Right-click: shuffle"
            #:on-click "skyla pick"
            #:on-click-right "skyla random")
    (custom #:exec ,(balkr-icon "balkr-night-light-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Night light
Click: warm the screen · Right-click: leave it neutral"
            #:on-click "kveld --toggle")
    (custom #:exec ,(balkr-icon "balkr-monitor-symbolic")
            #:interval 0
            #:format "{icon}"
            #:tooltip "Displays: arrange the screens
Click: the display studio"
            #:on-click "vindauga")
    (language #:codes ,(heks-linux-keyboard-layout)
              #:interval 2
              #:format " {text}"
              #:tooltip "Keyboard layout: {text}
Click: next layout · Right-click: previous layout"
              #:on-click "niri msg action switch-layout next"
              #:on-click-right "niri msg action switch-layout prev")
    (backlight #:format "{icon}"
               #:interval 2
               #:tooltip "Brightness: {percent}%
Click: brighter · Right-click: full · Scroll: adjust"
               #:on-click "brightnessctl set 5%+"
               #:on-click-right "brightnessctl set 100%"
               #:on-scroll-up "brightnessctl set 5%+"
               #:on-scroll-down "brightnessctl set 5%-")))

;; --- The settings file ---

(define* (balkr-settings #:key (palette (heks-linux-palette))
                         (sans-font (heks-linux-sans-font))
                         (tasks? #f)
                         (edge #f))
  "Return the Bálkr settings file as one S-expression.

@var{palette} names the palette the bar's colours come from and
@var{sans-font} the face its text is set in; both default to what the desktop
wears.

@var{tasks?} is the one row that depends on which session drew the bar: the
window list belongs to the floating session, whose bar *is* the taskbar, and not
to the tiling one, where the dock already lists the same windows and a second
list in the middle of the screen is the same information twice.  So the two
sessions read two files, and the difference between them is this one word.

@var{edge} is the screen edge the bar is drawn against, defaulting to the one
that kind of bar belongs on: a menu bar at the top, where a desktop's menus have
always been, and a taskbar at the bottom, where the hand already is.  A machine
that wants its windows listed along the top passes @code{'top} and gets the
same rows there; the value is written into the file, so the bar that re-reads it
moves without being restarted."
  `(balkr!
    #:bars
    (list (bar #:name 'main
               #:edge ,(list 'quote (if edge edge (if tasks? 'bottom 'top)))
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
               ;; The middle of the bar: the window list where the session has no
               ;; dock to hold one, and nothing at all under Niri.  The empty
               ;; case is written quoted, because a bare `()' is not something
               ;; the settings language can read.
               #:center ,(if tasks?
                           `(list ,(balkr-tasks))
                           ''())
               #:right (list ,@(balkr-rows))
               #:overflow (list ,@(balkr-overflow-rows))
               #:overflow-expanded? #f))))

(define* (balkr-config #:key (palette (heks-linux-palette))
                       (sans-font (heks-linux-sans-font))
                       (tasks? #f)
                       (edge #f))
  "Render the Bálkr @file{settings.scm} file as text.

@var{tasks?} says whether this file is the floating session's, whose bar carries
the window list; see @code{balkr-settings}.  @var{edge} is the screen edge the
bar is drawn against, defaulting to the one that kind of bar belongs on - see
@code{balkr-settings} too."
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
      (pretty-print (balkr-settings #:palette palette
                                    #:sans-font sans-font
                                    #:tasks? tasks?
                                    #:edge edge)
                    port)
      (newline port))))

(define balkr-config-filename
  (make-parameter "settings.scm"))

;; The floating session's own file, beside the tiling session's: LabWC's bar
;; carries the window list because that session has no dock, and a bar that
;; changed shape with the compositor is one file, not one parameter a running
;; bar cannot re-read.  Bálkr is started with @code{--config} for this one and
;; with its default for the other, so neither session can be the wrong bar.
(define balkr-stacking-config-filename
  (make-parameter "labwc-settings.scm"))

(define balkr-config-dir
  (make-parameter (format #f "~a/.config/balkr"
                          (or (getenv "HOME") "/tmp"))))

(define (balkr-stacking-command)
  "Return the command that starts the bar of the floating session.

The path is written with @env{HOME} rather than expanded here: the line is
rendered into the session's autostart on the machine that builds the medium, and
the account that runs it reads its own home.  Every startup line goes through
@code{sh -c}, so the variable is the shell's to expand."
  (format #f "balkr --config \"$HOME/.config/balkr/~a\""
          (balkr-stacking-config-filename)))

(define* (install-balkr-config)
  "Write both Bálkr settings files to @code{balkr-config-dir}.

@file{settings.scm} is the tiling session's bar - no window list in the middle,
because the dock has one - and @file{labwc-settings.scm} is the floating
session's, where the bar is the taskbar.  One task writes both so a session
cannot be left pointing at a file the other one wrote.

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
  (install-config-file! #:name (balkr-stacking-config-filename)
                        #:dir (balkr-config-dir)
                        #:contents (balkr-config #:palette (heks-linux-palette)
                                                 #:sans-font (heks-linux-sans-font)
                                                 #:tasks? #t))
  (log-success s "Installed balkr configuration"))

;;; balkr.scm ends here
