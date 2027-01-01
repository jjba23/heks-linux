;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders @file{~/.config/auga-lens/settings.scm}, the configuration of
;; [[https://github.com/jjba23/auga-lens][AugaLens]], the overlay program the
;; session runs: a magnifying lens, a full-screen zoom, a colour picker, a key
;; HUD and the card a volume or brightness change asks for.
;;
;; AugaLens draws the overlays themselves: their palette, their placement, their
;; material and their timings are all described by a GNU Guile Scheme program it
;; evaluates with libguile.  The module exists because the desktop needs a set
;; of overlays rather than the program's own defaults, and because their colours
;; should follow the palette like every other surface.
;;
;; The file is an S-expression printed with @code{pretty-print}; the spec reads
;; it back and asserts on the form, not on a substring of a template.  A key
;; left out is the program's default, not a broken file.

;;; Code:

(define-module (heks-linux auga-lens)
  #:declarative? #t
  #:use-module (ice-9 pretty-print)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (auga-lens-config install-auga-lens-config
                             auga-lens-config-dir auga-lens-config-filename
                             auga-lens-settings auga-lens-radius
                             auga-lens-key-hud? auga-lens-osd?))

(define s
  (scriba-auto-logger))

;; The corner radius of the cards, in pixels.  AugaLens rounds the card the
;; volume and brightness change draws and each pill of the key HUD with this
;; number, and Niri rounds the blur and the shadow behind them with the same
;; one, so the two surfaces agree.
(define auga-lens-radius
  (make-parameter 16))

;; Whether the desktop shows the keys being pressed.  Off by default: the pills
;; draw over every window a presentation looks at, and a machine that wants them
;; asks here - which is a setting of its own rather than an edit of the rendered
;; file, since a save of that file is a render away from being overwritten.
(define auga-lens-key-hud?
  (make-parameter #f))

;; Whether the desktop draws the card a volume or brightness change asks for,
;; watched in the backlight and the default sink.  Off leaves the two watchers
;; retired: nothing reads the backlight four times a second.
(define auga-lens-osd?
  (make-parameter #t))

;; --- The settings file ---

(define* (auga-lens-settings #:key (palette (heks-linux-palette))
                             (sans-font (heks-linux-sans-font)))
  "Return the AugaLens settings file as one S-expression.

@var{palette} supplies the three colours every surface is drawn in - the ink of
the pills, the material under them and the accent of a lens rim, a picker chip
and a level bar - and @var{sans-font} the face their text is set in; both
default to what the desktop wears.

Every key of the program's settings language is named, including the ones whose
value is the program's own default: a key AugaLens does not know is ignored, so
a misspelled one here would be a setting that silently went back to a default
nobody chose.  The numbers are therefore the reference set's and only the
colours, the material, the radius and the face are the desktop's.

The two placements are the reference set's: the key HUD in the bottom right
corner, where a presenter's slides have nothing to say, and the volume card
bottom centre, where a television has put its own since the first one."
  `(auga-lens!
    ;; A stylesheet of this desktop's own, appended to the generated one; the
    ;; palette's colours are all in this file, so there is none.
    #:style-css #f
    #:foreground ,(readable-ink (get-color palette 'background)
                                (list (get-color palette 'text)
                                      (get-color palette 'primary)))
    #:background ,(hex-to-rgba (get-color palette 'background)
                               #:alpha
                               (get-surface-opacity palette))
    #:accent ,(get-color palette 'primary)
    #:border-color ,(hex-to-rgba (get-color palette 'text-l)
                                 #:alpha 0.15)
    #:border-width 1
    #:radius ,(auga-lens-radius)
    ;; The background already carries the palette's opacity, so the program
    ;; multiplies it by nothing: two half-transparent veils are one too many.
    #:opacity 1.0
    #:material 'glass
    ;; A frosted card without a shadow is a rectangle of blur; the shadow keeps
    ;; its own 14px inside the surface, which is what the margin leaves for it.
    #:shadow? #t
    #:font ,sans-font
    #:font-size "11pt"
    ;; The overlays sit on the top layer: a key HUD under a fullscreen window is
    ;; a HUD nobody sees.  The output is the compositor's to choose - Niri hands
    ;; the overlays the monitor the pointer is on, and one output named here
    ;; would be the same one on both machines.
    #:layer 'overlay
    #:output #f
    #:margin 12
    #:top-margin 12
    ;; The lens the pointer drags: a 220px circle that magnifies 2.5x, with a
    ;; 3px rim in the accent and everything outside it dimmed by a third.
    #:lens-size 220
    #:lens-zoom 2.5
    #:lens-shape 'circle
    #:lens-border 3
    #:lens-dim 0.35
    #:lens-crosshair? #t
    ;; The full-screen zoom, the picker's magnification and the colour a pick
    ;; copies - hex, which is what a stylesheet takes.
    #:zoom-factor 2
    #:zoom-min 1.25
    #:zoom-max 8
    #:zoom-step 0.5
    #:picker-zoom 12
    #:picker-grid? #t
    #:picker-format 'hex
    #:key-hud? ,(auga-lens-key-hud?)
    #:key-hud-position 'bottom-right
    #:key-hud-size 28
    #:key-hud-timeout 1600
    #:osd? ,(auga-lens-osd?)
    #:osd-position 'bottom-center
    #:osd-size 240
    #:osd-timeout 1400
    ;; The two watchers the volume card lives on.  They are ones the program
    ;; knows, so a machine that wants no watcher sets the same key in its own
    ;; override rather than turning it off here for everybody.
    #:watch-brightness? #t
    #:watch-volume? #t
    ;; The input devices the key HUD reads - every readable /dev/input/event* -
    ;; and the two external programs a session may name: the program's own
    ;; grim and its own clipboard.
    #:input-devices #f
    #:capture-command #f
    #:copy-command #f))

(define* (auga-lens-config #:key (palette (heks-linux-palette))
                           (sans-font (heks-linux-sans-font)))
  "Render the AugaLens @file{settings.scm} file as text."
  (call-with-output-string
    (lambda (port)
      (format port
              ";;; auga-lens -- generated by heks-linux, do not edit
;;;
;;; Rendered from (heks-linux auga-lens); edit that module, or set a value in
;;; ~a
;;; and run `maak install-auga-lens' again.  AugaLens re-reads this file
;;; whenever it is saved, so a render lands in the running overlays without a
;;; restart.

"
              (format #f "~a/heks-linux/auga-lens-settings.scm"
                      (or (getenv "XDG_CONFIG_HOME")
                        (format #f "~a/.config"
                                (or (getenv "HOME") "/tmp")))))
      (display "(use-modules (auga-lens config))\n\n" port)
      (pretty-print (auga-lens-settings #:palette palette
                                        #:sans-font sans-font)
                    port)
      (newline port))))

(define auga-lens-config-filename
  (make-parameter "settings.scm"))

(define auga-lens-config-dir
  (make-parameter (format #f "~a/.config/auga-lens"
                          (or (getenv "HOME") "/tmp"))))

(define* (install-auga-lens-config)
  "Write the AugaLens settings file to @code{auga-lens-config-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/auga-lens-settings.scm} first, which is how a
machine moves a card or turns the key HUD off without forking.  A running
AugaLens watches its settings file, so nothing here has to signal it."
  (log-info s "Installing auga-lens configuration")
  (load-local-overrides '(heks-linux auga-lens)
                        'auga-lens-settings)
  (install-config-file! #:name (auga-lens-config-filename)
                        #:dir (auga-lens-config-dir)
                        #:contents (auga-lens-config #:palette (heks-linux-palette)
                                                     #:sans-font (heks-linux-sans-font)))
  (log-success s "Installed auga-lens configuration"))

;;; auga-lens.scm ends here
