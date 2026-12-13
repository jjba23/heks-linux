;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders @file{~/.config/gagn/settings.scm}, the configuration of
;; [[https://github.com/jjba23/gagn][gagn]], the floating desktop widget cards.
;;
;; gagn draws the cards themselves: sixteen kinds, a placement rule, a refresh
;; cadence and a skin, all described by a GNU Guile Scheme program it evaluates
;; with libguile.  The module exists because the desktop needs a curated set of
;; cards rather than an empty one, and because their colours should follow the
;; palette like every other surface.
;;
;; The file is an S-expression printed with @code{pretty-print}; the spec reads
;; it back and asserts on the cards, not on a substring of a template.  A card
;; left out is a card that is not drawn; the whole keyword left out is an empty
;; desktop.

;;; Code:

(define-module (heks-linux gagn)
  #:declarative? #t
  #:use-module (ice-9 pretty-print)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (gagn-config install-gagn-config
                        gagn-config-dir gagn-config-filename
                        gagn-stocks-symbols gagn-card-radius
                        gagn-weather-location gagn-weather-latitude
                        gagn-weather-longitude
                        gagn-cards gagn-settings gagn-toggle-command))

(define s
  (scriba-auto-logger))

;; The stocks the card follows, as Yahoo Finance tickers.  gagn reads this
;; option as one line of text and splits it on commas; a list reaches the
;; runtime as a Scheme list, which the card silently ignores and replaces with
;; its built-in AAPL/MSFT/NVDA.  Six is gagn's maximum.
;;
;; What ships is an empty string, which is the card with no list of its own -
;; the same "claims nothing" rule the timezone and the language follow.  A
;; ticker list is a small statement about where somebody lives and what they
;; work on, and the one this desktop was built around is exactly that: a single
;; exchange's names, one of them the employer's own.  A machine that wants a
;; card sets its own in @file{gagn-settings.scm}:
;;
;; @example
;; (gagn-stocks-symbols "AAPL,MSFT,NVDA")
;; @end example
(define gagn-stocks-symbols
  (make-parameter ""))

;; The corner radius of a card, in pixels.  Niri rounds the blur and the shadow
;; behind each card with the same number, so the two surfaces agree.
(define gagn-card-radius
  (make-parameter 12))

;; The weather card's place.  The location is the label the card prints; the
;; latitude and longitude are what Open-Meteo is actually asked about.  They are
;; strings because the card reads them as text, and a Scheme number is not text:
;; a numeric pair would leave the card pointing at gagn's built-in San
;; Francisco while printing whatever location it was given.
;;
;; The shipped pair is gagn's own built-in one, so the label and the coordinates
;; agree on a machine that never opens @file{gagn-settings.scm}.  A city in the
;; defaults is a city the person who wrote them lived in, read as a statement by
;; everybody who installs the distribution: put yours in your settings file.
(define gagn-weather-location
  (make-parameter "San Francisco"))

(define gagn-weather-latitude
  (make-parameter "37.7749"))

(define gagn-weather-longitude
  (make-parameter "-122.4194"))

(define (gagn-cards)
  "Return the desktop's cards, one @code{(card ...)} form each.

The geometry is the reference set's, laid down the left and the middle of a
1080p screen.  A card a machine does not want is a form to delete; a card it
wants moved is a number to change.  Positions are only where a card starts: the
grip in its header drags it, and what a machine moves is remembered under
@code{$XDG_STATE_HOME/gagn}, not written back into this file."
  `((card 'clock
          #:x 32 #:y 64
          #:style 'digital
          #:format "%H:%M"
          #:date-format "%A, %d %B"
          ;; gagn 0.8.0 draws the date only when a card asks for it, and this
          ;; one has named a date format since the first render: a format with
          ;; nothing to format is a setting that says nothing.
          #:show-date? #t
          #:show-seconds? #f
          #:on-click "gnome-clocks")
    (card 'calendar
          #:x 32 #:y 360
          #:on-click "gnome-calendar")
    (card 'weather
          #:x 420 #:y 64
          ;; The options are spliced in as a literal: a bare list in a value
          ;; position is a call the file's evaluator would compile, and the
          ;; card's coordinates are text.
          #:options ',(list (cons 'location (gagn-weather-location))
                            (cons 'latitude (gagn-weather-latitude))
                            (cons 'longitude (gagn-weather-longitude))
                            (cons 'units "metric")
                            (cons 'forecast-days 3)))
    (card 'battery
          #:x 32 #:y 720
          #:warning 30
          #:critical 15
          #:on-click "gnome-power-statistics")
    (card 'notes
          #:x 32 #:y 920
          #:width 340
          #:height 260
          #:title "Notes"
          #:text "Golden Gate widgets
Edit settings.scm to make this note yours.")
    (card 'reminders
          #:x 420 #:y 320
          #:items "Review the release,Water the plants,Read the Guile manual")
    (card 'world-clock
          #:x 820 #:y 64
          #:width 260
          #:height 260
          #:cities "Cupertino=America/Los_Angeles,London=Europe/London,Tokyo=Asia/Tokyo"
          #:day-night? #t)
    (card 'stocks
          #:x 820 #:y 360
          #:width 340
          #:height 280
          #:options ',(list (cons 'symbols (gagn-stocks-symbols))))
    (card 'now-playing
          #:x 820 #:y 680
          #:width 340
          #:height 220
          #:on-click "emacsclient -c -a '' --eval \"(progn (require 'orpheus) (orpheus))\"")
    (card 'system
          #:x 420 #:y 660
          #:width 280
          #:height 280
          ;; gagn 0.8.0's `#:show-load?', which the system card had no way to
          ;; ask for before: the reading a person opens a system card for is
          ;; what the machine is doing right now, not only how full its disk is.
          #:show-load? #t)))

;; --- The settings file ---

(define* (gagn-settings #:key (palette (heks-linux-palette))
                        (sans-font (heks-linux-sans-font)))
  "Return the gagn settings file as one S-expression.

@var{palette} supplies the skin's four colours and @var{sans-font} its face;
both default to what the desktop wears."
  `(gagn!
    #:skin (skin #:foreground ,(readable-ink
                                (get-color palette 'background)
                                (list (get-color palette 'text)
                                      (get-color palette 'primary)))
                 #:background ,(hex-to-rgba
                                (get-color palette 'background)
                                #:alpha
                                (get-surface-opacity palette))
                 #:accent ,(get-color palette 'primary)
                 #:border-color ,(hex-to-rgba (get-color palette 'text-l)
                                              #:alpha 0.15)
                 #:radius ,(gagn-card-radius)
                 #:opacity 1.0
                 #:blur 18
                 #:shine 0.30
                 #:reflection 0.06
                 #:flare 0.12
                 #:font ,(format #f "~a 11" sans-font)
                 #:font-size "11pt")
    #:widgets (list ,@(gagn-cards))))

(define* (gagn-config #:key (palette (heks-linux-palette))
                      (sans-font (heks-linux-sans-font)))
  "Render the gagn @file{settings.scm} file as text."
  (call-with-output-string
    (lambda (port)
      (format port
              ";;; gagn -- generated by heks-linux, do not edit
;;;
;;; Rendered from (heks-linux gagn); edit that module, or set a value in
;;; ~a
;;; and run `maak install-gagn' again.  gagn re-reads this file whenever it is
;;; saved, so a render lands on the desktop without a restart.

"
              (format #f "~a/heks-linux/gagn-settings.scm"
                      (or (getenv "XDG_CONFIG_HOME")
                        (format #f "~a/.config"
                                (or (getenv "HOME") "/tmp")))))
      (display "(use-modules (gagn config))\n\n" port)
      (pretty-print (gagn-settings #:palette palette #:sans-font sans-font) port)
      (newline port))))

(define gagn-config-filename
  (make-parameter "settings.scm"))

(define gagn-config-dir
  (make-parameter (format #f "~a/.config/gagn"
                          (or (getenv "HOME") "/tmp"))))

(define (gagn-toggle-command)
  "Return the command that shows or hides the cards."
  "gagn --toggle")

(define* (install-gagn-config)
  "Write the gagn settings file to @code{gagn-config-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/gagn-settings.scm} first, which is how a
machine replaces the card list or the skin."
  (log-info s "Installing gagn configuration")
  (load-local-overrides '(heks-linux gagn)
                        'gagn-settings)
  (install-config-file! #:name (gagn-config-filename)
                        #:dir (gagn-config-dir)
                        #:contents (gagn-config #:palette (heks-linux-palette)
                                                #:sans-font (heks-linux-sans-font)))
  (log-success s "Installed gagn configuration"))

;;; gagn.scm ends here
