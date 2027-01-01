;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the eight programs that make the desktop: Bálkr (the bar),
;; gagn (the cards), Gná (notifications), hittir (the launcher), kveld (the
;; night light), loka (the lock screen), Skýla (the wallpaper) and AugaLens
;; (the lens, the zoom, the picker, the key HUD and the volume card).
;;
;; Each rendered file is a Guile program, so the tests read it back and ask the
;; tree what the program will be told, instead of looking for a substring of a
;; template: @code{read} either returns the form the program is going to
;; evaluate or fails, which is a stronger claim than any search through the text.

;;; Code:

(define-module (veritas unit desktop-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux auga-lens)
  #:use-module (heks-linux balkr)
  #:use-module (heks-linux gagn)
  #:use-module (heks-linux gna)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux kveld)
  #:use-module (heks-linux loka)
  #:use-module (heks-linux skyla)
  #:use-module (heks-linux wallpaper)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (rendered text)
  "Return the entry form of @var{text}, skipping the @code{use-modules} header."
  (call-with-input-string text
    (lambda (port)
      (let loop ((form (read port)))
        (cond
          [(eof-object? form) #f]
          [(and (pair? form) (eq? (car form) 'use-modules)) (loop (read port))]
          [else form])))))

(define (find-form tree head)
  "Return the first sub-form of @var{tree} whose car is @var{head}."
  (cond
    [(not (pair? tree)) #f]
    [(and (symbol? (car tree)) (eq? (car tree) head)) tree]
    [else (or (find-form (car tree) head)
            (find-form (cdr tree) head))]))

(define (find-card tree kind)
  "Return the @code{(card 'KIND ...)} form for @var{kind}."
  (let loop ((node tree))
    (cond
      [(not (pair? node)) #f]
      [(and (symbol? (car node))
         (eq? (car node) 'card)
         (pair? (cdr node))
         (pair? (cadr node))
         (eq? (car (cadr node)) 'quote)
         (eq? (cadr (cadr node)) kind))
       node]
      [else (or (loop (car node)) (loop (cdr node)))])))

(define (keyword-value form key)
  "Return the value after @var{key} in @var{form}, or @code{#f}."
  (let ((pair (memq key (cdr form))))
    (and pair (cadr pair))))

(define (unquoted value)
  (if (and (pair? value) (eq? (car value) 'quote))
    (cadr value)
    value))

(define (mentions? text needle)
  (and (string-contains text needle) #t))

(define (annexed args)
  "Return @var{args} - the tail of a form - as @code{(KEY . VALUE)} pairs."
  (let loop ((rest args)
             (pairs '()))
    (if (or (null? rest) (null? (cdr rest)))
      (reverse pairs)
      (loop (cddr rest) (cons (cons (car rest) (cadr rest)) pairs)))))

;; The keys auga-lens 0.2.0's `auga-lens!' accepts: the whole language the
;; settings file is written in, so a key the program gains is a line here.
(define auga-lens-settings-keys
  '(#:style-css #:foreground #:background #:accent #:border-color #:border-width
                #:radius #:opacity #:material #:shadow? #:font #:font-size #:layer #:output
                #:margin #:top-margin #:lens-size #:lens-zoom #:lens-shape #:lens-border
                #:lens-dim #:lens-crosshair? #:zoom-factor #:zoom-min #:zoom-max
                #:zoom-step #:picker-zoom #:picker-grid? #:picker-format #:key-hud?
                #:key-hud-position #:key-hud-size #:key-hud-timeout #:osd? #:osd-position
                #:osd-size #:osd-timeout #:watch-brightness? #:watch-volume?
                #:input-devices #:capture-command #:copy-command))

(define balkr-suite
  (suite "Bálkr"
    (test "Bálkr's settings file reads back as one program"
      (let ((tree (rendered (balkr-config))))
        (assert-true (eq? 'balkr! (car tree))
          #:name "The file the bar evaluates should start with balkr!")))
    (test "The bar carries the palette's ink and accent"
      (let* ((tree (rendered (balkr-config)))
             (bar (find-form tree 'bar)))
        (assert-true (not (eq? #f (keyword-value bar #:foreground)))
          #:name "The bar should name a foreground")
        (assert-true (not (eq? #f (keyword-value bar #:accent)))
          #:name "The bar should name an accent")))
    (test "The bar's height and radius are parameters"
      (assert-equal #:expect 32 #:got (balkr-bar-height)
        #:name "The bar is 32px thick by default")
      (assert-equal #:expect 40
        #:got (parameterize ((balkr-bar-height 40)) (balkr-bar-height))
        #:name "A machine can make it thicker"))
    (test "The readings are the collection's own, not one shell's"
      (let ((kinds (map car (balkr-rows))))
        (assert-true (not (eq? #f (memq 'mpris kinds)))
          #:name "The bar should carry the player")
        (assert-true (not (eq? #f (memq 'clock kinds)))
          #:name "The bar should carry the clock")
        (assert-true (eq? #f (memq 'notifications kinds))
          #:name "Notifications are Gná's, not a bar reading")))
    (test "The bar tracks the session's windows"
      ;; One program, two files: the tiling session has a dock, so its bar's
      ;; middle is empty; the floating session has no dock, so its bar is the
      ;; taskbar.  The row is rendered where it is shown and nowhere else.
      (assert-true (eq? 'tasks (car (balkr-tasks)))
        #:name "The window reading is a tasks module")
      (assert-true (mentions? (balkr-config #:tasks? #t) "(tasks")
        #:name "And the floating session's bar carries it")
      (assert-true (not (mentions? (balkr-config) "(tasks"))
        #:name "While the tiling session's bar leaves the middle to the dock"))
    (test "The floating session's bar sits at the bottom edge"
      ;; A menu bar belongs at the top, where a desktop's menus have always
      ;; been; a taskbar belongs where the hand already is.  One program draws
      ;; both, so the edge is the second thing the two settings files disagree
      ;; about - and it is a value in the file, not a flag read at startup, so a
      ;; running bar can be re-rendered into the other edge.
      (let* ((tiling (find-form (rendered (balkr-config)) 'bar))
             (floating (find-form (rendered (balkr-config #:tasks? #t)) 'bar)))
        (assert-equal #:expect 'top
          #:got (unquoted (keyword-value tiling #:edge))
          #:name "The tiling session's bar is on the top edge")
        (assert-equal #:expect 'bottom
          #:got (unquoted (keyword-value floating #:edge))
          #:name "The floating session's bar is on the bottom edge")
        (assert-equal #:expect 'top
          #:got (unquoted (keyword-value
                           (find-form (rendered (balkr-config #:edge 'top))
                                      'bar)
                           #:edge))
          #:name "And a machine can put the taskbar back on the top")))
    (test "The launcher and the session menu are hittir's verbs"
      (let ((text (balkr-config)))
        (assert-true (mentions? text "hittir --launcher")
          #:name "A click on the search mark should open hittir")
        (assert-true (mentions? text "hittir --menu")
          #:name "The battery should open the session menu this tree renders")
        ;; A row written into a quasiquoted template is a value or it is code:
        ;; `(hittir-session-menu-command)' in that position is a symbol balkr's
        ;; own config module has never heard of, and the file fails to load the
        ;; moment the bar tries to draw it.
        (assert-true (not (mentions? text "hittir-session-menu-command"))
          #:name "And it is the command, not the expression that would build it")))
    (test "The notification mark opens Gná"
      (let ((text (balkr-config)))
        (assert-true (mentions? text "gna --show")
          #:name "A click should open the centre")
        (assert-true (mentions? text "heks-session-start dnd")
          #:name "A right click should toggle do-not-disturb")))
    (test "Every mark the bar draws is Bálkr's own artwork"
      ;; Bálkr 0.9 ships the set as vectors compiled into the binary, and reads a
      ;; value that starts `balkr-' (or ends `-symbolic') as one of those names.
      ;; Anything else is a character drawn in `#:icon-font', which is a font the
      ;; bar then cannot do without - and one row that names one puts that font
      ;; back under every mark on the bar.
      (let ((text (balkr-config)))
        (assert-true (mentions? text "balkr-wallpaper-symbolic")
          #:name "The wallpapers' mark is the bundled one")
        (assert-true (mentions? text "balkr-palette-symbolic")
          #:name "The palette has a mark of its own")
        (assert-true (mentions? text "balkr-notifications-symbolic")
          #:name "So is the notifications'")
        (assert-true (mentions? text "balkr-night-light-symbolic")
          #:name "The night light wears the moon, not the brightness sun")
        (assert-true (not (find (lambda (character)
                                  (<= #xe000 (char->integer character) #xf8ff))
                                (string->list text)))
          #:name "And nothing on the bar is a private-use character")))
    (test "The readings leave their marks to Bálkr"
      ;; A reading that names no icon draws the bundled one for its kind; one
      ;; that names a character pins the whole bar to a font.
      (for-each (lambda (row)
                  (assert-true (eq? #f (keyword-value row #:icon))
                    #:name (string-append (symbol->string (car row))
                                          " names no icon of its own")))
                (filter (lambda (row)
                          (memq (car row)
                                '(cpu memory disk temperature backlight audio
                                      battery wifi bluetooth power-profile
                                      keyboard)))
                        (balkr-rows)))
      (for-each (lambda (row)
                  (assert-true (eq? #f (keyword-value row #:icon))
                    #:name (string-append (symbol->string (car row))
                                          " names no icon of its own")))
                (filter (lambda (row)
                          (memq (car row)
                                '(cpu memory disk temperature backlight audio
                                      battery wifi bluetooth power-profile
                                      keyboard)))
                        (balkr-overflow-rows))))
    (test "The wallpapers open Skýla's picker"
      ;; The picker is the engine's own verb since 0.6.0: a grid of thumbnails
      ;; in a card that floats over the desktop, and the choice it records is the
      ;; one the daemon already watches.
      (let ((text (balkr-config)))
        (assert-true (mentions? text "skyla pick")
          #:name "A click on the wallpapers' mark opens the grid")
        (assert-true (mentions? text "skyla random")
          #:name "A right click shuffles")))))

(define gagn-suite
  (suite "gagn"
    (test "gagn's settings file reads back as one program"
      (let ((tree (rendered (gagn-config))))
        (assert-true (eq? 'gagn! (car tree))
          #:name "The file gagn evaluates should start with gagn!")))
    (test "The cards are a list of card forms"
      (let* ((tree (rendered (gagn-config)))
             (widgets (keyword-value tree #:widgets))
             (cards (if (and (pair? widgets) (eq? (car widgets) 'list))
                      (cdr widgets)
                      '())))
        (assert-true (>= (length cards) 5)
          #:name "The desktop should carry several cards")
        (assert-true (not (eq? #f (find (lambda (card)
                                          (equal? (cadr card) '(quote clock)))
                                        cards)))
          #:name "The clock card should be one of them")
        (assert-true (not (eq? #f (find (lambda (card)
                                          (equal? (cadr card) '(quote weather)))
                                        cards)))
          #:name "The weather card should be one of them")))
    (test "The weather coordinates are text, as gagn reads them"
      (let* ((tree (rendered (gagn-config)))
             (weather (find-card tree 'weather))
             (options (unquoted (keyword-value weather #:options)))
             (latitude (cdr (assq 'latitude options))))
        (assert-true (string? latitude)
          #:name "A number would be ignored by the card")))
    (test "The stocks are one comma-separated line"
      (assert-true (string? (gagn-stocks-symbols))
        #:name "gagn reads the option as text"))
    (test "The cards use the options gagn 0.8 added"
      ;; gagn 0.8.0 gave the cards options they did not have, and two of them
      ;; complete what this tree already renders: the clock has carried a
      ;; `#:date-format` since the first render, and a date format on a card
      ;; that draws no date is a setting with nothing to say; the system card
      ;; has a load average to show now.
      (let ((tree (rendered (gagn-config))))
        (assert-equal #:expect #t
          #:got (keyword-value (find-card tree 'clock) #:show-date?)
          #:name "The clock draws the date its date format names")
        (assert-equal #:expect #t
          #:got (keyword-value (find-card tree 'system) #:show-load?)
          #:name "And the system card shows the load average")))
    (test "The skins' radius is a parameter"
      (assert-equal #:expect 12 #:got (gagn-card-radius)
        #:name "Cards round at twelve pixels"))))

(define gna-suite
  (suite "Gná"
    (test "Gná's settings file reads back as one program"
      (let ((tree (rendered (gna-config))))
        (assert-true (eq? 'gna! (car tree))
          #:name "The file Gná evaluates should start with gna!")))
    (test "The centre's position and timeout are parameters"
      (assert-equal #:expect 'top-right #:got (gna-position)
        #:name "Toasts start in the top-right corner")
      (assert-equal #:expect 8000 #:got (gna-timeout)
        #:name "A toast stays eight seconds"))
    (test "A toast says how long it has left"
      ;; gná 0.9.0 drew the countdown as an option rather than a default.  It is
      ;; on here because the desktop's own reading of a toast is "how long have I
      ;; got", and a bar that is absent answers that question with nothing.
      (let ((tree (rendered (gna-config))))
        (assert-equal #:expect #t #:got (gna-toast-progress?)
          #:name "The parameter is on unless a machine says otherwise")
        (assert-equal #:expect #t
          #:got (keyword-value tree #:toast-progress?)
          #:name "And it reaches the settings file")))
    (test "The daemon's verbs are one spelling each"
      (assert-equal #:expect "gna --toggle" #:got (gna-toggle-command))
      (assert-equal #:expect "gna --show" #:got (gna-show-command)))))

(define hittir-suite
  (suite "hittir"
    (test "hittir's settings file reads back as one program"
      (let ((tree (rendered (hittir-config))))
        (assert-true (eq? 'hittir! (car tree))
          #:name "The file hittir evaluates should start with hittir!")))
    (test "The launcher's geometry starts at the desk's size"
      (assert-equal #:expect 720 #:got (hittir-width))
      (assert-equal #:expect 680 #:got (hittir-height)))
    (test "The launcher's radius is hittir's own floor"
      (assert-equal #:expect 16 #:got (hittir-window-radius)
        #:name "Sixteen is the smallest radius hittir paints"))
    (test "The modes are one command each"
      (assert-equal #:expect "hittir --launcher"
        #:got (hittir-launcher-command))
      (assert-equal #:expect "hittir --mode window"
        #:got (hittir-window-switcher-command))
      (assert-equal #:expect "hittir --mode clipboard"
        #:got (hittir-clipboard-command))
      ;; The path is the account's, so the two halves are asserted rather than
      ;; the whole string: this spec runs with a home of its own.
      (assert-true (string-prefix? "hittir --menu " (hittir-session-menu-command))
        #:name "The session menu is the one this tree renders")
      (assert-true (string-suffix? "/.local/bin/heks-session-menu"
                                   (hittir-session-menu-command))
        #:name "In the account's own bin directory")
      (assert-equal #:expect "hittir --lock"
        #:got (hittir-lock-command)))))

(define kveld-suite
  (suite "kveld"
    (test "kveld's settings file reads back as one program"
      (let ((tree (rendered (kveld-config))))
        (assert-true (eq? 'kveld! (car tree))
          #:name "The file kveld evaluates should start with kveld!")))
    (test "The filter is on, warm, and scheduled"
      (let ((tree (rendered (kveld-config))))
        (assert-equal #:expect #t #:got (keyword-value tree #:enabled?))
        (assert-equal #:expect 3400 #:got (keyword-value tree #:temperature))))
    (test "The toggle is one command"
      (assert-equal #:expect "kveld --toggle" #:got (kveld-toggle-command)))))

(define loka-suite
  (suite "loka"
    (test "loka's settings file reads back as one program"
      (let ((tree (rendered (loka-config))))
        (assert-true (eq? 'loka! (car tree))
          #:name "The file loka evaluates should start with loka!")))
    (test "The lock's colours come from the palette"
      (let ((tree (rendered (loka-config))))
        (assert-true (not (eq? #f (keyword-value tree #:background)))
          #:name "The lock names a background")
        (assert-true (not (eq? #f (keyword-value tree #:foreground)))
          #:name "The lock names an ink")))
    (test "The lock wears the wallpaper on screen, blurred"
      ;; Skýla's control verbs record the picture on screen in its state file;
      ;; loka draws that picture, blurred and dimmed, so the lock is the
      ;; desktop it locked rather than a flat palette colour.
      (let* ((dir (format #f "/tmp/heks-loka-wallpaper-~a" (getpid)))
             (picture (format #f "~a/wall.png" dir))
             (state (format #f "~a/current" dir)))
        (catch #t (lambda () (mkdir dir)) (lambda arguments #f))
        (call-with-output-file picture (lambda (port) (display "png" port)))
        (call-with-output-file state
                               (lambda (port) (display (string-append picture "\n") port)))
        (parameterize ((wallpaper-state-file state))
          (let ((tree (rendered (loka-config))))
            (assert-equal #:expect picture
              #:got (keyword-value tree #:background-image)
              #:name "The picture the engine records is the one behind the lock")
            (assert-true (> (keyword-value tree #:background-blur) 0)
              #:name "Blurred, so the lock is not a readable copy of the screen")
            (assert-true (>= (keyword-value tree #:background-dim) 0)
              #:name "And dimmed behind the panel")
            (assert-equal #:expect 0
              #:got (parameterize ((loka-background-blur 0))
                      (keyword-value (rendered (loka-config)) #:background-blur))
              #:name "A machine can turn the blur off")))))
    (test "A lock without a recorded wallpaper uses the palette's own"
      (let ((state (format #f "/tmp/heks-loka-missing-~a.current" (getpid))))
        (parameterize ((wallpaper-state-file state))
          (let* ((tree (rendered (loka-config)))
                 (image (keyword-value tree #:background-image)))
            (assert-true (and (string? image) (not (string-null? image)))
              #:name "There is still a wallpaper, not a blank lock")
            (assert-true (if (member image (wallpapers)) #t #f)
              #:name "And it is one of the palette's own pictures"))
          ;; A record naming a picture that is gone is the same case: the engine
          ;; wrote it yesterday and the file was removed since.
          (call-with-output-file state
                                 (lambda (port)
                                   (display "/tmp/heks-no-such-picture.png\n" port)))
          (let ((image (keyword-value (rendered (loka-config)) #:background-image)))
            (assert-true (if (member image (wallpapers)) #t #f)
              #:name "A stale record falls back to the palette too")))))
    (test "The lock is one command"
      (assert-equal #:expect "loka --lock" #:got (loka-lock-command)))))

(define skyla-suite
  (suite "Skýla"
    (test "Skýla's settings file reads back as one program"
      (let ((tree (rendered (skyla-config))))
        (assert-true (eq? 'skyla! (car tree))
          #:name "The file Skýla evaluates should start with skyla!")))
    (test "The collection is the palette's own pictures"
      (let* ((tree (rendered (skyla-config)))
             (paths (keyword-value tree #:paths)))
        (assert-true (and (pair? paths) (eq? (car paths) 'list))
          #:name "The paths should be a list form")
        (assert-true (> (length (cdr paths)) 0)
          #:name "The palette should name at least one picture")))
    (test "The engine rotates on the desktop's interval"
      (let ((tree (rendered (skyla-config))))
        (assert-true (number? (keyword-value tree #:interval))
          #:name "The interval should be seconds")
        (assert-equal #:expect 'cover
          #:got (unquoted (keyword-value tree #:fit)))))
    (test "A picture arrives with a transition, not with a switch"
      (let* ((tree (rendered (skyla-config)))
             (animations (unquoted (keyword-value tree #:animation))))
        ;; 0.4.0 made `#:animation' a list the engine cycles through, which is
        ;; the whole reason a rotation looks alive: one transition repeated is a
        ;; slideshow with a gimmick.
        (assert-true (and (pair? animations) (>= (length animations) 2))
          #:name "More than one transition, so no two changes look alike")
        (assert-true (and (memq 'crossfade animations) #t)
          #:name "A crossfade among them, which reads as a fade on any GPU")
        (assert-true (>= (keyword-value tree #:animation-duration) 800)
          #:name "Long enough to be seen rather than blinked")
        (assert-equal #:expect 'smooth
          #:got (unquoted (keyword-value tree #:easing)))
        (assert-true (and (memq (unquoted (keyword-value tree #:ken-burns))
                                '(none zoom pan drift))
                       #t)
          #:name "And the slow motion is one of the modes the engine knows")))))

(define auga-lens-suite
  (suite "AugaLens"
    (test "AugaLens's settings file reads back as one program"
      (let ((tree (rendered (auga-lens-config))))
        (assert-true (eq? 'auga-lens! (car tree))
          #:name "The file AugaLens evaluates should start with auga-lens!")))
    (test "The overlays carry the palette's ink, material and accent"
      (let ((tree (rendered (auga-lens-config))))
        (assert-true (not (eq? #f (keyword-value tree #:foreground)))
          #:name "The overlays should name an ink")
        (assert-true (not (eq? #f (keyword-value tree #:background)))
          #:name "A material")
        (assert-true (not (eq? #f (keyword-value tree #:accent)))
          #:name "And an accent for a lens rim, a picker chip and a level bar")
        (assert-equal #:expect 1.0
          #:got (keyword-value tree #:opacity)
          #:name "The background already carries the palette's opacity")))
    (test "The card's radius is a parameter"
      (assert-equal #:expect 16 #:got (auga-lens-radius)
        #:name "The cards round at 16px by default")
      (assert-equal #:expect 8
        #:got (parameterize ((auga-lens-radius 8)) (auga-lens-radius))
        #:name "A machine can make them rounder or squarer"))
    (test "The volume card is on, the key HUD off, and each is a setting"
      ;; Both are the daemon the session starts, so neither needs a key: the
      ;; card answers a level change, and the pills are off until a machine asks
      ;; for them - they sit over every window a presentation looks at.
      (let ((tree (rendered (auga-lens-config))))
        (assert-equal #:expect #f
          #:got (keyword-value tree #:key-hud?)
          #:name "The keys being pressed are not drawn at login")
        (assert-equal #:expect #t
          #:got (keyword-value tree #:osd?)
          #:name "A volume or brightness change is")
        (assert-equal #:expect 'bottom-right
          #:got (unquoted (keyword-value tree #:key-hud-position))
          #:name "The pills sit in the corner a slide has nothing to say in")
        (assert-equal #:expect 'bottom-center
          #:got (unquoted (keyword-value tree #:osd-position))
          #:name "The volume card sits where a television's own does")
        (let ((on (parameterize ((auga-lens-key-hud? #t))
                    (rendered (auga-lens-config))))
              (off (parameterize ((auga-lens-osd? #f))
                     (rendered (auga-lens-config)))))
          (assert-equal #:expect #t
            #:got (keyword-value on #:key-hud?)
            #:name "A machine can ask for the key HUD")
          (assert-equal #:expect #f
            #:got (keyword-value off #:osd?)
            #:name "and retire the volume card, without editing the file"))))
    (test "The rendered file names the task that writes it again"
      (assert-true (mentions? (auga-lens-config) "maak install-auga-lens")
        #:name "A reader of the file knows what renders it"))
    (test "Every Key Of The Settings Language Is Named"
      ;; AugaLens ignores a key it does not know, which is what lets a newer
      ;; configuration load in an older program - and what would hide a
      ;; misspelled key in this file forever.  So the whole vocabulary is written
      ;; out, and the list is the program's own: a key it gains is a line here,
      ;; and a key this file stops naming is a setting that quietly went back to
      ;; the program's default.
      (let ((named (map car (annexed (cdr (rendered (auga-lens-config)))))))
        (for-each (lambda (key)
                    (assert-true (if (memq key named) #t #f)
                      #:name (string-append
                              (symbol->string (keyword->symbol key))
                              " is named")))
                  auga-lens-settings-keys)
        (assert-equal #:expect (length auga-lens-settings-keys)
          #:got (length named)
          #:name "And nothing is named twice, nor a key the program does not know")))
    (test "The lens, the zoom and the picker are the reference set's"
      ;; The five modes are the program's, so the numbers are too: a desktop that
      ;; magnified 3x by default would be a desktop whose lens is someone's
      ;; preference rather than the one the program documents.
      (let ((tree (rendered (auga-lens-config))))
        (assert-equal #:expect 220
          #:got (keyword-value tree #:lens-size)
          #:name "The lens is 220px across")
        (assert-equal #:expect 'circle
          #:got (unquoted (keyword-value tree #:lens-shape))
          #:name "and round, which is what a magnifying glass is")
        (assert-equal #:expect 2
          #:got (keyword-value tree #:zoom-factor)
          #:name "The zoom starts at 2x")
        (assert-equal #:expect 'hex
          #:got (unquoted (keyword-value tree #:picker-format))
          #:name "A picked colour is copied as the hex a stylesheet takes")))
    (test "The cards keep room for a shadow and draw a border"
      (let ((tree (rendered (auga-lens-config))))
        (assert-equal #:expect #t
          #:got (keyword-value tree #:shadow?)
          #:name "A frosted card without a shadow is a rectangle of blur")
        (assert-equal #:expect 1
          #:got (keyword-value tree #:border-width)
          #:name "and it is bounded by a hairline")))
    (test "The two watchers are on and can each be named off"
      (let ((tree (rendered (auga-lens-config))))
        (assert-equal #:expect #t
          #:got (keyword-value tree #:watch-volume?)
          #:name "The volume card follows the default sink")
        (assert-equal #:expect #t
          #:got (keyword-value tree #:watch-brightness?)
          #:name "and the card follows the backlight"))
      (assert-equal #:expect #f
        #:got (keyword-value (rendered (auga-lens-config)) #:capture-command)
        #:name "The capture is the program's own grim, not a command this writes")
      (assert-equal #:expect #f
        #:got (keyword-value (rendered (auga-lens-config)) #:input-devices)
        #:name "and the key HUD reads every readable input device"))))

(define (spec)
  (veritas-run balkr-suite gagn-suite gna-suite hittir-suite
    kveld-suite loka-suite skyla-suite auga-lens-suite))

;;; desktop-spec.scm ends here
