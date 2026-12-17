;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The palette's wallpaper set, and the interval Skýla rotates it on.
;;
;; The background is Skýla's: the engine draws one layer surface per monitor,
;; transitions between pictures, rotates the collection on its own interval and
;; - since its control verbs - is the one program that knows which picture is on
;; screen.  That last part used to be this tree's: a front end called
;; `heks-wallpaper' picked a picture, recorded it and re-rendered Skýla's settings
;; for it, because the engine had no way to be told.
;;
;; What is left here is the half Skýla cannot know: which pictures go with which
;; palette.  Every palette curates a handful of images, and that mapping is this
;; project's taste, not the engine's.  So the module owns the set, the interval as
;; it is written down, and the fit policy - and the commands a keybinding runs are
;; Skýla's own (`skyla next', `skyla random', `skyla set PATH'), which record the
;; choice in the engine's state file.
;;
;;; Code:

(define-module (heks-linux wallpaper)
  #:declarative? #t
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux services)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (wallpapers wallpaper-current
                       wallpaper-state-file
                       wallpaper-catalog-dir
                       wallpaper-user-dir
                       wallpaper-scaling
                       wallpaper-rotation-interval
                       wallpaper-interval-seconds
                       wallpaper-fit
                       wallpaper-script-command
                       install-wallpaper-config))

(define s
  (scriba-auto-logger))

;; --- Base Paths & Configuration Defaults ---

(define %home-dir
  (or (getenv "HOME") "/tmp"))

;; The home of the wallpaper collection.  ~maak install-wallpaper-files clones
;; it, and %wallpaper-catalog-dir is what the gallery browses.
(define wallpaper-catalog-dir
  (make-parameter (string-append %home-dir "/.config/digital-art-dreams")))

;; The pictures this machine keeps itself, one folder per palette.
;;
;; A machine's own pictures are files on that machine - a photograph taken
;; yesterday, a drawing, a scan - and their names are not knowable here.  A tree
;; that names each file in a catalogue cannot be the place a person keeps them,
;; so this is the directory the palette's pictures are read from: the folder
;; named after the palette, then the directory itself, and only when both are
;; empty the catalogue.  It is a string like every setting here, so a machine
;; writes its own in a settings file; @code{~} expands as a person expects.
(define wallpaper-user-dir
  (make-parameter "~/Pictures/wallpapers"))

;; Where the front end this tree used to install lived: ~/.local/bin is on the
;; session's PATH, so that is where the install looks for what an upgrade left.
(define (wallpaper-retired-front-end-dir)
  "Return the directory the retired front end was installed into."
  (string-append %home-dir "/.local/bin"))

;; How the image meets the screen: @code{fill} crops, @code{fit} letterboxes and
;; @code{stretch} distorts.  The words are the previous engine's, because a
;; machine's override should not have to learn a new vocabulary to mean the same
;; thing; @code{wallpaper-fit} translates them into Skýla's own policy.
(define wallpaper-scaling
  (make-parameter "fill"))

;; How often the wallpaper changes: ninety minutes, counted by the shell.
;;
;; It is written the way a person says it and converted to the seconds Skýla
;; takes by @code{wallpaper-interval-seconds}.  The interval is the same one the
;; systemd timer used to carry; what changed is who counts it - an engine that is
;; already running, rather than a unit that had to be taught the number.
(define wallpaper-rotation-interval
  (make-parameter "1h30m"))

;; --- Wallpaper Engine: palette selection ---

;; The extensions a file has to wear to be a picture: what the engine decodes.
(define %picture-extensions '(".png" ".jpg" ".jpeg" ".webp" ".gif"))

(define (wallpaper-home-path path)
  "Return @var{path} with a leading @file{~/} expanded to the home directory.

A setting is written the way a person writes a path, and neither @code{scandir}
nor the shell expands a tilde for them, so a literal @file{~/Pictures} would be
a folder called @code{~} beside the directory the render ran in."
  (if (and (string? path) (string-prefix? "~/" path))
    (format #f "~a/~a" (or (getenv "HOME") "/tmp") (substring path 2))
    path))

(define (wallpaper-pictures-in dir)
  "Return the pictures @var{dir} holds, as absolute paths sorted by name.

Only regular files with a picture extension count: a folder beside them is
somebody's own organisation and a dotfile is not offered, so the set is the
files a person put there and nothing else.  A directory that is not there - the
usual case - is no pictures rather than a warning."
  (let ((names (or (scandir dir
                            (lambda (name)
                              (and (not (string-prefix? "." name))
                                (any (lambda (extension)
                                       (string-suffix? extension
                                                       (string-downcase name)))
                                     %picture-extensions)))
                            string<?)
                 '())))
    (filter (lambda (path)
              (catch #t
                     (lambda () (eq? 'regular (stat:type (stat path))))
                     (lambda _ #f)))
            (map (lambda (name) (format #f "~a/~a" dir name)) names))))

(define (wallpaper-user-pictures)
  "Return this machine's own pictures for the running palette, or the empty list.

The palette's folder is the specific answer and the directory itself the general
one; the first that holds a picture wins, and no picture at all is not an error,
because a machine that keeps none of its own is the usual machine."
  (let* ((root (wallpaper-home-path (wallpaper-user-dir)))
         (palette-pictures
          (wallpaper-pictures-in
           (format #f "~a/~a" root (heks-linux-palette)))))
    (if (pair? palette-pictures)
      palette-pictures
      (wallpaper-pictures-in root))))

(define (catalogue-wallpapers)
  "Return the catalogue's pictures for the running palette."
  (let* ((base-path (wallpaper-catalog-dir))
         (build-paths (lambda (loc files)
                        (map (lambda (f)
                               (format #f "~a/~a/~a" base-path loc f)) files)))
         ;; A palette's pictures may live in more than one catalogue
         ;; directory; a group is `(DIR FILE ...)`, and the set is every
         ;; group's files as absolute paths.
         (build-set (lambda (groups)
                      (append-map (lambda (group)
                                    (build-paths (car group) (cdr group)))
                                  groups)))
         (palette (heks-linux-palette)))
    ;; `case' and not `(ice-9 match)': at -W3 the compiler reads match's own
    ;; expansion as an unused variable, and this tree compiles without warnings.
    (case palette
      [(ef-melissa-light ef-cyprus ef-day ef-kassio everforest-light gruvbox-light)
       (build-set '(("wallpapers/sss"
                     "joshua.jpg" "PXL_20250326_193029385.MP.jpg"
                     "a_forest_with_moss_and_trees.jpg")
                    ("wallpapers" "bergen-1.jpg" "bergen-2.jpg")
                    ("mavericks" "Foggy Forest.jpg" "Forest in Mist.jpg"
                     "Grass Blades.jpg")))]

      [(ef-dream) (build-set
                   '(("wallpapers/sss"
                      "paisaje-de-la-luna-en-el-anime.jpg" "1362745.png"
                      "inazuma.jpg" "diluc-tree.jpg" "tempel-pink-sun.jpg"
                      "ei-chiyo.jpg" "miyabi.jpeg" "0mar2ygf59je1.jpeg"
                      "c3j74b2jezwd1.jpeg" "a8jxcwl2gjfe1.png")))]

      [(heavy-metal) (build-set
                      '(("wallpapers/sss"
                         "heavy-wall3.jpg" "heavy-wall2.jpg" "heavy-wall.jpg"
                         "tempel-red-sun.jpg" "a_foggy_forest_with_trees_03.jpg")
                        ("wallpapers/sss/dracula" "Ghost.png" "Tree.png")))]

      [(solarized-light doom-molokai)
       (build-set '(("wallpapers" "wild-hunt.jpg" "bergen-1.jpg")
                    ("wallpapers/sss" "solarized-light.jpg" "joshua.jpg"
                     "ofcoisp7abfe1.jpeg")))]

      [(ef-autumn) (build-set
                    '(("wallpapers/sss"
                       "0mar2ygf59je1.jpeg" "ofcoisp7abfe1.jpeg"
                       "modo-vida-1.png" "modo-vida-3.png"
                       "c3j74b2jezwd1.jpeg" "a8jxcwl2gjfe1.png")))]

      [(ef-bio everforest-dark gruvbox-dark doom-tomorrow-night nord)
       (build-set '(("wallpapers/sss"
                     "some-forest.jpg" "redwood-forest.jpg"
                     "a_forest_with_moss_and_trees.jpg"
                     "a_foggy_forest_with_trees_03.jpg"
                     "PXL_20250326_164100026.jpg" "joshua.jpg")
                    ("mavericks" "Foggy Forest.jpg" "Forest in Mist.jpg")))]

      [(dracula) (build-set
                  '(("wallpapers/sss"
                     "paisaje-de-la-luna-en-el-anime.jpg" "tempel-pink-sun.jpg"
                     "1362745.png" "inazuma.jpg")
                    ("wallpapers/sss/dracula"
                     "Dracula.png" "Kraken.png" "dracula-soft-waves-44475a.png"
                     "Ghost.png" "Tree.png")))]

      [(catppuccin-latte) (build-set
                           '(("wallpapers/catppuccin" "bergen-1.png" "bergen-2.png")
                             ("wallpapers" "bergen-1.jpg" "bergen-2.jpg")
                             ("mavericks" "Blue Pond.jpg" "Sky.jpg")))]

      [(modus-vivendi modus-vivendi-tinted modus-vivendi-deuteranopia
                      modus-vivendi-tritanopia kaolin-dark solarized-dark)
       (build-set '(("wallpapers/sss"
                     "space/heic2002a.jpg" "space/heic2007a.jpg"
                     "space/potw2006a.jpg" "1362745.png"
                     "paisaje-de-la-luna-en-el-anime.jpg")
                    ("wallpapers/space" "1.jpg" "2.jpg" "3.jpg" "4.jpg" "5.jpg")))]

      [(modus-operandi modus-operandi-deuteranopia modus-operandi-tritanopia
                       doom-one-light rose-pine-dawn)
       (build-set '(("wallpapers" "bergen-1.jpg" "bergen-2.jpg")
                    ("mavericks" "Blue Pond.jpg" "Mt. Fuji.jpg" "Lake.jpg"
                     "Sky.jpg")))]
      ;; `modus-operandi-tinted` is deliberately absent from the generic
      ;; `modus-operandi` family above so it reaches the system wallpaper set.
      [(modus-operandi-tinted)
       (build-set
        '(("wallpapers/mac"
           "10-5-6k.jpg" "10-5-Server-6k.jpg" "10-6-6k.jpg"
           "10-6-Server-6k.jpg" "10-10-6k.jpg" "10-11-6k.jpg"
           "10-13-6k.jpg" "10-14-Day-6k.jpg" "10-15-Day-6k.jpg"
           "12-Monterey-Light.jpg")))]
      [(ayu-dark ayu-mirage)
       (build-set '(("wallpapers/space" "1.jpg" "2.jpg" "3.jpg" "4.jpg" "5.jpg")
                    ("wallpapers/sss/space" "heic2002a.jpg" "heic2007a.jpg"
                     "potw2006a.jpg")))]
      [(ayu-light)
       (build-set
        '(("wallpapers/mac"
           "10-10-6k.jpg" "10-14-Day-6k.jpg" "15-Sequoia-Sunrise.png"
           "10-5-6k.jpg" "10-13-6k.jpg" "12-Monterey-Light.jpg")))]
      ;; Golden Gate wears the system artwork: the day set for the light
      ;; palette, the night set for the dark one.
      [(golden-gate-light)
       (build-set
        '(("wallpapers/mac"
           "10-14-Day-6k.jpg" "10-15-Day-6k.jpg" "11-Big-Sur-Day-6k.jpg"
           "12-Monterey-Light.jpg" "15-Sequoia-Sunrise.png"
           "10-5-6k.jpg" "10-6-6k.jpg")))]
      [(golden-gate-dark)
       (build-set
        '(("wallpapers/mac"
           "10-14-Night-6k.jpg" "10-15-Night-6k.jpg" "11-Big-Sur-Night-6k.jpg"
           "12-Monterey-Dark.jpg" "10-13-6k.jpg")))]
      ;; The pink sun and the paper lanterns: Monokai's accent is the one warm
      ;; colour on a charcoal ground, which is what these photographs are.
      [(monokai)
       (build-set
        '(("wallpapers/sss" "tempel-pink-sun.jpg" "ei-chiyo.jpg" "miyabi.jpeg")
          ("wallpapers" "kanagawa.jpg")))]

      [(kanagawa)
       (build-set
        '(("wallpapers" "kanagawa.jpg")
          ("wallpapers/sss" "inazuma.jpg" "ei-chiyo.jpg" "miyabi.jpeg"
           "0mar2ygf59je1.jpeg" "ofcoisp7abfe1.jpeg")))]

      [(catppuccin-mocha catppuccin-frappe catppuccin-macchiato doom-one tokyo-night)
       (build-set
        '(("wallpapers/catppuccin"
           "raiden.png" "varesa-tribe-reputation.png" "moonlight-shadow.png"
           "bergen-1.png" "bergen-2.png")
          ("wallpapers/sss" "1362745.png" "inazuma.jpg")))]

      [(rose-pine rose-pine-moon)
       (build-set
        '(("wallpapers/sss"
           "paisaje-de-la-luna-en-el-anime.jpg" "tempel-pink-sun.jpg"
           "ei-chiyo.jpg" "miyabi.jpeg" "0mar2ygf59je1.jpeg"
           "c3j74b2jezwd1.jpeg")))]

      ;; Luna's green hill, as close as the catalogue comes: a green hillside
      ;; under fog and a mossy woodland, for a desktop that put a photograph of
      ;; a hill behind every window.
      [(windows-xp)
       (build-set
        '(("wallpapers/sss"
           "PXL_20250326_164100026.jpg" "a_forest_with_moss_and_trees.jpg")
          ("mavericks" "Grass Blades.jpg" "Foggy Forest.jpg"
           "Forest in Mist.jpg" "Rolling Waves.jpg")
          ("wallpapers" "bergen-1.jpg" "bergen-2.jpg")))]

      [else (raise-exception
             (make-exception-with-message
              (format #f "unknown palette selected: ~a, so there is no wallpaper set"
                      palette)))])))

(define (wallpapers)
  "Return active wallpaper absolute file paths based on the running theme palette.

This machine's own pictures come first - @code{wallpaper-user-dir}, in the
folder named after the palette, then the directory itself - and when it keeps
none, the catalogue's curated set, which is the answer this tree gave before the
setting existed."
  (let ((own-pictures (wallpaper-user-pictures)))
    (if (pair? own-pictures)
      own-pictures
      (catalogue-wallpapers))))

;; ===========================================
;; The picture on screen
;; ===========================================

;; Skýla's control verbs write the picture they drew to
;; `$XDG_STATE_HOME/skyla/current`, and that is the one record of what is on
;; screen.  A surface that wants the same picture behind itself - the lock screen
;; - reads this file rather than choosing again: the engine owns the answer, and
;; a second chooser would draw a different picture from the one just locked.
;;
;; A parameter holding `#f` computes the path from the environment at call time,
;; so a render on the account's machine reads that account's state and an image
;; render reads the image home's: `install-image-home!' binds it beside
;; `wallpaper-catalog-dir' for the same reason.
(define wallpaper-state-file
  (make-parameter #f))

(define (wallpaper-state-path)
  "Return the file Skýla records the picture on screen in.

@env{XDG_STATE_HOME} is honoured, with the documented @file{~/.local/state}
fallback, which is where the engine writes it."
  (or (wallpaper-state-file)
    (let* ((state (getenv "XDG_STATE_HOME"))
           (base (if (and state (not (string-null? state)))
                   state
                   (format #f "~a/.local/state" (or (getenv "HOME") "/tmp")))))
      (format #f "~a/skyla/current" base))))

(define (wallpaper-recorded-picture)
  "Return the picture the state file records, or @code{#f} when it names none.

A record naming a file that is gone or is not a picture is no record: the engine
wrote it yesterday and somebody removed the file since.  A video is not a
picture and is passed over - see @code{wallpaper-current}."
  (let ((path (wallpaper-state-path)))
    (and (file-exists? path)
      (let ((recorded (string-trim-both
                       (call-with-input-file path
                                             (lambda (port)
                                               (or (read-line port) ""))))))
        (and (not (string-null? recorded))
          (any (lambda (extension)
                 (string-suffix? extension (string-downcase recorded)))
               %picture-extensions)
          (catch #t
                 (lambda ()
                   (and (eq? 'regular (stat:type (stat recorded))) recorded))
                 (lambda arguments #f)))))))

(define (wallpaper-current)
  "Return the picture on screen, or the palette's own first when none is recorded.

The record is Skýla's state file; the fallback is the first picture of the
palette's set, so a lock screen on a machine whose engine has not run yet - the
image, a first login - still wears a picture that matches the colours.

@example
(wallpaper-current)
@result{} \"/home/me/.config/digital-art-dreams/wallpapers/sss/1362745.png\"
@end example"
  ;; shortcut: a video wallpaper is not in %picture-extensions and the palette's
  ;; picture stands in behind the lock; revisit if loka's background-video is to
  ;; follow Skýla's video rotations.
  (or (wallpaper-recorded-picture)
    (let ((pictures (wallpapers)))
      (and (pair? pictures) (car pictures)))))

;; --- The engine Skýla owns ---
;;
;; The background is drawn and chosen by Skýla: one layer surface per monitor,
;; the transition and the rotation are its own, and its control verbs write the
;; one record of what is on screen.  This module names the program those keys
;; run and nothing else - a keybinding, a bar button and the picker all ask the
;; engine, so one program owns the answer.

(define (wallpaper-script-command)
  "Return the command a keybinding, a bar button or a session startup runs.

It is Skýla's own name, not a path: the engine is a package like every other
program on the desktop, so the session's @env{PATH} finds it, and there is no
longer a script of this tree's for a render to measure."
  "skyla")

(define (wallpaper-interval-seconds)
  "Return @code{wallpaper-rotation-interval} in seconds, as Skýla counts time.

The parameter is written the way a person says it - @code{\"1h30m\"} - and Skýla
takes an integer.  A bare number is read as seconds, so a machine that always
wanted the simple thing can write one."
  (let* ((text (format #f "~a" (wallpaper-rotation-interval)))
         (pattern (make-regexp "([0-9]+)([hms]?)")))
    (if (string->number text)
      (string->number text)
      (let loop ((index 0)
                 (total 0))
        (let ((match (regexp-exec pattern text index)))
          (if match
            (let ((amount (string->number (match:substring match 1)))
                  (unit (match:substring match 2)))
              (loop (match:end match 0)
                    (+ total
                       (* amount
                          (cond
                            [(string=? unit "h") 3600]
                            [(string=? unit "m") 60]
                            [else 1])))))
            (if (zero? total) 5400 total)))))))

(define (wallpaper-fit)
  "Return Skýla's fit policy matching @code{wallpaper-scaling}.

The parameter keeps the words the previous engine used, because a machine's
override should not have to learn a new vocabulary to mean the same thing:
@code{fill} crops, @code{fit} letterboxes and @code{stretch} distorts."
  (cond
    [(string=? (format #f "~a" (wallpaper-scaling)) "fit") 'contain]
    [(string=? (format #f "~a" (wallpaper-scaling)) "stretch") 'fill]
    [else 'cover]))

;; What an earlier version of this module installed, and what an install now
;; removes: the front end's launcher, the candidate list it read, and the units
;; of the engine that came before Skýla.  None of them is written any more - a
;; second program deciding what the background is would be the two owners this
;; change removed.
(define wallpaper-retired-front-end
  "heks-wallpaper")

;; Where those units lived: the state directory of the engine they belonged to.
(define (wallpaper-retired-state-dir)
  "Return the directory the retired engine kept its units in."
  (format #f "~a/heks-linux"
          (let ((xdg (getenv "XDG_STATE_HOME")))
            (if (and xdg (not (string=? xdg "")))
              xdg
              (format #f "~a/.local/state" %home-dir)))))

(define (install-wallpaper-config)
  "Retire the programs this tree used to install for the background.

Nothing is written any more: the collection belongs to the palette, the choice
belongs to Skýla and its control verbs, and there is no script of this tree's for
a render to measure.  A machine that upgraded from a version which installed one
keeps it otherwise, and a stale @command{heks-wallpaper} would be a second
program deciding what the background is - the two owners this change removed.

Two generations are retired:

@itemize
@item the engine before Skýla - a systemd timer around a script that started
  @command{swaybg}.  Its units are disabled and removed rather than left to fire
  a script this configuration no longer writes: a machine that still had the
  timer would change its wallpaper twice.
@item this tree's own front end, @file{heks-wallpaper}, and the candidate list
  beside it.  Skýla answers @code{next}, @code{random} and @code{set PATH}
  itself now.
@end itemize

Disabling is the systemd half, and only systemd has it: under runit the units
never existed, and asking systemctl there aborted the install.  What both do is
remove the files."
  (log-info s "Retiring the wallpaper programs this tree used to install")
  (unless (dry-run?)
    (let ((timer (format #f "~a/heks-wallpaper.timer"
                         (wallpaper-retired-state-dir))))
      (when (file-exists? timer)
        (when (eq? (user-service-manager) 'user-manager)
          (catch #t
                 (lambda ()
                   (system* "systemctl" "--user" "disable" "--now"
                            "heks-wallpaper.timer"))
                 (lambda _
                   (log-info s "Could not disable the retired wallpaper timer"))))
        (delete-file timer)))
    (for-each (lambda (stale)
                (when (file-exists? stale)
                  (delete-file stale)
                  (log-info s "Removed the retired wallpaper file: ~a" stale)))
              (list (format #f "~a/heks-wallpaper.service"
                            (wallpaper-retired-state-dir))
                    (format #f "~a/heks-wallpaper.timer"
                            (wallpaper-retired-state-dir))
                    (format #f "~a/~a.list" (wallpaper-retired-front-end-dir)
                            wallpaper-retired-front-end)
                    (format #f "~a/~a" (wallpaper-retired-front-end-dir)
                            wallpaper-retired-front-end))))
  (log-success s "The wallpaper is Skýla's: no front end of this tree's is left"))

;;; wallpaper.scm ends here
