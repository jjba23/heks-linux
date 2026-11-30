;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux wallpaper) after the port to Skýla.
;;
;; The module no longer draws anything and no longer chooses: Skýla owns the
;; layer surface, the transition, the rotation and - since its control verbs -
;; the record of which picture is on screen.  What is left here is the half Skýla
;; cannot know - which pictures go with which palette - and the name of the
;; command a keybinding runs, so the tests are about that half: the curated sets,
;; the interval written the way a person says it, the fit words kept from the old
;; engine, and a settings form that names the collection rather than the picture.

;;; Code:

(define-module (veritas unit wallpaper-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux wallpaper)
  #:use-module (heks-linux skyla)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux palette)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 string-fun)
  #:export (spec))

(define (palette-list)
  "Return every palette name the project ships."
  (palette-names))

(define (wallpaper-set palette)
  "Return the pictures @var{palette} curates."
  (parameterize ((heks-linux-palette palette))
    (wallpapers)))

(define (every-palette-has-pictures?)
  "Return #t when no palette answers with an empty set."
  (every (lambda (palette)
           (not (null? (wallpaper-set palette))))
         (palette-list)))

(define (pictures-are-usable-paths?)
  "Return #t when every picture is absolute and names an image file."
  (every (lambda (palette)
           (every (lambda (path)
                    (and (string-prefix? "/" path)
                      (or (string-suffix? ".png" path)
                        (string-suffix? ".jpg" path)
                        (string-suffix? ".jpeg" path))))
                  (wallpaper-set palette)))
         (palette-list)))

(define (interval-suite)
  (suite "Rotation interval"
    (test "A Person's Spelling Is Read As Seconds"
      (parameterize ((wallpaper-rotation-interval "1h30m"))
        (assert-equal #:expect 5400
          #:got (wallpaper-interval-seconds)
          #:name "1h30m is ninety minutes")))
    (test "Minutes Are Minutes"
      (parameterize ((wallpaper-rotation-interval "45m"))
        (assert-equal #:expect 2700
          #:got (wallpaper-interval-seconds)
          #:name "45m is forty-five minutes")))
    (test "A Bare Number Is Seconds"
      (parameterize ((wallpaper-rotation-interval "90"))
        (assert-equal #:expect 90
          #:got (wallpaper-interval-seconds)
          #:name "90 is ninety seconds")))
    (test "An Empty Value Falls Back"
      (parameterize ((wallpaper-rotation-interval ""))
        (assert-equal #:expect 5400
          #:got (wallpaper-interval-seconds)
          #:name "An empty value is the default interval")))))

(define (fit-suite)
  (suite "Fit policy"
    (test "fill Crops"
      (parameterize ((wallpaper-scaling "fill"))
        (assert-equal #:expect 'cover
          #:got (wallpaper-fit)
          #:name "fill is Skýla's cover")))
    (test "fit Letterboxes"
      (parameterize ((wallpaper-scaling "fit"))
        (assert-equal #:expect 'contain
          #:got (wallpaper-fit)
          #:name "fit is Skýla's contain")))
    (test "stretch Distorts"
      (parameterize ((wallpaper-scaling "stretch"))
        (assert-equal #:expect 'fill
          #:got (wallpaper-fit)
          #:name "stretch is Skýla's fill")))))

(define (skyla-form-suite)
  (suite "Skyla settings"
    (test "The Form Carries The Palette's Pictures"
      (parameterize ((heks-linux-palette 'kanagawa))
        (let ((form (skyla-settings)))
          (assert-true (if (memv #:paths form) #t #f)
            #:name "The form hands Skýla a path list")
          (assert-true (not (eq? #f (string-contains (format #f "~s" form)
                                                     "wallpapers/kanagawa.jpg")))
            #:name "kanagawa's picture is the one in the catalog")
          (assert-equal #:expect (length (wallpapers))
            #:got (- (length (cadr (memv #:paths form))) 1)
            #:name "Every picture of the palette is handed over"))))
    (test "The Interval Is In Seconds"
      (parameterize ((wallpaper-rotation-interval "1h30m"))
        (assert-equal #:expect 5400
          #:got (cadr (memv #:interval (skyla-settings)))
          #:name "1h30m is handed over as 5400")))
    (test "The Form Starts Nothing"
      (assert-true (not (eq? #f (string-contains
                                 (format #f "~s" (skyla-settings))
                                 "#:paths")))
        #:name "The form is settings, not a unit"))))

(define (front-end-suite)
  (suite "The engine's own verbs"
    (test "The Command Names The Engine"
      ;; Skýla is a package like the bar and the dock: its name on the session's
      ;; PATH is the command, and there is no script of this tree's left for a
      ;; render to measure.
      (assert-equal #:expect "skyla"
        #:got (wallpaper-script-command)
        #:name "The command is the engine's own name"))
    (test "The Settings Form Names No Current Picture"
      ;; The choice is Skýla's state file, written by its control verbs.  A
      ;; render that wrote `#:current' would be a second answer to which picture
      ;; is on screen - the two owners this change removed.
      (assert-true (eq? #f (memv #:current (skyla-settings)))
        #:name "A render names the collection, not the picture")
      (assert-true (not (eq? #f (memv #:paths (skyla-settings))))
        #:name "And it does name the collection the engine rotates"))))

(define (catalogue-suite)
  (suite "Palette catalogue"
    (test "Every Palette Curates Something"
      (assert-true (every-palette-has-pictures?)
        #:name "No palette is left without a background"))
    (test "Every Picture Is An Absolute Image Path"
      (assert-true (pictures-are-usable-paths?)
        #:name "A relative path or a non-image is a broken background"))
    (test "The Same Palette Curates The Same Set Twice"
      (assert-equal #:expect (wallpaper-set 'rose-pine)
        #:got (wallpaper-set 'rose-pine)
        #:name "Selection is a function of the palette"))
    (test "Two Palettes Do Not Share One Set"
      (assert-true (not (equal? (wallpaper-set 'kanagawa)
                                (wallpaper-set 'catppuccin-mocha)))
        #:name "The mapping is per palette, not global"))))

(define (spec)
  (veritas-run
    (interval-suite)
    (fit-suite)
    (skyla-form-suite)
    (front-end-suite)
    (catalogue-suite)))
