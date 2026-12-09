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

;; A machine's own pictures are files on that machine, so the cases here write
;; them: a fresh directory per case, one file per picture, and the catalogue's
;; own answer kept as the expectation for when the directory is not there.

(define (fresh-picture-root)
  "Return a new empty directory to keep a case's pictures in."
  (mkdtemp "/tmp/heks-wallpaper-spec.XXXXXX"))

(define (write-picture! directory name)
  "Create the empty file @var{name} inside @var{directory}, parents and all."
  (ensure-directory-tree! directory)
  (call-with-output-file (format #f "~a/~a" directory name)
                         (lambda (port) (display "" port))))

(define (catalogue-paths . relatives)
  "Return the absolute catalogue path of each of @var{relatives}."
  (map (lambda (relative)
         (format #f "~a/~a" (wallpaper-catalog-dir) relative))
       relatives))

(define (kanagawa-catalogue)
  "Return the catalogue's set for kanagawa, written down by hand."
  (catalogue-paths "wallpapers/kanagawa.jpg"
                   "wallpapers/sss/inazuma.jpg"
                   "wallpapers/sss/ei-chiyo.jpg"
                   "wallpapers/sss/miyabi.jpeg"
                   "wallpapers/sss/0mar2ygf59je1.jpeg"
                   "wallpapers/sss/ofcoisp7abfe1.jpeg"))

(define (ef-bio-catalogue)
  "Return the catalogue's set for ef-bio, written down by hand."
  (catalogue-paths "wallpapers/sss/some-forest.jpg"
                   "wallpapers/sss/redwood-forest.jpg"
                   "wallpapers/sss/a_forest_with_moss_and_trees.jpg"
                   "wallpapers/sss/a_foggy_forest_with_trees_03.jpg"
                   "wallpapers/sss/PXL_20250326_164100026.jpg"
                   "wallpapers/sss/joshua.jpg"
                   "mavericks/Foggy Forest.jpg"
                   "mavericks/Forest in Mist.jpg"))

(define (own-pictures-suite)
  (suite "A machine's own pictures"
    (test "The Directory Is A Setting A Person Can Write Down"
      (assert-equal #:expect "~/Pictures/wallpapers"
        #:got (wallpaper-user-dir)
        #:name "The default keeps them where a person keeps their pictures"))
    (test "The Catalogue Answers When The Machine Has None"
      (parameterize ((wallpaper-user-dir "/nonexistent/heks-wallpaper-spec")
                     (heks-linux-palette 'kanagawa))
        (assert-equal #:expect (kanagawa-catalogue)
          #:got (wallpapers)
          #:name "kanagawa's catalogue set is unchanged")))
    (test "A Second Palette Is Unchanged Too"
      (parameterize ((wallpaper-user-dir "/nonexistent/heks-wallpaper-spec")
                     (heks-linux-palette 'ef-bio))
        (assert-equal #:expect (ef-bio-catalogue)
          #:got (wallpapers)
          #:name "ef-bio's catalogue set is unchanged")))
    (test "The Palette's Own Folder Wins"
      (let* ((root (fresh-picture-root))
             (picture (format #f "~a/kanagawa/a.png" root)))
        (write-picture! (format #f "~a/kanagawa" root) "a.png")
        (parameterize ((wallpaper-user-dir root)
                       (heks-linux-palette 'kanagawa))
          (assert-equal #:expect (list picture)
            #:got (wallpapers)
            #:name "One picture in the palette's folder is the whole set"))))
    (test "A Palette Folder Contributes Files Only"
      (let* ((root (fresh-picture-root))
             (palette-dir (format #f "~a/kanagawa" root)))
        (write-picture! palette-dir "a.png")
        (write-picture! palette-dir ".hidden.png")
        (write-picture! palette-dir "notes.txt")
        (write-picture! (format #f "~a/sub" palette-dir) "b.png")
        (parameterize ((wallpaper-user-dir root)
                       (heks-linux-palette 'kanagawa))
          (assert-equal #:expect (list (format #f "~a/a.png" palette-dir))
            #:got (wallpapers)
            #:name "A folder, a dotfile and a text file are not pictures"))))
    (test "The Plain Folder Answers When The Palette Has None"
      (let* ((root (fresh-picture-root))
             (picture (format #f "~a/mine.jpg" root)))
        (write-picture! root "mine.jpg")
        (parameterize ((wallpaper-user-dir root)
                       (heks-linux-palette 'kanagawa))
          (assert-equal #:expect (list picture)
            #:got (wallpapers)
            #:name "A folder with no palette subfolder is used as it is"))))
    (test "The Palette Folder Is Preferred When Both Exist"
      (let* ((root (fresh-picture-root))
             (picture (format #f "~a/rose-pine/a.webp" root)))
        (write-picture! root "mine.jpg")
        (write-picture! (format #f "~a/rose-pine" root) "a.webp")
        (parameterize ((wallpaper-user-dir root)
                       (heks-linux-palette 'rose-pine))
          (assert-equal #:expect (list picture)
            #:got (wallpapers)
            #:name "The palette's folder is the more specific answer"))))
    (test "An Empty Palette Folder Falls Through To The Plain Folder"
      (let* ((root (fresh-picture-root))
             (picture (format #f "~a/mine.jpg" root)))
        (ensure-directory-tree! (format #f "~a/kanagawa" root))
        (write-picture! root "mine.jpg")
        (parameterize ((wallpaper-user-dir root)
                       (heks-linux-palette 'kanagawa))
          (assert-equal #:expect (list picture)
            #:got (wallpapers)
            #:name "An empty palette folder is no answer"))))
    (test "An Empty Palette Folder Falls Through To The Catalogue"
      (let ((root (fresh-picture-root)))
        (ensure-directory-tree! (format #f "~a/kanagawa" root))
        (parameterize ((wallpaper-user-dir root)
                       (heks-linux-palette 'kanagawa))
          (assert-equal #:expect (kanagawa-catalogue)
            #:got (wallpapers)
            #:name "With nothing beside it, the catalogue answers"))))
    (test "A Configured Path Expands Its Tilde"
      (let* ((home (fresh-picture-root))
             (picture (format #f "~a/pics/rose-pine/a.jpg" home))
             (previous (getenv "HOME")))
        (write-picture! (format #f "~a/pics/rose-pine" home) "a.jpg")
        (dynamic-wind
          (lambda () (setenv "HOME" home))
          (lambda ()
            (parameterize ((wallpaper-user-dir "~/pics")
                           (heks-linux-palette 'rose-pine))
              (assert-equal #:expect (list picture)
                #:got (wallpapers)
                #:name "The picture is found under the home directory")))
          (lambda () (if previous (setenv "HOME" previous) (unsetenv "HOME"))))))))

(define (spec)
  (veritas-run
    (interval-suite)
    (fit-suite)
    (skyla-form-suite)
    (front-end-suite)
    (catalogue-suite)
    (own-pictures-suite)))
