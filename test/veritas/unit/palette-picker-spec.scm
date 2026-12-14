;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux palette-picker), the program that switches the
;; desktop's palette.
;;
;; It was a rendered Bash script whose table, stages and refusals were one string,
;; and the cases read that string back.  The parts are functions now - a row, the
;; four colours of a swatch, the two forms a switch writes into the override file,
;; the stage it reports - so a case asks them directly, and the runs are kept for
;; what a function cannot answer: which programs a switch starts, that a machine's
;; own settings survive it, and that a name nobody recognises writes nothing.
;;
;; Two callers, one program: hittir asks with @env{WHELK_RETV}, Rofi with
;; @env{ROFI_RETV}, and both get the same rows and the same switch.

;;; Code:

(define-module (veritas unit palette-picker-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (script)
  "Return the generated picker launcher."
  (make-theme-picker-script))

(define (launcher-mentions? fragment)
  (and (string-contains (script) fragment) #t))

(define entry-suite
  (suite "The palette picker"
    (test "It is a program a caller can run"
      (assert-true (launcher-mentions? "#!/usr/bin/env bash")
        #:name "The picker is a launcher, so it can be executable")
      (assert-true (launcher-mentions? "heks-linux palette-picker")
        #:name "And it runs this module")
      (assert-true (launcher-mentions? "theme-menu-main (command-line)")
        #:name "And the entry point is the procedure the module defines")
      (assert-equal #:expect
        (format #f "hittir --menu ~a/~a"
                (theme-picker-dir)
                (theme-picker-filename))
        #:got (palette-picker-command)
        #:name
        "The bar should open the picker through hittir's menu protocol"))

    (test "It is reached the way the menus reach it"
      (assert-equal #:expect "heks-theme-menu"
        #:got (theme-picker-filename)
        #:name
        "The installed name is the one the menu runs"))

    (test "A Row Is A Palette, Its Label And Its Picture"
      ;; The picture is a file the cache holds, and the case puts one there: a
      ;; case that read the machine's own cache passed on a warm machine and
      ;; failed on a cold one, which is a fact about the tester and not about the
      ;; row.  `maak ci' runs the suite with a cache of its own, so it was always
      ;; the cold machine.
      (let* ((machine (test-machine "palette-rows"))
             (dir (machine-root machine))
             (swatch (palette-swatch-path "nord" #:dir dir)))
        (call-with-output-file swatch (lambda (port) (display "png" port)))
        (let ((row (find (lambda (candidate)
                           (string=? "nord" (first candidate)))
                         (theme-menu-rows #:current 'nord #:dir dir))))
          (assert-equal #:expect "nord  (current)"
            #:got (second row)
            #:name "The palette the desktop wears says so")
          (assert-equal #:expect swatch
            #:got (third row)
            #:name "The row's icon is the cached swatch"))
        (assert-equal #:expect "preferences-desktop-theme"
          #:got (third (find (lambda (candidate)
                               (string=? "heavy-metal" (first candidate)))
                             (theme-menu-rows #:dir dir)))
          #:name "A palette with no swatch of its own gets the theme icon")
        (assert-equal #:expect "heavy-metal  (current)"
          #:got (second (find (lambda (candidate)
                                (string=? "heavy-metal" (first candidate)))
                              (theme-menu-rows #:current 'heavy-metal
                                               #:dir dir)))
          #:name "And the label follows the palette in use"))
      (assert-equal #:expect
        (format #f "nord~adisplay~anord  (current)~aicon~a/tmp/nord.png"
                (integer->char 0) (integer->char 31)
                (integer->char 0) (integer->char 31))
        #:got (theme-menu-line '("nord" "nord  (current)" "/tmp/nord.png"))
        #:name "The row is what hittir and Rofi read"))

    (test "A Swatch Is Painted From The Palette's Own Colours"
      (let ((argv (palette-swatch-argv 'heavy-metal)))
        (for-each (lambda (colour)
                    (assert-true (and (find (lambda (word)
                                              (string-contains word colour))
                                            argv)
                                   #t)
                      #:name (format #f "The swatch uses ~a" colour)))
                  (palette-swatch-colors 'heavy-metal))
        (assert-equal #:expect
          (format #f "~a/heavy-metal.png" (theme-swatch-dir))
          #:got (last argv)
          #:name "And it is cached under the palette's own name")))

    (test "A palette's Emacs theme is the registry's, not its name"
      ;; Several palettes wear a theme called something else, and the switch has
      ;; to write the one the bridge can load.
      (assert-equal #:expect "ef-tritanopia-dark"
        #:got (palette-emacs-theme-name 'heavy-metal)
        #:name "heavy-metal wears ef-tritanopia-dark"))

    (test "The switch writes two forms, and touches nothing else"
      (let ((written (theme-setting-lines
                      (list "(heks-linux-font \"Inter\")"
                            "  (heks-linux-palette 'nord)"
                            "(heks-linux-palette-extra)")
                      "heks-linux-palette"
                      "gruvbox")))
        (assert-equal #:expect
          '("(heks-linux-font \"Inter\")"
            "(heks-linux-palette (quote gruvbox))"
            "(heks-linux-palette-extra)")
          #:got written
          #:name
          "The form is replaced in place, and a name that only starts the same is not")
        (assert-equal #:expect
          (list "(heks-linux-palette (quote gruvbox))")
          #:got (theme-setting-lines '() "heks-linux-palette" "gruvbox")
          #:name "A machine that never set it gets the form appended")))

    (test "The clone path expands a leading tilde"
      ;; The break: the default clone dir is `~/Hacking/heks-linux', and
      ;; `file-exists?' does not expand a tilde.  Every switch on a machine that
      ;; used the default rendered nothing and reported failed.
      (assert-equal #:expect (format #f "~a/Hacking/heks-linux"
                                     (or (getenv "HOME") "/tmp"))
        #:got (parameterize ((heks-linux-clone-dir "~/Hacking/heks-linux"))
                (theme-clone-dir))
        #:name "A tilde at the front is the home directory")
      (assert-equal #:expect "/opt/heks-linux"
        #:got (parameterize ((heks-linux-clone-dir "/opt/heks-linux"))
                (theme-clone-dir))
        #:name "And an absolute path is left alone"))

    (test "An unknown name never reaches the settings file"
      ;; A picker can be called by anything - a stale bookmark, a typed name -
      ;; and a name that is not a palette would be written into the user's
      ;; settings and then break every configuration that reads them.
      (assert-true (palette-known? "nord")
        #:name "A palette the registry has is known")
      (assert-equal #:expect #f
        #:got (palette-known? "not-a-palette")
        #:name "And a name nobody recognises is not"))))

(define (settings-file machine)
  "Return the override file the picker writes on @var{machine}."
  (format #f "~a/.config/heks-linux/local-settings.scm"
          (machine-home machine)))

(define (picker-driver machine)
  "Return the picker, as a program that runs on @var{machine}."
  (render-script! machine "heks-theme-menu"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/palette-picker")
                          (string-append
                           "(use-modules (heks-linux palette-picker)) "
                           "((@ (heks-linux palette-picker) theme-menu-main) \
(command-line))"))))

(define* (machine-with-settings name #:key (settings #f))
  "Return a machine whose override file is @var{settings}.

The picker reads the machine's own settings - the clone it renders from, the
palette in use - so a case that plays a machine writes them first.
  "
  (let ((machine (test-machine name)))
    (ensure-directory-tree! (format #f "~a/heks-linux"
                                    (format #f "~a/.config"
                                            (machine-home machine))))
    (ensure-directory-tree! (machine-path machine "checkout"))
    (call-with-output-file (settings-file machine)
                           (lambda (port)
                             (display (or settings
                                        (format #f
                                                "(heks-linux-clone-dir \"~a\")\n\
(heks-linux-font \"Inter\")\n"
                                                (machine-path machine "checkout")))
                                      port)))
    machine))

(define (called? machine program)
  "Return @code{#t} when @var{machine} recorded a call to @var{program}."
  (and (member program (map car (machine-calls machine))) #t))

(define (read-file path)
  "Return the text of @var{path}."
  (call-with-input-file path get-string-all))

(define (holds? text fragment)
  "Return @code{#t} when @var{fragment} is in @var{text}."
  (and (string-contains text fragment) #t))

(define (picking-a-palette)
  (suite "The Picker, Executed"
    (test "A Switch Writes The Palette, And Keeps What A Person Wrote"
      ;; The break: the picker rewrites the override file, and a version that
      ;; wrote two forms and nothing else would take a machine's own settings
      ;; with it.  It also has to run the render in the checkout, which no
      ;; substring assertion can see.
      (let* ((machine (machine-with-settings "picker-apply"))
             (clone (machine-path machine "checkout"))
             (picker (picker-driver machine)))
        (ensure-directory-tree! clone)
        (let ((run (machine-run machine picker '("nord")
                                #:env '("WHELK_RETV=1")
                                #:stubs '(("maak" "exit 0")
                                          ("skyla" "exit 0")
                                          ("fyi" "exit 0")))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The switch reports success")
          (assert-true (and (member '("maak" "install-theme")
                                    (machine-calls machine))
                         #t)
            #:name "It is maak install-theme that renders the desktop")
          (let ((written (read-file (settings-file machine))))
            (assert-true (holds? written "(heks-linux-palette (quote nord))")
              #:name "The palette that was chosen is the one written")
            (assert-true (holds? written "(heks-linux-emacs-theme (quote nord))")
              #:name "The Emacs theme is written beside it")
            (assert-true (holds? written "(heks-linux-clone-dir")
              #:name "And the machine's own setting is still there"))
          (assert-true (file-exists? (format #f "~a.bak" (settings-file machine)))
            #:name "The previous file is kept beside it")
          ;; One line, rewritten at every stage: what the page reads is the stage
          ;; the last write left, and the palette is kept in it so a page opened
          ;; late still knows which switch it is counting.
          (assert-equal #:expect
            (list "done" "nord")
            #:got (let ((line (string-trim-both
                               (read-file (theme-progress-file-on machine)))))
                    (list (first (string-split line #\space))
                          (third (string-split line #\space))))
            #:name "The stage the page reads is the one it finished in"))))

    (test "A Name Nobody Recognises Changes Nothing"
      ;; The settings file is the one thing here whose corruption outlives the
      ;; run, so an unknown name is refused before anything is written.
      (let* ((machine (machine-with-settings "picker-unknown"))
             (picker (picker-driver machine))
             (before (read-file (settings-file machine))))
        (let ((run (machine-run machine picker '("not-a-palette")
                                #:env '("WHELK_RETV=1")
                                #:stubs '(("maak" "exit 0")
                                          ("fyi" "exit 0")))))
          (assert-true (not (zero? (car run)))
            #:name "The switch fails")
          (assert-equal #:expect before
            #:got (read-file (settings-file machine))
            #:name "And the override file is untouched")
          (assert-equal #:expect #f
            #:got (called? machine "maak")
            #:name "And nothing was re-rendered"))))

    (test "A Closed Menu Is Not A Palette"
      (let* ((machine (machine-with-settings "picker-cancelled"))
             (picker (picker-driver machine))
             (before (read-file (settings-file machine))))
        (let ((run (machine-run machine picker '()
                                #:env '("WHELK_RETV=1")
                                #:stubs '(("maak" "exit 0")))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The answer to a closed menu is success")
          (assert-equal #:expect before
            #:got (read-file (settings-file machine))
            #:name "And nothing was written"))))

    (test "The Menu Entries Are What Hittir Reads"
      (let* ((machine (machine-with-settings "picker-list"))
             (picker (picker-driver machine))
             (run (machine-run machine picker '()
                               #:stubs '(("magick" "exit 1")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Drawing the list needs nothing from the machine")
        (assert-equal #:expect (length (palette-names))
          #:got (length (filter (lambda (line) (string-contains line "display"))
                                (string-split (cdr run) #\newline)))
          #:name "One entry per palette, as hittir reads them")))

    (test "Rofi Asks The Same Program And Gets The Same Rows"
      ;; The second menu, one environment variable apart: a switch reached from
      ;; Rofi's `theme' mode has to be the switch the bar's glyph runs.
      (let* ((machine (machine-with-settings "picker-rofi"))
             (picker (picker-driver machine))
             (run (machine-run machine picker '("dracula")
                               #:env '("ROFI_RETV=1")
                               #:stubs '(("maak" "exit 0")
                                         ("fyi" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Rofi's answer to a chosen row is the same switch")
        (assert-true (holds? (read-file (settings-file machine))
                             "(heks-linux-palette (quote dracula))")
          #:name "And it writes the palette that was chosen")))))

(define (theme-progress-file-on machine)
  "Return the progress file the picker writes on @var{machine}."
  (format #f "~a/heks-theme-progress" (machine-path machine "run")))

(define (spec)
  (veritas-run entry-suite (picking-a-palette)))
