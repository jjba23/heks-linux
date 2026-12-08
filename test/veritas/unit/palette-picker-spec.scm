;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux palette-picker).
;;
;; The picker is a generated Bash script one program runs: hittir, with
;; @code{WHELK_RETV=1} and the palette's name, hittir with @code{WHELK_RETV=0} to
;; draw the list.  So the tests read the script the way those two callers reach
;; it: the entry point, the palette table, and the refusal that keeps a name
;; nobody recognises out of the settings file.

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
  "Return the generated picker script."
  (make-theme-picker-script))

(define (script-mentions? fragment)
  (if (string-contains (script) fragment) #t #f))

(define entry-suite
  (suite "The palette picker"
    (test "It is a script a caller can run"
      (assert-true (script-mentions? "#!/usr/bin/env bash")
        #:name "The picker be a Bash script, so it can be executable")
      (assert-equal #:expect
        (format #f "hittir --menu ~a/~a"
                (theme-picker-dir)
                (theme-picker-filename))
        #:got (palette-picker-command)
        #:name
        "The bar should open the picker through hittir's menu protocol"))

    (test "It is reached the way the menu reaches it"
      ;; The menu lists the file's swatch rows and runs it with
      ;; WHELK_RETV=1 and the chosen palette's name.
      (assert-equal #:expect "heks-theme-menu"
        #:got (theme-picker-filename)
        #:name
        "The installed name is the one the menu runs")
      (assert-true (script-mentions? "case \"${WHELK_RETV:-0}\" in")
        #:name "The script should branch on the caller's return code")
      (assert-true (script-mentions? "*) apply_theme \"$1\" ;;")
        #:name
        "With WHELK_RETV=1 the chosen name should be what gets applied"))

    (test "A switch writes the settings a switch is made of"
      (assert-true (script-mentions? "set_setting heks-linux-palette")
        #:name "The palette should be written to the user's override file")
      (assert-true (script-mentions? "set_setting heks-linux-emacs-theme")
        #:name
        "The Emacs theme should be written with it, from the palette's own entry")
      (assert-true (script-mentions? "maak install-theme")
        #:name
        "The surfaces should be re-rendered by the task that owns that list")
      (assert-true (script-mentions? "\"$LOCAL_SETTINGS.bak\"")
        #:name
        "The previous override file should be kept, not overwritten blind"))

    (test "An unknown name never reaches the settings file"
      ;; A picker can be called by anything - a stale bookmark, a typed name -
      ;; and a name that is not a palette would be written into the user's
      ;; settings and then break every configuration that reads them.
      (assert-true (script-mentions? "palette_known \"$name\"")
        #:name "The name should be checked against the table first")
      (assert-true (script-mentions? "Unknown palette: $name")
        #:name "And refused with a message that says so"))

    (test "The table carries every palette"
      (for-each (lambda (palette)
                  (assert-true (script-mentions? (format #f "~a) printf" palette))
                    #:name
                    (format #f "~a should have a swatch to draw" palette)))
                (palette-names))
      (for-each (lambda (colour)
                  (assert-true (script-mentions? colour)
                    #:name
                    (format #f "A swatch should be painted in ~a" colour)))
                (palette-swatch-colors 'nord)))

    (test "A palette's Emacs theme is the registry's, not its name"
      ;; Several palettes wear a theme called something else, and the picker has
      ;; to write the one the bridge can load.
      (assert-true (script-mentions? "ef-tritanopia-dark")
        #:name "heavy-metal's Emacs theme should be in the generated table"))))

(define (read-file path)
  "Return the text of @var{path}."
  (call-with-input-file path get-string-all))

(define (holds? text fragment)
  "Return @code{#t} when @var{fragment} is in @var{text}."
  (and (string-contains text fragment) #t))

(define (called? machine program)
  "Return @code{#t} when @var{machine} recorded a call to @var{program}."
  (and (member program (map car (machine-calls machine))) #t))

(define (settings-file machine)
  "Return the override file the picker writes on @var{machine}."
  (format #f "~a/.config/heks-linux/local-settings.scm"
          (machine-home machine)))

(define (picking-a-palette)
  (suite "The Picker, Executed"
    (test "A Switch Writes The Palette, And Keeps What A Person Wrote"
      ;; The break: the picker rewrites the override file, and a version that
      ;; wrote two forms and nothing else would take a machine's own settings
      ;; with it.  It also has to run the render in the checkout, which no
      ;; substring assertion can see.
      (let* ((machine (test-machine "picker-apply"))
             (clone (machine-path machine "checkout"))
             (picker #f))
        (mkdir clone)
        (parameterize ((heks-linux-clone-dir clone))
          (set! picker (render-script! machine "heks-theme-menu" (script))))
        (ensure-directory-tree! (format #f "~a/.config/heks-linux"
                                        (machine-home machine)))
        (call-with-output-file (settings-file machine)
                               (lambda (port)
                                 (display "(heks-linux-clone-dir \"~/src\")\n"
                                          port)))
        (let ((run (machine-run machine picker '("nord")
                                #:env '("WHELK_RETV=1")
                                #:stubs '(("maak" "exit 0")
                                          ("skyla" "exit 0")
                                          ("fyi" "exit 0")))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The switch reports success")
          (assert-true (called? machine "maak")
            #:name "The render runs")
          (assert-true (not (eq? #f (member '("maak" "install-theme")
                                            (machine-calls machine))))
            #:name "It is maak install-theme that renders the desktop")
          (let ((written (read-file (settings-file machine))))
            (assert-true (holds? written "(heks-linux-palette (quote nord))")
              #:name "The palette that was chosen is the one written")
            (assert-true (holds? written "(heks-linux-emacs-theme (quote ")
              #:name "The Emacs theme is written beside it")
            (assert-true (holds? written "(heks-linux-clone-dir")
              #:name "And the machine's own setting is still there")))))

    (test "A Name Nobody Recognises Changes Nothing"
      ;; The settings file is the one thing here whose corruption outlives the
      ;; run, so an unknown name is refused before anything is written.
      (let* ((machine (test-machine "picker-unknown"))
             (picker #f))
        (parameterize ((heks-linux-clone-dir (machine-path machine "checkout")))
          (set! picker (render-script! machine "heks-theme-menu" (script))))
        (let ((run (machine-run machine picker '("not-a-palette")
                                #:env '("WHELK_RETV=1")
                                #:stubs '(("maak" "exit 0")
                                          ("fyi" "exit 0")))))
          (assert-true (not (zero? (car run)))
            #:name "The switch fails")
          (assert-equal #:expect #f
            #:got (file-exists? (settings-file machine))
            #:name "And no override file was written")
          (assert-equal #:expect #f
            #:got (called? machine "maak")
            #:name "And nothing was re-rendered"))))

    (test "A Closed Menu Is Not A Palette"
      (let* ((machine (test-machine "picker-cancelled"))
             (picker #f))
        (parameterize ((heks-linux-clone-dir (machine-path machine "checkout")))
          (set! picker (render-script! machine "heks-theme-menu" (script))))
        (let ((run (machine-run machine picker '()
                                #:env '("WHELK_RETV=1")
                                #:stubs '(("maak" "exit 0")))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The answer to a closed menu is success")
          (assert-equal #:expect #f
            #:got (file-exists? (settings-file machine))
            #:name "And nothing was written"))))

    (test "The Menu Entries Are What Hittir Reads"
      (let* ((machine (test-machine "picker-list"))
             (picker #f))
        (parameterize ((heks-linux-clone-dir (machine-path machine "checkout")))
          (set! picker (render-script! machine "heks-theme-menu" (script))))
        (let ((run (machine-run machine picker '()
                                #:stubs '(("magick" "exit 1")))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "Drawing the list needs nothing from the machine")
          (assert-equal #:expect (length (palette-names))
            #:got (length (filter (lambda (line) (string-contains line "display"))
                                  (string-split (cdr run) #\newline)))
            #:name "One entry per palette, as hittir reads them"))))))

(define (spec)
  (veritas-run entry-suite (picking-a-palette)))
