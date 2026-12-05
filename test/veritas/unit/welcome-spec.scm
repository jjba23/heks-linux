;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux welcome), the settings file a session greets its
;; account with.
;;
;; The file is what one other program reads - heill, which decodes it into a
;; card - so the tests read it back the way a Scheme reader does and assert on
;; the forms, not on a substring of a template.  Two things are checked that no
;; compiler can: that every row does exactly one thing, and that every page a row
;; opens is a page this tree actually ships.

;;; Code:

(define-module (veritas unit welcome-spec)
  #:use-module (veritas veritas)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux welcome)
  #:export (spec))

(define (rendered)
  "Return the rendered settings file as text."
  (welcome-config))

(define (mentions? fragment)
  (if (string-contains (rendered) fragment) #t #f))

(define (forms)
  "Return every form the rendered file reads back as."
  (call-with-input-string
    (rendered)
    (lambda (port)
      (let loop ((read-so-far '()))
        (let ((form (read port)))
          (if (eof-object? form)
            (reverse read-so-far)
            (loop (cons form read-so-far))))))))

(define (settings)
  "Return the one `heill!' form the file is."
  (find (lambda (form)
          (and (pair? form) (eq? (car form) 'heill!)))
        (forms)))

(define (row-rows)
  "Return the rows of the screen as the sections carry them."
  (append-map (lambda (section) (assoc-ref section 'rows))
              (welcome-sections)))

;; The URL prefix every page of this tree's manual answers under, and the page a
;; row opens when it opens one.
(define doc-prefix "https://github.com/jjba23/heks-linux/blob/trunk/docs/")

(define (page-of-url url)
  "Return the local path of @var{url} when it is one of this tree's pages."
  (and (string-prefix? doc-prefix url)
    (format #f "docs/~a" (substring url (string-length doc-prefix)))))

(define file-suite
  (suite "The welcome screen's settings file"
    (test "It is a settings file heill can read"
      (assert-true (not (eq? #f (settings)))
        #:name "The file should hold one (heill! ...) form")
      (assert-true (mentions? "(use-modules (heill config))")
        #:name "It should import the language heill evaluates it in")
      (assert-equal #:expect 'heill!
        #:got (car (settings))
        #:name "The form should be the one (heill config) exports"))

    (test "It says what the card is"
      (assert-true (mentions? "Welcome to the Heks-Linux session")
        #:name "The greeting should be the session's")
      (assert-true (mentions? "Never show this again")
        #:name "The checkbox should be the one a person ticks")
      (assert-true (mentions? "#:show-at-login")
        #:name
        "A machine that never wants the screen should have somewhere to say so"))

    (test "Its material is the palette's"
      (parameterize ((heks-linux-palette 'nord))
        (assert-true
          (if (string-contains (rendered) (get-color 'nord 'background))
            #t
            #f)
          #:name "The pane should be the palette's background")
        (assert-true
          (if (string-contains (rendered) (get-color 'nord 'primary))
            #t
            #f)
          #:name "The accent should be the palette's primary")))))

(define rows-suite
  (suite "The rows of the screen"
    (test "There are rows, and they are grouped"
      (assert-true (not (null? (welcome-sections)))
        #:name "The screen should have sections")
      (assert-true (> (length (row-rows)) 6)
        #:name "A welcome screen with three rows is a heading, not a screen"))

    (test "Every row does exactly one thing"
      (assert-equal #:expect
        '()
        #:got (filter (lambda (row)
                        (let ((command (assoc-ref row 'command))
                              (url (assoc-ref row 'url)))
                          (not (or (and command (not url))
                                 (and url (not command))))))
                      (row-rows))
        #:name
        "A row should run a command or open an address, never both and never neither"))

    (test "Every row is something a person can click"
      (assert-equal #:expect
        '()
        #:got (filter (lambda (row)
                        (let ((label (assoc-ref row 'label)))
                          (or (not label) (string-null? label))))
                      (row-rows))
        #:name "Every row should be labelled"))

    (test "The tree's own verbs are the rows that run something"
      (assert-true (mentions? "hittir --launcher")
        #:name "The launcher row should run the launcher")
      (assert-true (mentions? "hittir --menu")
        #:name "The session menu row should run the menu this tree renders")
      (assert-true (mentions? "skyla pick")
        #:name "The wallpaper row should open the engine's picker")
      (assert-true (mentions? (palette-picker-command))
        #:name "The palette row should be the picker the bar opens"))

    (test "A terminal is a row, and it is the one a broken machine still runs"
      ;; Half the card opens an address, and an address needs a browser the
      ;; setup may not have installed yet: the card that cannot help the machine
      ;; it is drawn on is the card of a screen whose first login went wrong.
      ;; The terminal is what `maak', the logs and heks-setup itself are read
      ;; and run in.
      (assert-true
        (if (find (lambda (row) (equal? "kitty" (assoc-ref row 'command)))
                  (row-rows))
          #t
          #f)
        #:name "A shell should be one click away")
      (assert-true (mentions? "Super+Return")
        #:name "And it should carry the chord the session binds for it"))

    (test "The page the machine carries is a row of its own"
      ;; Every other page is a URL on the forge.  The quickstart is on the
      ;; machine, printed by the medium, and it is the only document a person
      ;; with no browser and no network can still read.
      (assert-true
        (if (find (lambda (row)
                    (equal? "kitty -e heks-help" (assoc-ref row 'command)))
                  (row-rows))
          #t
          #f)
        #:name "The quickstart should be offered as something to open")
      (assert-true
        (if (find (lambda (row) (member "offline" (assoc-ref row 'keywords)))
                  (row-rows))
          #t
          #f)
        #:name "And the filter should find it by what it is: offline"))

    (test "The chords it teaches are the ones the desktop binds"
      (assert-true (mentions? "Super+Space")
        #:name "The launcher row should carry its chord")
      (assert-true (mentions? "Super+Shift+C")
        #:name "The palette row should carry its chord")
      (assert-true (mentions? "Super+Shift+W")
        #:name "The wallpaper row should carry its chord"))

    (test "Every row answers the filter's words, not only its label"
      (assert-equal #:expect
        '()
        #:got (filter (lambda (row)
                        (let ((keywords (assoc-ref row 'keywords)))
                          (or (not keywords) (null? keywords))))
                      (row-rows))
        #:name
        "A row with no keyword is a row the filter can only find by its label")
      (assert-true
        (if (find (lambda (row) (member "colour" (assoc-ref row 'keywords)))
                  (row-rows))
          #t
          #f)
        #:name "`colour' should find the palette row, whose label never says it")
      (assert-true
        (if (find (lambda (row) (member "monitors" (assoc-ref row 'keywords)))
                  (row-rows))
          #t
          #f)
        #:name "`monitors' should find the display studio"))

    (test "The day-one row is offered once, and it is the only one"
      (let ((once (filter (lambda (row) (assoc-ref row 'once)) (row-rows))))
        (assert-equal #:expect 1
          #:got (length once)
          #:name "One row asks to be shown once")
        (assert-true
          (if (string-contains (assoc-ref (car once) 'label) "Installation")
            #t
            #f)
          #:name "And it is the page a machine reads on its first day")))

    (test "Every page a row opens is a page this tree ships"
      (assert-equal #:expect
        '()
        #:got (filter (lambda (page)
                        (not (file-exists? page)))
                      (filter-map (lambda (url)
                                    (and url (page-of-url url)))
                                  (map (lambda (row) (assoc-ref row 'url))
                                       (row-rows))))
        #:name "A row should not open a page that moved"))))

(define (screen-value key)
  "Return the value @var{key} has in the @code{(heill! ...)} form.

The screen is a keyword list rather than an alist, so this walks it two at a
time: a render is checked by reading it, not by finding a substring of it."
  (let loop ((items (cdr (settings))))
    (cond
      [(or (null? items) (null? (cdr items))) #f]
      [(eq? (car items) key) (cadr items)]
      [else (loop (cddr items))])))

(define machine-suite
  (suite "What a machine may answer for itself"
    (test "The words are the machine's when it names them"
      (parameterize ((welcome-greeting "Welkom bij de sessie"))
        (assert-equal #:expect "Welkom bij de sessie"
          #:got (screen-value #:greeting)
          #:name "A greeting an override names is the one rendered"))
      (parameterize ((welcome-subtitle "Een ondertitel"))
        (assert-equal #:expect "Een ondertitel"
          #:got (screen-value #:subtitle)
          #:name "And so is a subtitle"))
      (parameterize ((welcome-title "Hallo"))
        (assert-equal #:expect "Hallo"
          #:got (screen-value #:title)
          #:name "And the wordmark above both")))

    (test "The three switches of heill's screen are reachable"
      (parameterize ((welcome-show-at-login? #f)
                     (welcome-timeout-seconds 25)
                     (welcome-extra-css "card { border-width: 2px; }"))
        (assert-equal #:expect #f
          #:got (screen-value #:show-at-login)
          #:name
          "A machine that never wants the screen says so without a marker")
        (assert-equal #:expect "card { border-width: 2px; }"
          #:got (screen-value #:extra-css)
          #:name "An extra stylesheet reaches the card")
        (assert-equal #:expect 25
          #:got (screen-value #:timeout)
          #:name "A countdown a machine asks for is the one rendered"))
      (assert-equal #:expect #t
        #:got (screen-value #:show-at-login)
        #:name "And the screen is at login again by default")
      (assert-equal #:expect 0
        #:got (screen-value #:timeout)
        #:name "And it never closes itself unasked"))))

(define command-suite
  (suite "The commands a machine runs"
    (test "It names the file this module renders"
      (assert-true
        (if (string-suffix? (format #f "/~a" (welcome-config-filename))
                            (welcome-installed-path))
          #t
          #f)
        #:name "The path should end in the rendered file's name")
      (assert-true (string-prefix? "/" (welcome-installed-path))
        #:name
        "The path should be absolute, because a session runs the command inside single quotes")
      (assert-equal #:expect
        (format #f "heill --config ~a" (welcome-installed-path))
        #:got (welcome-command)
        #:name "The command should name the file rather than the default"))

    (test "A key shows the card that was dismissed, and a task reads it back"
      (assert-equal #:expect
        (format #f "heill --show --config ~a" (welcome-installed-path))
        #:got (welcome-show-command)
        #:name "`--show' is what overrides the answer a person gave the card")
      (assert-equal #:expect
        (format #f "heill --check-config --config ~a" (welcome-installed-path))
        #:got (welcome-check-command)
        #:name "`--check-config' is what names a row a card cannot draw"))))

(define (spec)
  (veritas-run file-suite rows-suite machine-suite command-suite))

;;; welcome-spec.scm ends here
