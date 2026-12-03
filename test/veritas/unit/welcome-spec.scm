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
      (assert-true (mentions? "hittir --session-menu")
        #:name "The session menu row should run the session menu")
      (assert-true (mentions? "skyla pick")
        #:name "The wallpaper row should open the engine's picker")
      (assert-true (mentions? (palette-picker-command))
        #:name "The palette row should be the picker the bar opens"))

    (test "The chords it teaches are the ones the desktop binds"
      (assert-true (mentions? "Super+Space")
        #:name "The launcher row should carry its chord")
      (assert-true (mentions? "Super+Shift+C")
        #:name "The palette row should carry its chord")
      (assert-true (mentions? "Super+Shift+W")
        #:name "The wallpaper row should carry its chord"))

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

(define command-suite
  (suite "The command a session runs"
    (test "It names the file this module renders"
      (assert-true
        (if (string-suffix? (format #f "/~a" (welcome-config-filename))
                            (welcome-installed-path))
          #t
          #f)
        #:name "The path should end in the rendered file's name")
      (assert-true (string-prefix? "/" (welcome-installed-path))
        #:name
        "The path should be absolute: a session runs the command inside single quotes, where a shell expands nothing")
      (assert-equal #:expect
        (format #f "heill --config ~a" (welcome-installed-path))
        #:got (welcome-command)
        #:name "The command should name the file rather than the default"))))

(define (spec)
  (veritas-run file-suite rows-suite command-suite))

;;; welcome-spec.scm ends here
