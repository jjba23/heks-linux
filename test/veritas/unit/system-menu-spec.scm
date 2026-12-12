;;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; Unit tests for (heks-linux system-menu), the menu under the bar's logo.
;;;
;;; The table used to live inside a rendered Bash script - the rows as `printf'
;;; lines, the dispatch as a `case' of shell strings - and the only test that could
;;; read it printed the script and parsed the output back.  The cases here read the
;;; table, the encoding of a row and of a rule for Rofi, and the argv the window
;;; opens with; the program itself is run twice, the way Rofi calls it.
;;;
;;; The break the runs pin is detachment.  A row that ran in the foreground would
;;; keep writing into the pipe Rofi reads as its list of rows, so the menu would
;;; die of SIGPIPE instead of opening the program that was chosen - and a row that
;;; went through `bash -c' would hand a shell a command that came from a table.

;;; Code:

(define-module (veritas unit system-menu-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux system-menu)
  #:use-module (heks-linux power-menu)
  #:use-module (heks-linux waybar)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (desktop)
  "Return the four rows into the desktop this suite hands the menu.

They are the shape @code{(heks-linux waybar)} renders - a label, the icon Rofi
draws beside it, and the argv the row runs - and the values are stand-ins: what
matters here is where the module puts them, not which file the About window is."
  (list (list "About This Heks" "help-about" '("heks-about"))
        (list "Search" "system-search" '("rofi" "-show" "drun"))
        (list "Desktop Appearance" "preferences-desktop-theme"
              '("hittir" "--menu" "/tmp/heks-theme-menu"))
        (list "Wallpaper" "preferences-desktop-wallpaper" '("skyla" "pick"))))

(define (menu-driver machine)
  "Return the program the bar launches, rendered against @var{machine}.

It is @code{(waybar-system-menu)} with the bar's own directory pointed at this
machine, so the path the launcher hands Rofi is the path the case rendered the
program to - which is the one thing about the mode a case can check.
  "
  (parameterize ((waybar-system-menu-dir (machine-bin machine)))
    (render-script! machine "heks-system-menu" (waybar-system-menu))))

(define (source-env)
  "Return the @code{HEKS_LINUX_CLONE} word that points a launcher at this tree."
  (format #f "HEKS_LINUX_CLONE=~a"
          (dirname (source-tree "heks-linux/system-menu"))))

(define system-menu-test-suite
  (suite "system menu test suite"
    (test "The Menu Is The Desktop Rows, The Rules, And The Ways Out"
      ;; The shape the issue is about: the rules are the module's, the four rows
      ;; into the desktop are the renderer's, and the ways out are the power
      ;; menu's own table rather than a second copy of the six commands.
      (let* ((rows (system-menu-rows (desktop)))
             (body (drop (desktop) 1)))
        (assert-equal #:expect (first (desktop))
          #:got (first rows)
          #:name "What this machine is comes first")
        (assert-equal #:expect system-menu-rule
          #:got (second rows)
          #:name "And a rule separates it from the ways into the machine")
        (assert-equal #:expect body
          #:got (take (drop rows 2) (length body))
          #:name "The three ways into the desktop follow, in order")
        (assert-equal #:expect system-menu-rule
          #:got (list-ref rows (+ 1 (length (desktop))))
          #:name "Then a rule, before the group that leaves")
        (assert-equal #:expect (power-menu-rows)
          #:got (drop rows (+ 2 (length (desktop))))
          #:name "And the ways out are the power menu's own rows, read not copied")))

    (test "A Row Is Found By The Label Rofi Hands Back"
      (let ((rows (system-menu-rows (desktop))))
        (assert-equal #:expect (third (desktop))
          #:got (system-menu-row rows "Desktop Appearance")
          #:name "The label a person clicked names the row")
        (assert-equal #:expect #f
          #:got (system-menu-row rows system-menu-rule)
          #:name "A rule is not a row: it has no label and nothing to run")
        (assert-equal #:expect #f
          #:got (system-menu-row rows "Frobnicate")
          #:name "And a label the menu never offered is no row")))

    (test "A Rule Reaches Rofi As A Row Nobody Can Select"
      ;; The break: a rule printed like a row, which Rofi's keyboard can land on
      ;; and a stray Return can run.  Rofi's script mode separates a row's fields
      ;; with a NUL and a key from its value with 0x1f.
      (let* ((line (system-menu-rule-line system-menu-rule))
             (fields (string-split line (integer->char 0))))
        (assert-equal #:expect system-menu-rule
          #:got (first fields)
          #:name "The rule is the row's own words")
        (assert-equal #:expect (string-append "nonselectable"
                                              (string (integer->char 31))
                                              "true")
          #:got (second fields)
          #:name "And it carries the two keys that make it a separator")))

    (test "A Row Reaches Rofi With Its Icon, Not Its Icon's Name"
      (let* ((rows (system-menu-rows (desktop)))
             (lines (system-menu-lines rows))
             (wallpaper (find (lambda (line)
                                (string-prefix? "Wallpaper" line))
                              lines)))
        (assert-equal #:expect (length rows)
          #:got (length lines)
          #:name "Every row and every rule is one line")
        (assert-equal #:expect "Wallpaper"
          #:got (car (string-split wallpaper (integer->char 0)))
          #:name "A row is found again by its label")
        (assert-true (not (eq? #f (string-contains
                                   wallpaper
                                   (string-append "icon"
                                                  (string (integer->char 31))
                                                  "preferences-desktop-wallpaper"))))
          #:name "And its icon is the one the row names, after the icon key")
        (assert-true (not (eq? #f (find (lambda (line)
                                          (string-contains line "nonselectable"))
                                        lines)))
          #:name "Beside rows, the rules are marked as unselectable")))

    (test "The Window Is Pinned Under The Bar, As Tall As Its Rows"
      ;; The geometry used to be a string a test grepped.  It is an argument
      ;; vector now, so the case can ask what Rofi is handed: the bar's height is
      ;; the renderer's number and arrives as the offset, and the row count is
      ;; counted rather than written down.
      (let* ((rows (system-menu-rows (desktop)))
             (argv (system-menu-rofi-argv "/home/me/.local/bin/heks-system-menu"
                                          rows
                                          #:offset 36)))
        (assert-equal #:expect "rofi"
          #:got (first argv)
          #:name "It is Rofi that draws the menu")
        (assert-true (not (eq? #f (member "-replace" argv)))
          #:name "The menu replaces an open one instead of racing it")
        (assert-equal #:expect "Heks"
          #:got (list-ref argv 3)
          #:name "It shows the mode this program is")
        (assert-equal #:expect "Heks:/home/me/.local/bin/heks-system-menu"
          #:got (list-ref argv 5)
          #:name "And Rofi is handed this very program as that mode")
        (assert-true (not (eq? #f (member "-no-hover-select" argv)))
          #:name "The pointer cannot land on a rule")
        (assert-true (not (eq? #f (find (lambda (word)
                                          (string-contains word
                                                           "location: north west"))
                                        argv)))
          #:name "The menu drops from the top left, under the logo")
        (assert-true (not (eq? #f (find (lambda (word)
                                          (string-contains word "yoffset: 36px"))
                                        argv)))
          #:name "A pixel below the bar's own height")
        (assert-true (not (eq? #f (find (lambda (word)
                                          (string-contains
                                           word
                                           (format #f "lines: ~a" (length rows))))
                                        argv)))
          #:name "And exactly as tall as its rows")))

    (test "The Bar's Click Opens Rofi On This Very Program"
      ;; Pass one: Rofi asks for the menu.  The break is a `-modi' that names
      ;; another file, or a window sized one row short of the table it draws.
      (let* ((machine (test-machine "system-menu-open"))
             (script (menu-driver machine))
             (run (machine-run machine script '()
                               #:env (list (source-env))
                               #:stubs '(("rofi" "exit 0"))))
             (call (car (machine-calls machine))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The click starts Rofi")
        (assert-equal #:expect (format #f "Heks:~a" script)
          #:got (cadr (member "-modi" call))
          #:name "Rofi is handed the program's own path as its script-mode module")
        (assert-true (not (eq? #f (member "-no-hover-select" call)))
          #:name "And the pointer cannot land on a rule")
        (assert-true (not (eq? #f (find (lambda (word)
                                          (and (string? word)
                                            (string-contains
                                             word
                                             (format #f
                                                     "lines: ~a"
                                                     (length
                                                      (waybar-system-menu-entries))))))
                                        call)))
          #:name "The window is as tall as the table, not as a number in a file")))

    (test "Rofi Asks For The Rows And Is Printed Them"
      ;; The other half of the same question, and the break the old script's
      ;; `if' had: no `ROFI_RETV' at all is the bar clicking, `ROFI_RETV=0' is
      ;; Rofi asking that mode for its rows.  Answering `0' by opening another
      ;; Rofi is a window onto a window and a menu with nothing in it.
      (let* ((machine (test-machine "system-menu-list"))
             (script (menu-driver machine))
             (rows (waybar-system-menu-entries))
             (run (machine-run machine script '()
                               #:env (list "ROFI_RETV=0" (source-env))
                               #:stubs '(("rofi" "exit 0"))))
             (lines (remove string-null? (string-split (cdr run) #\newline)))
             (pickable (remove (lambda (line)
                                 (string-contains line "nonselectable"))
                               lines)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Listing the rows succeeds")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And no Rofi is opened: this is Rofi asking, not the bar")
        (assert-equal #:expect (length rows)
          #:got (length lines)
          #:name "One line per row and per rule")
        (assert-equal #:expect (map first (remove string? rows))
          #:got (map (lambda (line)
                       (car (string-split line (integer->char 0))))
                     pickable)
          #:name "Each row's label is the first field, in the table's order")))

    (test "The Row A Person Chooses Is Started, Detached"
      ;; Pass two: Rofi hands the chosen row back.  The break: a row run in the
      ;; foreground keeps writing into the pipe Rofi reads, and a row handed to
      ;; `bash -c' lets a shell read a command that came from a table.  `setsid'
      ;; is what records what a row decided to start.
      (let* ((machine (test-machine "system-menu-action"))
             (script (menu-driver machine))
             (rows (waybar-system-menu-entries))
             (desktop-row (system-menu-row rows "Wallpaper"))
             (power-row (system-menu-row rows "Reboot"))
             (run-one (lambda (label)
                        (machine-run machine script (list label)
                                     #:env (list "ROFI_RETV=1" (source-env))
                                     #:stubs '(("setsid" "exit 0")))
                        (machine-calls-until machine
                                             (lambda (calls) (pair? calls)))))
             (wallpaper (run-one "Wallpaper"))
             (reboot (run-one "Reboot")))
        (assert-equal #:expect (list (cons "setsid" (third desktop-row)))
          #:got wallpaper
          #:name "The wallpaper row starts the engine's verb, not a shell line")
        (assert-equal #:expect (list (cons "setsid" (third power-row)))
          #:got reboot
          #:name "And a way out of the session starts heks-power's own argv")))

    (test "A Row No Menu Has Runs Nothing"
      (let* ((machine (test-machine "system-menu-unknown"))
             (script (menu-driver machine))
             (run (machine-run machine script '("Frobnicate")
                               #:env (list "ROFI_RETV=1" (source-env))
                               #:stubs '(("setsid" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "An unknown answer is not an error Rofi has to report")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And nothing is started")))))

(define (spec)
  (veritas-run system-menu-test-suite))
