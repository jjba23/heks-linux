;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux dialog), the one place this tree draws a screen.
;;
;; A screen is a program's argv: @command{dialog} is a program, so the stub the
;; cases install is one too, and it writes down the words it was handed.  That is
;; the question a substring assertion cannot answer - "is a label with a space in
;; it one word, or three?" - and the reason this spec runs the code rather than
;; reading it.
;;
;; Three things the stub proves that reading the module would not: the rows reach
;; @command{dialog} as separate arguments, the theme is in the child's environment
;; and gone from the parent's afterwards, and Cancel is answered as @code{#f}
;; instead of as an empty choice.

;;; Code:

(define-module (veritas unit dialog-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux dialog)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (machine-file machine name)
  "Return the path of @var{name} inside @var{machine}'s scratch directory."
  (machine-path machine name))

(define (find-bash)
  "Return the bash this environment can run, by absolute path.

The stub a case installs has to start: the pinned test shell is a Guix container
where @file{/usr/bin/env} does not exist, so a shebang that names it records
nothing and every assertion below would read an empty file.
  "
  (let loop ((directories (string-split (or (getenv "PATH") "") #\:)))
    (cond
      [(null? directories) "bash"]
      [(file-exists? (format #f "~a/bash" (car directories)))
       (format #f "~a/bash" (car directories))]
      [else (loop (cdr directories))])))

(define (read-file path)
  "Return @var{path}'s contents, or the empty string when it is not there."
  (if (file-exists? path)
    (call-with-input-file path get-string-all)
    ""))

(define (recorded-words machine)
  "Return the words the stub @var{machine} ran with, as read from its own file."
  (remove string-null? (string-split (read-file (machine-file machine "argv"))
                                     #\newline)))

(define (word-after words needle offset)
  "Return the word @var{offset} places after @var{needle} in @var{words}, or #f.

The screens are an argument list, so a case about one of them names the option it
is about and counts from there rather than counting from the front of a list the
module is free to grow.
  "
  (let ((index (list-index (lambda (word) (string=? word needle)) words)))
    (and index (list-ref words (+ index offset)))))

(define* (screen-stub machine #:key (answer "") (status 0))
  "Install a @command{dialog} that writes its argv down and answers @var{answer}.

The answer is what the stub prints, which is what `--stdout' is for; the argv goes
to a file of its own rather than to the environment, so the cases here share
nothing with the other suites running beside them.
  "
  (render-script! machine "dialog"
                  (format #f "#!~a
for word in \"$@\"; do printf '%s\\n' \"$word\"; done > ~a
printf 'DIALOGRC=%s\\n' \"${DIALOGRC:-}\" >> ~a
~a
exit ~a"
                          (find-bash)
                          (machine-file machine "argv")
                          (machine-file machine "argv")
                          (if (string-null? answer)
                            ":"
                            (format #f "printf '%s\\n' '~a'" answer))
                          status)))

(define (stub-dialog machine)
  "Return a screen handle whose @command{dialog} is @var{machine}'s stub."
  (make-dialog #:program (format #f "~a/dialog" (machine-bin machine))
               #:plain? #f
               #:backtitle "Heks GNU/Linux installer"))

(define (plain-dialog)
  "Return a screen handle that asks on the console."
  (make-dialog #:plain? #t))

(define dialog-test-suite
  (suite "dialog test suite"
    (test "A Menu's Rows Reach The Program As Separate Words"
      (let ((machine (test-machine "dialog-menu")))
        (screen-stub machine #:answer "existing")
        (let ((chosen (dialog-menu (stub-dialog machine) "The layout"
                                   "What should it look like?"
                                   '(("luks-btrfs" . "One disk, encrypted (LUKS2 + BTRFS)")
                                     ("existing" . "Partitions I made")))))
          (assert-equal #:expect "existing" #:got chosen
            #:name "the tag of the row that was taken is the answer")
          (assert-true (not (eq? #f (member "One disk, encrypted (LUKS2 + BTRFS)"
                                            (recorded-words machine))))
            #:name "a label with spaces and brackets is still one word")
          (assert-true (not (eq? #f (member "--hline" (recorded-words machine))))
            #:name "every box says what the keys do")
          (assert-equal #:expect "Heks GNU/Linux installer"
            #:got (cadr (member "--backtitle" (recorded-words machine)))
            #:name "every box wears the medium's name"))))

    (test "A Menu Is As Tall As Its List"
      (let ((machine (test-machine "dialog-rows")))
        (screen-stub machine #:answer "b")
        (dialog-menu (stub-dialog machine) "Disks" "Which one?"
                     '(("a" . "first") ("b" . "second") ("c" . "third")))
        (assert-equal #:expect "3"
          #:got (word-after (recorded-words machine) "--menu" 4)
          #:name "the menu height is the number of rows")))

    (test "The Default Row Is Offered First"
      (let ((machine (test-machine "dialog-default")))
        (screen-stub machine #:answer "uefi")
        (dialog-menu (stub-dialog machine) "Firmware" "Which?"
                     '(("uefi" . "UEFI") ("mbr" . "Legacy MBR"))
                     #:default "mbr")
        (assert-equal #:expect "mbr"
          #:got (word-after (recorded-words machine) "--menu" 5)
          #:name "the default is the first row of the list")
        (assert-equal #:expect "uefi"
          #:got (word-after (recorded-words machine) "--menu" 7)
          #:name "the other row follows it")))

    (test "Leaving A Screen Is Not An Answer"
      (let ((machine (test-machine "dialog-cancel")))
        (screen-stub machine #:status 1)
        (assert-true (not (dialog-menu (stub-dialog machine) "The layout" "Which?"
                                       '(("a" . "first"))))
          #:name "Cancel is #f, not the empty string")
        (assert-true (not (dialog-input (stub-dialog machine) "Hostname" "Name it"))
          #:name "an input box that was left is #f")
        (assert-true (not (dialog-secret (stub-dialog machine) "Encryption" "Passphrase"))
          #:name "a password box that was left is #f")
        (assert-true (not (dialog-checklist (stub-dialog machine) "Extras" "What else?"
                                            '(("a" "first" #t))))
          #:name "a checklist that was left is #f, not an empty list")))

    (test "A Checklist Carries Each Row's State"
      (let ((machine (test-machine "dialog-checklist")))
        (screen-stub machine #:answer "apps emacs")
        (let ((chosen (dialog-checklist (stub-dialog machine) "Extras" "What else?"
                                        '(("apps" "The browser" #t)
                                          ("emacs" "Build the editor" #f)))))
          (assert-equal #:expect '("apps" "emacs") #:got chosen
            #:name "the tags that were left on are the answer")
          (assert-true (not (eq? #f (member "--checklist" (recorded-words machine))))
            #:name "the widget is a checklist")
          (assert-equal #:expect "on"
            #:got (word-after (recorded-words machine) "--checklist" 7)
            #:name "a row that starts on says so")
          (assert-equal #:expect "off"
            #:got (word-after (recorded-words machine) "--checklist" 10)
            #:name "a row that starts off says so"))))

    (test "A Checklist Row Whose State Is The Word Off Starts Off"
      ;; The installer builds its rows as strings - "on" and "off" - because
      ;; a row's state is a word by the time `--checklist' reads it.  A word is
      ;; not #f, so a state that is only compared for truthiness leaves both
      ;; rows of "plain and contrast" checked; the wizard said off and showed on.
      (let ((machine (test-machine "dialog-checklist-words")))
        (screen-stub machine #:answer "")
        (dialog-checklist (stub-dialog machine) "The screens" "Which?"
                          '(("plain" "Plain text" "off")
                            ("contrast" "High contrast" "on")))
        (assert-equal #:expect "off"
          #:got (word-after (recorded-words machine) "--checklist" 7)
          #:name "off is a state, not a truthy string")
        (assert-equal #:expect "on"
          #:got (word-after (recorded-words machine) "--checklist" 10)
          #:name "and on is still on")))

    (test "A Checklist Is Auto-Sized To Its Rows"
      ;; dialog 1.3 sizes a box whose height is zero to the prompt and the list,
      ;; but only when the width is zero as well: a fixed width and an autosized
      ;; height leaves one of two rows under a scroll bar.  The list height is
      ;; the rows; the two zeros are what show the rows.
      (let ((machine (test-machine "dialog-checklist-size")))
        (screen-stub machine #:answer "")
        (dialog-checklist (stub-dialog machine) "The screens" "Which?"
                          '(("plain" "Plain text" "off")
                            ("contrast" "High contrast" "off")))
        (assert-equal #:expect "0"
          #:got (word-after (recorded-words machine) "--checklist" 2)
          #:name "the height is the prompt's and the list's, not a number")
        (assert-equal #:expect "0"
          #:got (word-after (recorded-words machine) "--checklist" 3)
          #:name "and the width is left to the program, not to a constant")
        (assert-equal #:expect "2"
          #:got (word-after (recorded-words machine) "--checklist" 4)
          #:name "the list is as tall as its rows")))

    (test "The Theme Is The Child's Environment And Not The Process's"
      (let ((machine (test-machine "dialog-theme")))
        (screen-stub machine #:answer "yes")
        (let ((dialog (make-dialog #:program (format #f "~a/dialog" (machine-bin machine))
                                   #:plain? #f
                                   #:theme "/tmp/heks-theme.rc")))
          (dialog-menu dialog "The layout" "Which?" '(("a" . "first")))
          (assert-true (not (eq? #f (member "DIALOGRC=/tmp/heks-theme.rc"
                                            (recorded-words machine))))
            #:name "the box was drawn with the palette the medium ships")
          (assert-true (not (getenv "DIALOGRC"))
            #:name "and the wizard's own environment is unchanged"))))

    (test "The Log Window Wears The Screen's Palette And Is The Screen's Size"
      ;; The window the install speaks in is a second dialog, forked rather
      ;; than drawn by `draw': the palette has to travel to it too, or the
      ;; whole screen is dialog's own cyan-on-blue while the install runs.
      (let* ((machine (test-machine "dialog-tail"))
             (dialog (make-dialog #:program (format #f "~a/dialog" (machine-bin machine))
                                  #:plain? #f
                                  #:theme "/tmp/heks-theme.rc"))
             (log (machine-file machine "log"))
             (argv (dialog-tail-argv dialog "Installing Heks GNU/Linux" log)))
        (assert-true (not (eq? #f (member "DIALOGRC=/tmp/heks-theme.rc" argv)))
          #:name "it is drawn with the palette the medium ships")
        (assert-equal #:expect "Installing Heks GNU/Linux"
          #:got (word-after argv "--title" 1)
          #:name "its title is the one the install gave it")
        (assert-equal #:expect log
          #:got (word-after argv "--tailboxbg" 1)
          #:name "and it follows the record")
        (assert-equal #:expect "-1"
          #:got (word-after argv "--tailboxbg" 2)
          #:name "at the size of the screen, not the empty record's one line")))

    (test "An Info Box Says What Is Happening Without Waiting"
      (let ((machine (test-machine "dialog-info")))
        (screen-stub machine #:answer "")
        (dialog-info (stub-dialog machine) "The internet" "Bringing eth0 up.")
        (assert-equal #:expect "Bringing eth0 up."
          #:got (word-after (recorded-words machine) "--infobox" 1)
          #:name "the message is the box's text")
        (assert-equal #:expect "0"
          #:got (word-after (recorded-words machine) "--infobox" 2)
          #:name "and the two zeros size it to that text")
        (assert-equal #:expect "0"
          #:got (word-after (recorded-words machine) "--infobox" 3)
          #:name "without a fixed width that would cut it"))
      (let ((port (open-output-string)))
        (parameterize ((current-error-port port))
          (dialog-info (plain-dialog) "The internet" "Bringing eth0 up."))
        (assert-true (not (eq? #f (string-contains (get-output-string port)
                                                   "Bringing eth0 up.")))
          #:name "a plain console says the same line")))

    (test "A Box With No Answer Of Its Own Is Still Drawn On The Terminal"
      ;; dialog draws its box on stdout and only `--stdout' moves the box to
      ;; stderr and leaves the answer on stdout.  The answer is captured from
      ;; stdout, so a box without it is drawn into the pipe: the screen keeps
      ;; the last box and the wizard looks frozen - which is what the login
      ;; question did, and it was answered blind.
      (let ((machine (test-machine "dialog-yesno-screen")))
        (screen-stub machine)
        (dialog-yes? (stub-dialog machine) "The login" "Should joe log in?")
        (assert-true (not (eq? #f (member "--stdout" (recorded-words machine))))
          #:name "the yes/no box is drawn where the person can read it"))
      (let ((machine (test-machine "dialog-info-screen")))
        (screen-stub machine)
        (dialog-info (stub-dialog machine) "The internet" "Bringing eth0 up.")
        (assert-true (not (eq? #f (member "--stdout" (recorded-words machine))))
          #:name "and so is the box that says what is being waited for")))

    (test "A Yes Box Answers Whether The Button Was Taken"
      (let ((machine (test-machine "dialog-yes-taken")))
        (screen-stub machine #:status 0)
        (assert-true (dialog-yes? (stub-dialog machine) "The login" "Log in?")
          #:name "the button that was taken is yes"))
      (let ((machine (test-machine "dialog-yes-left")))
        (screen-stub machine #:status 1)
        (assert-true (not (dialog-yes? (stub-dialog machine) "The login"
                                       "Log in?"))
          #:name "the other button is no, not the status it exited with")))

    (test "A Plain Console Answers From The Line It Is Given"
      (assert-equal #:expect "existing"
        #:got (with-input-from-string "existing\n"
                                      (lambda ()
                                        (dialog-menu (plain-dialog) "The layout"
                                                     "Which?"
                                                     '(("luks-btrfs" . "One disk")
                                                       ("existing" . "Mine")))))
        #:name "the tag that was typed is the answer")
      (assert-equal #:expect "box"
        #:got (with-input-from-string "\n"
                                      (lambda ()
                                        (dialog-input (plain-dialog) "Hostname"
                                                      "Name it" #:default "box")))
        #:name "an empty line keeps the default")
      (assert-equal #:expect "other"
        #:got (with-input-from-string "other\n"
                                      (lambda ()
                                        (dialog-input (plain-dialog) "Hostname"
                                                      "Name it" #:default "box")))
        #:name "a line replaces the default"))

    (test "A Plain Console Reads The Defaults A Checklist Starts With"
      (let ((rows '(("apps" "The browser" #t) ("emacs" "The editor" #f))))
        (assert-equal #:expect '("apps")
          #:got (with-input-from-string "\n"
                                        (lambda ()
                                          (dialog-checklist (plain-dialog) "Extras"
                                                            "What else?" rows)))
          #:name "an empty line is the rows that start on")
        (assert-equal #:expect '("emacs")
          #:got (with-input-from-string "emacs\n"
                                        (lambda ()
                                          (dialog-checklist (plain-dialog) "Extras"
                                                            "What else?" rows)))
          #:name "the tags that were typed are the rows that were kept")
        (assert-equal #:expect '("apps")
          #:got (with-input-from-string "apps and not a tag\n"
                                        (lambda ()
                                          (dialog-checklist (plain-dialog) "Extras"
                                                            "What else?" rows)))
          #:name "a word that names no row is not a row")))

    (test "A Plain Console Says Yes Only When It Is Told To"
      (assert-true (with-input-from-string "y\n"
                                           (lambda ()
                                             (dialog-yes? (plain-dialog) "Power off"
                                                          "Power it off?")))
        #:name "y is yes")
      (assert-true (not (with-input-from-string "\n"
                                                (lambda ()
                                                  (dialog-yes? (plain-dialog) "Power off"
                                                               "Power it off?"))))
        #:name "an empty line is no")
      (assert-true (not (with-input-from-string ""
                                                (lambda ()
                                                  (dialog-yes? (plain-dialog) "Power off"
                                                               "Power it off?"))))
        #:name "the end of the input is no, not yes"))

    (test "A Medium Without Dialog Asks On The Console"
      (let ((absent (make-dialog #:program "heks-no-such-dialog")))
        (assert-true (dialog-plain? absent)
          #:name "a program that is not there means the console")
        (assert-true (dialog-plain? (plain-dialog))
          #:name "the console can also be asked for")
        (assert-true (not (dialog-plain? (make-dialog #:program "sh" #:plain? #f)))
          #:name "a box can be asked for")))))

(define (spec)
  (veritas-run dialog-test-suite))
