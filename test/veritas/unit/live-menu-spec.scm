;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux live-menu), the medium's one window.
;;
;; The menu used to be a shell `case' inside a rendered script: a row was three
;; words in three places, and the only test that could reach it was a substring of
;; the string.  This one draws the window with a `dialog' that writes its own argv
;; down, so a case asserts the rows that were offered and the program each one
;; runs - and runs it, through a stub, to see what the window says when the
;; install did not finish.
;;
;; What a substring assertion would have passed: the old menu named `heks-install'
;; somewhere in its text, and a rendering that never offered the install row would
;; have passed it too.

;;; Code:

(define-module (veritas unit live-menu-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux dialog)
  #:use-module (heks-linux live-menu)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (find-bash)
  "Return the bash this environment can run, by absolute path.

The stubs below are programs, and the pinned test shell is a Guix container where
@file{/usr/bin/env} does not exist: a stub whose shebang names it cannot start,
and a case about what the window ran would read an empty file.
  "
  (let loop ((directories (string-split (or (getenv "PATH") "") #\:)))
    (cond
      [(null? directories) "bash"]
      [(file-exists? (format #f "~a/bash" (car directories)))
       (format #f "~a/bash" (car directories))]
      [else (loop (cdr directories))])))

(define (record-file machine)
  "Return the file the case's stubs write their calls into."
  (machine-path machine "calls"))

(define (recorded machine)
  "Return the lines the stubs of @var{machine} have written."
  (let ((path (record-file machine)))
    (if (file-exists? path)
      (remove string-null? (string-split (call-with-input-file path get-string-all)
                                         #\newline))
      '())))

;; A call is recorded as `name|arg|arg|' on one line, with a newline inside an
;; argument flattened to a space: the menu's prompt is a paragraph, and a log that
;; broke a call at its line breaks would read as several calls.
(define (stub-program! machine name . body)
  "Install a stub called @var{name} that records its name and its arguments."
  (render-script! machine name
                  (format #f "#!~a
{ printf '%s|' ~s; for word in \"$@\"; do
      printf '%s|' \"${word//$'\\n'/ }\"; done; printf '\\n'; } >> ~a
~a"
                          (find-bash) name (record-file machine)
                          (string-join body "\n"))))

(define (calls-of machine name)
  "Return the argv of every call @var{machine} recorded to @var{name}, oldest first."
  (map (lambda (line) (drop-right (string-split line #\|) 1))
       (filter (lambda (line) (string-prefix? (string-append name "|") line))
               (recorded machine))))

(define (program-of machine name)
  "Return the path of @var{machine}'s program called @var{name}."
  (format #f "~a/~a" (machine-bin machine) name))

(define* (menu-dialog machine #:key (answer ""))
  "Return a screen handle whose @command{dialog} answers @var{answer}.

The stub records what it was handed and prints the answer, which is what
@option{--stdout} reads: the rows a case asserts on are the argv @command{dialog}
received.
  "
  (stub-program! machine "dialog"
                 (format #f "printf '%s\\n' '~a'" answer))
  (make-dialog #:program (program-of machine "dialog") #:plain? #f))

(define live-menu-test-suite
  (suite "live menu test suite"
    (test "The Window Offers What The Medium Can Do"
      (assert-equal #:expect '("install" "session" "terminal" "quickstart"
                               "poweroff" "exit")
        #:got (map car (live-menu-rows))
        #:name "the rows, in the order a person reads them")
      (assert-true (every (lambda (row)
                            (and (string? (cdr row)) (not (string-null? (cdr row)))))
                          (live-menu-rows))
        #:name "every row says what it does")
      (assert-true (not (string-null? (live-menu-prompt)))
        #:name "and the window says what the medium is for"))

    (test "Each Row Names The Program It Runs"
      (assert-equal #:expect '("heks-install")
        #:got (live-menu-command "install")
        #:name "the install is the wizard")
      (assert-equal #:expect '("chvt" "7")
        #:got (live-menu-command "session")
        #:name "the desktop is a console away, and the row goes there")
      (assert-equal #:expect '("chvt" "9")
        #:got (parameterize ((live-menu-console "9"))
                (live-menu-command "session"))
        #:name "the console is a setting, not a number in two places")
      (assert-equal #:expect '("runuser" "-u" "anon" "--" "bash" "-l")
        #:got (live-menu-command "terminal")
        #:name "the shell is the medium's own account")
      (assert-equal #:expect '("heks-help")
        #:got (live-menu-command "quickstart")
        #:name "the quickstart is the command that opens it")
      (assert-equal #:expect '("poweroff")
        #:got (live-menu-command "poweroff")
        #:name "and the machine can be turned off")
      (assert-true (not (live-menu-command "exit"))
        #:name "closing the window runs nothing"))

    (test "The Account That Runs The Shell Is A Setting"
      (assert-equal #:expect '("runuser" "-u" "tester" "--" "bash" "-l")
        #:got (parameterize ((live-menu-account "tester"))
                (live-menu-command "terminal"))
        #:name "the account is the answer to who runs it"))

    (test "The Window Is The Medium's, Named After It"
      (assert-equal #:expect "Heks GNU/Linux 10.7.0"
        #:got (live-menu-title "10.7.0")
        #:name "the title names the release the medium is")
      (assert-equal #:expect "Heks GNU/Linux"
        #:got (live-menu-title)
        #:name "and it needs no version to have a name"))

    (test "The Menu Is Drawn With The Rows It Offers"
      (let ((machine (test-machine "live-rows")))
        (live-menu-once (menu-dialog machine #:answer "exit"))
        (let ((menu (first (calls-of machine "dialog"))))
          (assert-true (not (eq? #f (member "--menu" menu)))
            #:name "the widget is a menu")
          (assert-equal #:expect "Erase a disk and install Heks GNU/Linux"
            #:got (list-ref menu (+ 1 (list-index (lambda (word)
                                                    (string=? word "install"))
                                                  menu)))
            #:name "each row's sentence is the word after its tag"))))

    (test "Closing The Window Runs Nothing"
      (let ((machine (test-machine "live-exit")))
        (assert-equal #:expect 'leave
          #:got (live-menu-once (menu-dialog machine #:answer "exit"))
          #:name "the window closes")
        (assert-equal #:expect 1
          #:got (length (recorded machine))
          #:name "and the only program that ran was the window itself")))

    (test "Leaving The Menu Leaves It"
      (let ((machine (test-machine "live-cancel")))
        ;; A dialog that exits 1 is Escape, which is a person saying "not that
        ;; one": the window closes and nothing is run.
        (render-script! machine "dialog"
                        (format #f "#!~a
printf 'dialog|\\n' >> ~a
exit 1"
                                (find-bash) (record-file machine)))
        (assert-equal #:expect 'leave
          #:got (live-menu-once (make-dialog
                                 #:program (program-of machine "dialog")
                                 #:plain? #f))
          #:name "Escape closes the window")
        (assert-equal #:expect 1
          #:got (length (recorded machine))
          #:name "and nothing was run for it")))

    (test "A Window That Cannot Draw Is A Window That Closed"
      (let ((machine (test-machine "live-nodialog")))
        (assert-equal #:expect 'leave
          #:got (live-menu-once (make-dialog
                                 #:program (program-of machine "dialog")
                                 #:plain? #f))
          #:name "a dialog that is not there is not a choice")))

    (test "A Failed Install Says Where The Record Is"
      (assert-equal #:expect "The install stopped before it finished."
        #:got (car (string-split (live-menu-install-failed) #\newline))
        #:name "the window says the install stopped")
      (assert-true (not (eq? #f (string-contains (live-menu-install-failed)
                                                 "/var/log/heks-install.log")))
        #:name "and names the record a person can read"))

    (test "An Install That Finished Succeeds Quietly"
      (let ((machine (test-machine "live-installed")))
        (stub-program! machine "heks-install" "exit 0")
        (parameterize ((live-menu-installer (program-of machine "heks-install")))
          (assert-equal #:expect 'again
            #:got (live-menu-once (menu-dialog machine #:answer "install"))
            #:name "the window comes back after the install")
          (assert-equal #:expect '(("heks-install"))
            #:got (calls-of machine "heks-install")
            #:name "the install ran once, with no arguments")
          (assert-equal #:expect 1
            #:got (length (calls-of machine "dialog"))
            #:name "and nothing was said about success"))))

    (test "An Install That Failed Says So, And Says Where"
      (let ((machine (test-machine "live-failed-run")))
        (stub-program! machine "heks-install" "exit 1")
        (parameterize ((live-menu-installer (program-of machine "heks-install")))
          (assert-equal #:expect 'again
            #:got (live-menu-once (menu-dialog machine #:answer "install"))
            #:name "the window comes back")
          (assert-equal #:expect '(("heks-install"))
            #:got (calls-of machine "heks-install")
            #:name "the install ran once")
          (assert-equal #:expect 2
            #:got (length (calls-of machine "dialog"))
            #:name "the menu and then the message")
          (let ((message (second (calls-of machine "dialog"))))
            (assert-true (not (eq? #f (member "--msgbox" message)))
              #:name "the failure was drawn in a box, not swallowed")
            (assert-true (any (lambda (word)
                                (not (eq? #f (string-contains word
                                                              "/var/log/heks-install.log"))))
                              message)
              #:name "and the box names the record")))))))

(define (spec)
  (veritas-run live-menu-test-suite))
