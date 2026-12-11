;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux session-menu), the rows a session menu offers.
;;
;; The rows used to be a shell `printf` with ten continued lines, and the only
;; test that could read them printed the script and parsed the output back.  A case
;; can read the table now - and one of them still runs the program, because a table
;; nobody prints is a menu with nothing in it.
;;
;; The break the run pins is the separator: hittir splits each line on a tab, so a
;; label printed with a space instead, or a command and its argument in two
;; columns, is a menu whose rows do something nobody chose.

;;; Code:

(define-module (veritas unit session-menu-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux session-menu)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (source-tree)
  "Return the directory the modules under test are loaded from."
  (or (find (lambda (directory)
              (file-exists? (format #f "~a/heks-linux/session-menu.scm" directory)))
            %load-path)
    "src"))

(define (menu-driver machine)
  "Return a program that runs the menu on @var{machine}.

It is what the launcher renders, without the search for an interpreter: the suite
runs inside the pinned manifest shell, where @command{guile} is on the @env{PATH}
already.
  "
  (render-script! machine "heks-session-menu"
                  (format #f "exec guile --no-auto-compile -L ~a -c '~a'"
                          (source-tree) (module-main-expression "heks-linux session-menu"))))

(define session-menu-test-suite
  (suite "session menu test suite"
    (test "The Menu Is A Table, In The Order A Person Reads It"
      (assert-equal #:expect '("Lock Screen" "Log Out" "Suspend" "Hibernate"
                               "Restart" "Shut Down")
        #:got (map first (session-menu-rows))
        #:name "Every row a session menu needs is there, in order")
      (assert-equal #:expect '()
        #:got (remove (lambda (row)
                        (and (string? (first row))
                          (string? (second row))
                          (not (string-null? (second row)))))
                      (session-menu-rows))
        #:name "And every row names something to run"))

    (test "Every Row Is A Verb Of A Program This Tree Installs"
      (assert-equal #:expect '()
        #:got (remove (lambda (command)
                        (member (first (string-split command #\space))
                                '("heks-power" "hittir")))
                      (map second (session-menu-rows)))
        #:name "A row runs heks-power or hittir, and nothing else")
      (assert-equal #:expect '("logout" "suspend" "hibernate" "reboot" "poweroff")
        #:got (map second (map (lambda (command) (string-split command #\space))
                               (cdr (map second (session-menu-rows)))))
        #:name "The verbs that leave the machine are heks-power's own"))

    (test "A Row Is A Label, A Tab And A Command"
      (assert-equal #:expect "Suspend\theks-power suspend"
        #:got (session-menu-line '("Suspend" "heks-power suspend"))
        #:name "hittir splits on the tab, so the label keeps its spaces")
      (assert-equal #:expect 2
        #:got (length (string-split (session-menu-line
                                     '("Shut Down" "heks-power poweroff"))
                                    #\tab))
        #:name "And a command with an argument stays one column"))

    (test "The Program Prints The Table hittir Reads"
      (let* ((machine (test-machine "session-menu-print"))
             (run (machine-run machine (menu-driver machine) '())))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The menu prints and succeeds")
        (assert-equal #:expect (map (lambda (row)
                                      (format #f "~a ~a"
                                              (first row) (second row)))
                                    (session-menu-rows))
          #:got (map (lambda (line) (string-join (string-split line #\tab)))
                     (remove string-null? (string-split (cdr run) #\newline)))
          #:name "One row per line, the label and the command, in order")))))

(define (spec)
  (veritas-run session-menu-test-suite))
