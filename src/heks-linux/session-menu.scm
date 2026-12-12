;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-session-menu}: the rows a session menu offers.
;;
;; hittir's @code{--menu} mode runs a program and reads one row per line - a
;; label, a tab, and the command that row runs - so the menu is a program and not
;; a data file, and the rows can be spelled with the commands this machine
;; actually has.
;;
;; The rows are the whole of it, and they were a shell @code{printf} with ten
;; continued lines: the table, the order and the commands were one string, and the
;; only test that could read it printed it and parsed the output back.  A row is
;; @code{(@var{label} @var{command})} here, and the program is a loop over
;; @code{(session-menu-rows)}.
;;
;; Restart and Shut Down are the two that matter beyond the menu: they are
;; @command{heks-power}'s verbs, and that program is where the per-init-system
;; answer lives - so this file names a verb of another program of the project
;; rather than a chain of its own.

;;; Code:

(define-module (heks-linux session-menu)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:export (session-menu-rows
            session-menu-line
            main))

(define (session-menu-rows)
  "Return the menu's rows, in the order a person reads them.

Each row is @code{(@var{label} @var{command})}: what hittir shows, and what it
runs when the row is taken.  Every verb that ends the session or the machine is
@command{heks-power}'s, and the lock row is the launcher's own.

@example
(session-menu-rows)
@result{} ((\"Lock Screen\" . \"hittir --lock\") (\"Log Out\" . \"heks-power logout\") ...)
@end example"
  '(("Lock Screen" "hittir --lock")
    ("Log Out" "heks-power logout")
    ("Suspend" "heks-power suspend")
    ("Hibernate" "heks-power hibernate")
    ("Restart" "heks-power reboot")
    ("Shut Down" "heks-power poweroff")))

(define (session-menu-line row)
  "Return @var{row} as the line hittir reads: the label, a tab, the command.

The tab is not decoration: hittir splits the line on it, so a label with spaces in
it stays one label and a command with arguments stays one command.

@example
(session-menu-line '(\"Suspend\" \"heks-power suspend\"))
@result{} \"Suspend\\theks-power suspend\"
@end example"
  (format #f "~a\t~a" (first row) (second row)))

(define (main args)
  "Print the menu's rows, one per line, and exit.

@var{args} is @code{(command-line)} and is not read: the menu is the same on every
machine this tree installs, and which of the rows work is each command's own
answer.  The exit is 0, because a menu hittir could not read is a menu that failed
to print, not one that chose nothing.

@example
(main '(\"heks-session-menu\"))
@end example"
  (for-each (lambda (row)
              (display (session-menu-line row))
              (newline))
            (session-menu-rows))
  (exit 0))

;;; session-menu.scm ends here
