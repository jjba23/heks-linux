;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-rofi-power-menu}: the rows that end the session, and the program
;; Rofi's script mode calls to run one.
;;
;; Rofi runs a script-mode program twice: with @code{ROFI_RETV} unset to ask for
;; the rows, and with @code{ROFI_RETV} set to 1 and the chosen row in its first
;; argument to run that row.  So the program is a table and a dispatch, and both
;; are here: @code{(power-menu-rows)} is the table - label, icon, argv - and
;; @code{main} answers the two questions.
;;
;; What it replaces was a rendered Bash script whose table was a @code{printf} and
;; whose dispatch was a @code{case}, both generated from the same list at render
;; time: the rows existed in the file and nowhere a case could read them.
;;
;; Every row that ends the session or the machine is @command{heks-power}'s, which
;; is the one place the per-init-system answer lives - on Void there is no
;; @command{systemctl}, so a menu that named it directly was a Suspend row that
;; failed silently on the distribution this tree is validated against.  The lock
;; row is the same command the session's lock key runs, defined once beside it.

;;; Code:

(define-module (heks-linux power-menu)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (power-menu-lock-argv
            power-menu-rows
            power-menu-row
            power-menu-row-line
            power-menu-command
            power-menu-list
            power-menu-run
            main))

;; ===========================================
;; The rows
;; ===========================================

(define (power-menu-lock-argv)
  "Return the argv that locks every output.

The desktop's lock screen is @command{loka}, which verifies the password through
PAM, and @command{swaylock} is the fallback for a machine without it.  The check
is a shell line because it is one: a rule that says \"run this program if it is
there, and that one otherwise\" is a condition, not a command, and writing it as
a list of argv would mean writing a conditional in argv.

This is the single definition: the session's lock keybinding and the menu's Lock
row both come here, so a machine cannot lock with one program from the keyboard
and another from the menu.

@example
(power-menu-lock-argv)
@result{} (\"sh\" \"-c\" \"if command -v loka ...\")
@end example"
  (list "sh" "-c"
        (string-append
         "if command -v loka >/dev/null 2>&1; then exec loka --lock; fi; "
         "exec swaylock -f")))

(define (power-menu-rows)
  "Return the menu's rows, in the order a person reads them.

Each row is @code{(@var{label} @var{icon} @var{argv})}: what Rofi shows, the icon
name it draws beside it, and the command the row runs when it is taken.  The icons
are Font Awesome's, which is the set the bar and the launcher draw from.

@example
(power-menu-rows)
@result{} ((\"Lock\" \"system-lock-screen\" (\"sh\" \"-c\" \"...\")) ...)
@end example"
  (list (list "Lock" "system-lock-screen" (power-menu-lock-argv))
        (list "Log Out" "system-log-out" (list "heks-power" "logout"))
        (list "Suspend" "system-suspend" (list "heks-power" "suspend"))
        (list "Hibernate" "system-hibernate" (list "heks-power" "hibernate"))
        (list "Reboot" "system-reboot" (list "heks-power" "reboot"))
        (list "Shut Down" "system-shutdown" (list "heks-power" "poweroff"))))

(define (power-menu-row label)
  "Return the row labelled @var{label}, or @code{#f} when no row is.

@example
(power-menu-row \"Suspend\")
@end example"
  (find (lambda (row) (string=? label (first row))) (power-menu-rows)))

(define (power-menu-command row)
  "Return @var{row}'s command as the line a person would have typed.

It is what the bar's system menu lists beside the label, and what a caller that
still speaks shell should print: the row itself carries the argv.

@example
(power-menu-command (power-menu-row \"Suspend\"))
@result{} \"heks-power suspend\"
@end example"
  (command-line-text (third row)))

;; ===========================================
;; Rofi's two questions
;; ===========================================

(define (power-menu-row-line row)
  "Return @var{row} as the line Rofi reads: the label, NUL, @code{icon} and the icon.

Rofi's script mode reads one row per line, with fields separated by a NUL and a
key from its value by 0x1f.  @code{icon} is the key that draws a themed icon
beside the label; a row without one is a row a person reads the words of.

@example
(power-menu-row-line (power-menu-row \"Reboot\"))
@result{} \"Reboot\\0icon\\x1f\" followed by the icon's name
@end example"
  (format #f "~a~cicon~c~a"
          (first row)
          (integer->char 0)
          (integer->char 31)
          (second row)))

(define power-menu-port
  (make-parameter (current-output-port)))

(define (power-menu-list)
  "Print every row, one per line, and return the number printed.

@example
(power-menu-list)
@end example"
  (let ((port (power-menu-port)))
    (for-each (lambda (row)
                (format port "~a~%" (power-menu-row-line row)))
              (power-menu-rows))
    (length (power-menu-rows))))

(define (power-menu-run label)
  "Run the row labelled @var{label}, and return its exit status.

A label no row carries runs nothing and answers 0: Rofi hands back whatever was
selected, and a row that is not in the table is a row this program never offered -
which is not a failure to report to a person whose menu already closed.
  "
  (let ((row (power-menu-row (or label ""))))
    (if row (command-run (third row)) 0)))

(define (main args)
  "Answer Rofi's script-mode question: list the rows, or run the one chosen.

@var{args} is @code{(command-line)}: Rofi passes the chosen row's label as the
first argument.  @env{ROFI_RETV} is unset (or @code{0}) when it wants the list and
@code{1} when the row was taken.

@example
(main '(\"heks-rofi-power-menu\" \"Suspend\"))
@end example"
  (let ((retv (or (getenv "ROFI_RETV") "0"))
        (label (and (pair? (cdr args)) (cadr args))))
    (cond
      [(string=? retv "0") (power-menu-list) (exit 0)]
      [(string=? retv "1") (exit (power-menu-run label))]
      [else (exit 0)])))

;;; power-menu.scm ends here
