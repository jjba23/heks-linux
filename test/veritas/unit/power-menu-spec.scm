;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux power-menu), the rows that end the session.
;;
;; The table used to live inside a rendered Bash script: a `printf` for the rows,
;; a `case` for the dispatch, and a test that could only read the text of both.
;; The cases here read the table, and the ones that matter most are about the
;; *encoding*: Rofi's script mode separates a row's fields with a NUL and an
;; icon's key from its name with 0x1f, and a row printed with a space instead is a
;; menu whose labels carry the icon's name.
;;
;; Running a row is asserted where a row is run: `rofi-spec` renders the program
;; Rofi calls, hands it each label, and reads the argv the stubs were given.

;;; Code:

(define-module (veritas unit power-menu-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux command)
  #:use-module (heks-linux power-menu)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 format)
  #:export (spec))

(define power-menu-test-suite
  (suite "power menu test suite"
    (test "The Menu Is A Table, In The Order A Person Reads It"
      (assert-equal #:expect '("Lock" "Log Out" "Suspend" "Hibernate"
                               "Reboot" "Shut Down")
        #:got (map first (power-menu-rows))
        #:name "Every way out of a session is a row, in order")
      (assert-equal #:expect '("system-lock-screen" "system-log-out"
                               "system-suspend" "system-hibernate"
                               "system-reboot" "system-shutdown")
        #:got (map second (power-menu-rows))
        #:name "And every row carries the icon Rofi draws beside it"))

    (test "Every Row Runs A Program This Tree Installs"
      ;; `systemctl' does not exist on Void, so a row that named it is a row that
      ;; fails silently on the distribution this tree is validated against.
      (assert-equal #:expect '()
        #:got (remove (lambda (argv)
                        (member (first argv) '("heks-power" "sh")))
                      (map third (power-menu-rows)))
        #:name "The ways out are heks-power's, and the lock row is a shell line")
      (assert-equal #:expect '("logout" "suspend" "hibernate" "reboot" "poweroff")
        #:got (map second (map third (cdr (power-menu-rows))))
        #:name "And each of them is a verb heks-power answers"))

    (test "The Lock Row Is The Command The Session's Key Runs"
      (assert-equal #:expect '("sh" "-c")
        #:got (take (power-menu-lock-argv) 2)
        #:name "It is a shell line, because it is a condition")
      (assert-true (not (eq? #f (string-contains
                                 (command-line-text (third (first (power-menu-rows))))
                                 "loka --lock")))
        #:name "The desktop's own lock screen is the first answer")
      (assert-true (not (eq? #f (string-contains
                                 (command-line-text (third (first (power-menu-rows))))
                                 "swaylock -f")))
        #:name "And a machine without it still locks"))

    (test "A Row Is Found By The Label Rofi Hands Back"
      (assert-equal #:expect "Suspend"
        #:got (first (power-menu-row "Suspend"))
        #:name "The label a person clicked names the row")
      (assert-true (not (power-menu-row "Frobnicate"))
        #:name "And a label the menu never offered is no row")
      (assert-equal #:expect 0
        #:got (power-menu-run "Frobnicate")
        #:name "Running a row this menu does not have runs nothing"))

    (test "A Row Reaches Rofi With Its Icon, Not With Its Icon's Name"
      (let ((line (power-menu-row-line (power-menu-row "Reboot"))))
        (assert-equal #:expect "Reboot"
          #:got (car (string-split line (integer->char 0)))
          #:name "The label is the first field, before the NUL")
        (assert-true (string-prefix? "icon" (second (string-split line (integer->char 0))))
          #:name "And the field after it is the icon key")
        (assert-equal #:expect "system-reboot"
          #:got (cadr (string-split (second (string-split line (integer->char 0)))
                                    (integer->char 31)))
          #:name "Whose value is separated from it by 0x1f")))

    (test "The Command Beside A Row Is The Line A Person Would Have Typed"
      (assert-equal #:expect "heks-power poweroff"
        #:got (power-menu-command (power-menu-row "Shut Down"))
        #:name "What the bar's system menu lists beside the label"))))

(define (spec)
  (veritas-run power-menu-test-suite))
