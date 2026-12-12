;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-power}: the session's way out, on either init system.
;;
;; One question, one answer, and it took a report to find out it is not one line
;; of shell.  @command{loginctl} is the right first answer under both init
;; systems - Void's elogind and systemd's logind both provide it - but elogind
;; does not reboot the machine itself, it runs the distribution's @command{reboot},
;; and a session that cannot ask elogind (no seat, no session id, a policy that
;; says no) is left with nothing: the plain binary needs root, and a menu row that
;; fails silently is a row somebody clicks twice.
;;
;; So the order is the machine's, narrowest first - the session manager, the init
;; system's own client, then the distribution's tool through the elevation command
;; with no prompt, because nobody can answer one from a menu - and this module is
;; that order, as a list of argv.  Every surface that ends a session runs it: the
;; session menu, the launcher's fallback menu and whatever a person types.
;;
;; @code{lock} is the same shape for the other question a session asks: the
;; desktop's own lock screen first, and the distribution's for a machine that
;; never built this tree's packages.  It lives here rather than in the string a
;; keybinding used to carry, so the menu row and the key cannot name different
;; programs and a machine with neither says so.
;;
;; What it replaces was a shell `case' of six `|| exit 0' lines, where the order
;; was the order of the text and the only test that could read it was a substring.
;; A row here is an attempt, the attempts are a list, and the spec runs them
;; against stubs that record the argument vector they were handed.

;;; Code:

(define-module (heks-linux power)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (power-verbs
            power-verb?
            power-attempts
            power-logout-attempts
            power-lock-attempts
            power-succeeds?
            main))

;; ===========================================
;; What a verb is, and what asks for it
;; ===========================================

(define (power-verbs)
  "Return every verb the machine answers to, in the order a menu lists them.

@code{logout} and @code{lock} are not among them: neither ends the machine, and
each asks a different question - a session's own list, or the lock screens this
machine has - so each has an answer of its own.

@example
(power-verbs)
@result{} (\"poweroff\" \"reboot\" \"suspend\" \"hibernate\")
@end example"
  '("poweroff" "reboot" "suspend" "hibernate"))

(define (power-verb? verb)
  "Return @code{#t} when @var{verb} is one the machine answers to.

@example
(power-verb? \"reboot\")
@result{} #t
@end example"
  (and (member verb (power-verbs)) #t))

(define (power-attempts verb)
  "Return the argument vectors that ask for @var{verb}, in the order to try them.

The session manager first: it answers for an active session without a password,
and it keeps the session's own policy - inhibitors, a pending lock - in the way of
a hasty reboot.  Then the init system's client, which is the second answer for a
systemd session whose bus is in the way and one failure on Void.  Then the
distribution's own tool, which needs root: @code{-n} is what keeps a menu row from
hanging on a prompt nobody is watching for.

@example
(power-attempts \"suspend\")
@result{} ((\"loginctl\" \"suspend\") (\"systemctl\" \"suspend\")
    (\"sudo\" \"-n\" \"suspend\") (\"doas\" \"-n\" \"suspend\"))
@end example"
  (list (list "loginctl" verb)
        (list "systemctl" verb)
        (list "sudo" "-n" verb)
        (list "doas" "-n" verb)))

(define (power-logout-attempts session-id user)
  "Return the argument vectors that end a session for @var{user}, in order.

The session manager ends it when it has the id; the account's own sessions are
what is left when it does not.  A session with neither logind nor elogind still
has its compositor's own exit verb - niri's on the tiling session, labwc's on the
floating one - and asking the compositor is what signalling a guessed process
would have been, without the guess.

@example
(power-logout-attempts \"7\" \"joe\")
@result{} ((\"loginctl\" \"terminate-session\" \"7\") ...)
@end example"
  (list (list "loginctl" "terminate-session" (or session-id ""))
        (list "loginctl" "terminate-user" (or user ""))
        (list "niri" "msg" "action" "quit")
        (list "labwc" "--exit")))

(define (power-lock-attempts)
  "Return the argument vectors that lock every output, in the order to try them.

The desktop's own lock screen first: @command{loka} takes the compositor's lock
and verifies the password through PAM.  Then @command{swaylock}, which both
distributions carry, for a machine that never built this tree's packages.  A
machine with neither says so rather than leaving the screen open, which is the
failure this list exists to make visible.

@example
(power-lock-attempts)
@result{} ((\"loka\" \"--lock\") (\"swaylock\" \"-f\"))
@end example"
  (list (list "loka" "--lock")
        (list "swaylock" "-f")))

(define (power-succeeds? attempts)
  "Return @code{#t} when one of @var{attempts} was performed, and stop there.

Each attempt is run until one answers zero: asking the rest after a success is a
reboot on a machine whose @command{systemctl} half-succeeds after
@command{loginctl} refused.  What an attempt prints is not the answer - the exit
status is - and its standard error is dropped, because a probe that is expected to
fail on a machine that has one of the four tools must not print into the session.

@example
(power-succeeds? '((\"true\")))
@result{} #t
@end example"
  (and (any (lambda (argv) (zero? (car (command-capture argv)))) attempts) #t))

;; ===========================================
;; The program
;; ===========================================

(define power-message-port
  (make-parameter (current-error-port)))

(define (power-say text)
  "Write @var{text} and a newline to the program's message port."
  (format (power-message-port) "heks-power: ~a~%" text))

(define (power-perform attempts failure)
  "Perform the first of @var{attempts} that the machine accepts, and answer a status.

Zero is a verb that was performed; 1 is one that nothing answered, and it is said
with @var{failure} - which is the sentence a person who clicked a menu row needs,
not a silent exit.
  "
  (if (power-succeeds? attempts)
    0
    (begin (power-say failure) 1)))

(define (main args)
  "Leave the session, lock it, or end the machine, the way @var{args} asks, and exit.

@var{args} is @code{(command-line)}: its first element is the program's own name,
so the verb is the second.  Exit status 0 is a verb that was performed, 1 one that
nothing answered, and 2 a verb this machine does not have - which is said out loud
rather than exiting quietly, because the failure this program exists for is a menu
row that nothing answers.

The exit is here rather than in the launcher because it is what the program is
for: every module this project starts through a launcher ends its own @code{main}
with @code{exit}, so the argv shape of the two is one convention.
  "
  (let* ((verb (and (pair? (cdr args)) (cadr args)))
         (session (getenv "XDG_SESSION_ID"))
         (user (getenv "USER")))
    (cond
      [(string=? (or verb "") "logout")
       (exit (power-perform
              (power-logout-attempts session user)
              "logout did not happen: loginctl and the compositor refused"))]
      [(string=? (or verb "") "lock")
       (exit (power-perform
              (power-lock-attempts)
              "lock did not happen: loka and swaylock both refused"))]
      [(power-verb? verb)
       (exit (power-perform
              (power-attempts verb)
              (format #f "~a did not happen: loginctl, systemctl and elevation all refused"
                      verb)))]
      [else
        (power-say "poweroff, reboot, suspend, hibernate, logout or lock")
        (exit 2)])))

;;; power.scm ends here
