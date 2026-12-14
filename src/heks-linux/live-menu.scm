;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The medium's one window: the menu on its second console.
;;
;; The live medium draws the installer on tty1 and this on tty2, inside a
;; compositor with one terminal in it.  It is not the desktop the medium
;; installs - that is rendered on the machine that keeps it, after the disk is
;; written - so a session on the medium would be a black screen with a login box
;; on it.  A window listing the few things a person came here to do is what the
;; medium can honestly show.
;;
;; The table below is the whole of it: a row is a tag, the sentence the menu shows
;; and the command the tag runs.  It used to be a shell `case' inside a rendered
;; script, where a row was three words in different places; here a row is a list,
;; `(heks-linux dialog)' draws it, and `(heks-linux command)' runs what it names.
;;
;; Every choice that ends returns to the menu, because Cancel is how a person says
;; "not that one" and a closed window would take the rest of the menu with it.

;;; Code:

(define-module (heks-linux live-menu)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (heks-linux dialog)
  #:export (live-menu-rows
            live-menu-prompt
            live-menu-title
            live-menu-command
            live-menu-console
            live-menu-account
            live-menu-installer
            live-menu-help
            live-menu-install-record
            live-menu-install-failed
            live-menu-once
            live-menu-main))

;; ===========================================
;; What the window offers
;; ===========================================

;; The rows, in the order a person reads them.  A tag is what a choice is called
;; in the record and in the code; the sentence is what the window says.
(define (live-menu-rows)
  "Return the rows the medium's window offers, as @code{(@var{tag} . @var{label})}.

@example
(live-menu-rows)
@result{} ((\"install\" . \"Erase a disk and install Heks GNU/Linux\") ...)
@end example"
  (list (cons "install" "Erase a disk and install Heks GNU/Linux")
        ;; The medium carries the desktop's files and a prompt that logs in to a
        ;; session with them, on a console of its own: the window is tty2 and
        ;; that console is `live-menu-console', so the row is one console away
        ;; and not a mystery.
        (cons "session" (format #f "Look at the desktop: a session on console ~a"
                                (live-menu-console)))
        (cons "terminal" "A shell in the live system")
        (cons "quickstart" "What this medium is, and what it asks")
        (cons "poweroff" "Power the machine off")
        (cons "exit" "Close this window")))

(define (live-menu-prompt)
  "Return the sentence the menu opens with.

It says the two things a person can do before choosing: put the desktop on a
disk, or look at it on the console the prompt logging in to it is on.

@example
(live-menu-prompt)
@end example"
  (format #f "This medium puts the desktop on a disk, and carries the desktop's own
files: console ~a is a login prompt for a session with them.

Everything here is to install it - take your time."
          (live-menu-console)))

(define* (live-menu-title #:optional (version #f))
  "Return the title the window wears, naming @var{version} when it is given.

@example
(live-menu-title \"10.7.0\")
@result{} \"Heks GNU/Linux 10.7.0\"
@end example"
  (if version
    (format #f "Heks GNU/Linux ~a" version)
    "Heks GNU/Linux"))

;; The medium's own account and the record the wizard writes: both belong to the
;; medium, and both are parameters because a case plays a machine that has neither.
(define live-menu-account
  (make-parameter "anon"))

;; The virtual terminal the desktop's login prompt draws on: the medium gives it
;; one of its own (`image-live-greeter-vt'), and the launcher hands it over rather
;; than this module knowing the number.
(define live-menu-console
  (make-parameter "7"))

(define live-menu-install-record
  (make-parameter "/var/log/heks-install.log"))

;; The two programs a case runs, by name.  A row that runs one of them is what the
;; suite is about, and a test machine's stub is named by an absolute path here
;; rather than by putting the whole process's PATH in front of something.
(define live-menu-installer
  (make-parameter "heks-install"))

(define live-menu-help
  (make-parameter "heks-help"))

(define (live-menu-command tag)
  "Return the argv the row @var{tag} runs, or @code{#f} when it needs none.

The shell and the quickstart are run as the medium's own account, because what
they print and where they write belong to it.  @code{exit} names no program: it
is the window closing, which the caller does.

@example
(live-menu-command \"terminal\")
@result{} (\"runuser\" \"-u\" \"anon\" \"--\" \"bash\" \"-l\")
@end example"
  (case (string->symbol (or tag ""))
    [(install) (list (live-menu-installer))]
    [(session) (list "chvt" (live-menu-console))]
    [(terminal) (list "runuser" "-u" (live-menu-account) "--" "bash" "-l")]
    [(quickstart) (list (live-menu-help))]
    [(poweroff) (list "poweroff")]
    [else #f]))

(define (live-menu-install-failed)
  "Return the message the window shows when the install did not finish.

The wizard says so on the console the compositor is covering, so this window -
which draws over it - says so too, and names the record.  A menu that silently
redrew would look like an install that was cancelled, and the difference is the
log.

@example
(live-menu-install-failed)
@end example"
  (format #f "The install stopped before it finished.

The whole record is ~a: read it with less, then run the
install again."
          (live-menu-install-record)))

;; ===========================================
;; Driving it
;; ===========================================

(define* (live-menu-once dialog #:key (version #f))
  "Draw the menu once, act on the answer, and answer @code{'again} or @code{'leave}.

One pass and no loop, so a case can drive the window one choice at a time: what a
row runs, and what the window says when it did not work, are the two things worth
asserting, and neither needs a session.

A failed install is a message and then the menu again; a failed shell is nothing
at all, because a shell that exits is a shell somebody finished.
  "
  (let ((chosen (dialog-menu dialog
                             (live-menu-title version)
                             (live-menu-prompt)
                             (live-menu-rows))))
    (if chosen
      (case (string->symbol chosen)
        [(exit) 'leave]
        [(install)
         (unless (zero? (command-run (live-menu-command chosen)))
           (dialog-msg dialog (live-menu-title version)
                       (live-menu-install-failed)))
         'again]
        [else
          (let ((command (live-menu-command chosen)))
            (when command
              (command-run command)))
          'again])
      ;; Cancel and Escape are how a person closes the window: nothing runs, and
      ;; nothing is said about it.
      'leave)))

(define* (live-menu-main #:key (theme #f) (version #f) (console "7"))
  "Draw the medium's window until a choice closes it.

@var{theme} is the palette the medium ships, or @code{#f} for @command{dialog}'s
own colours; @var{version} names the medium in the title; @var{console} is the
virtual terminal the session's login prompt draws on, which the row that looks at
the desktop switches to.  The window is the medium's alone - an installed machine
renders a desktop instead - so nothing here reaches a disk.

@example
(live-menu-main #:version \"10.7.0\")
@end example"
  (live-menu-console console)
  (let ((dialog (make-dialog #:backtitle (live-menu-title version)
                             #:theme (and theme (file-exists? theme) theme))))
    (let loop ((running #t))
      (when running
        (loop (eq? (live-menu-once dialog #:version version) 'again))))))

;;; live-menu.scm ends here
