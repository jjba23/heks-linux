;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The shell and the editor, which are two checkouts of their own.
;;
;; @file{~/.bashrc} is heks-bash's and @file{~/.emacs.d} is heks-emacs': each
;; project renders what it carries, and neither belongs in this tree.  What this
;; module is, is the step that makes them arrive on a machine somebody has just
;; installed - the two checkouts are in @file{~/Hacking} (the medium carries them
;; and the wizard updates them), and each has a task of its own that installs
;; what it has.
;;
;; The editor is GNU Emacs built from its own master branch, everywhere: both
;; media build it into their payloads, @code{maak install-emacs} builds it on a
;; machine that has none, and this module builds it the same way - with the same
;; script, the same flags and the same prefix - when a machine turns out to have
;; no @command{emacs} at all.  A distribution's release is not the editor this
;; configuration is written for, and a machine with two editors on it is a
;; machine where the one the keys open is whichever @file{/usr/local} did not
;; win.
;;
;; Nothing here is installed twice.  The build installs into @file{/usr/local},
;; which is ahead of the distribution's @file{/usr/bin} on a Heks session's
;; @code{PATH}; the check is @code{command -v}, so a machine that already has an
;; editor - the medium's build, or one built by hand - keeps exactly it, and
;; running this again adds nothing.

;;; Code:

(define-module (heks-linux shell)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux validation)
  #:export (shell-checkouts
            shell-install-plan
            install-shell-emacs))

(define (shell-checkouts)
  "Return the two checkouts the shell and the editor are installed from."
  '("heks-bash" "heks-emacs"))

(define (shell-checkout-directory checkout)
  "Return @var{checkout}'s directory in the account's home."
  (format #f "~a/Hacking/~a" (or (getenv "HOME") "/home") checkout))

(define* (shell-checkout-args checkout task)
  "Return the argument vector that runs @var{task} in @var{checkout}.

The task runner takes the directory itself, so nothing here is a shell line: a
path is one argument, and the task that installs the shell is the checkout's own
and not a copy of it."
  (list "maak" "-C" (shell-checkout-directory checkout) task))

(define (shell-editor-args)
  "Return the argument vector that builds the editor this tree uses.

The recipe is @code{(heks-linux emacs)}'s script - the one both media ran to
build the editor in their payloads, and the one an installed machine keeps - so a
machine with no editor gets the same editor as every other machine, not a
distribution's release of it."
  (list "bash" (emacs-build-script-path) "build"))

(define (shell-install-plan)
  "Return the commands that install the shell and the editor.

Four, in this order: the editor, when the machine does not have one; ble.sh,
which the shell's configuration reads; the shell the keys and the bridges
expect; and the editor's configuration.  The editor is asked for by @code{command
-v} rather than by a package name, because the build installs into
@file{/usr/local} and a second copy in @file{/usr/bin} would be the one behind it
on @code{PATH}.

ble.sh comes before the configuration that sources it and not after: heks-bash
renders a @file{~/.bashrc} with a line that loads @file{~/.local/share/blesh},
and a shell installed the other way round opens every session with a missing
file until somebody runs the other task.  It is the one step here that fetches -
the line editor is pinned to a commit and built where it lands - so a machine
without a network gets a line in the log rather than a shell that cannot start."
  (append (if (program-on-path? "emacs")
            '()
            (list (shell-editor-args)))
          (map (lambda (entry)
                 (shell-checkout-args (car entry) (cdr entry)))
               '(("heks-bash" . "install-ble-sh")
                 ("heks-bash" . "install-bash")
                 ("heks-emacs" . "install-emacs-config")))))

(define (shell-checkout-update checkout)
  "Fast-forward @var{checkout} to what its upstream has.

The tasks this module runs are the checkout's own, so a checkout the medium
carried is a checkout whose task list is as old as the medium: the machine that
needs `install-ble-sh' is exactly the one that has never heard of it.  A pull
that cannot happen - no network, a tree somebody edited - is a line and not a
failure: the copy that is there is the one the tasks below run."
  (run-package-command
   "git" (list "-C" (shell-checkout-directory checkout) "pull" "--ff-only")))

(define (install-shell-emacs)
  "Install and configure the shell and the editor this desktop is built around.

GNU Emacs from master when the machine has no editor at all - the payloads carry
one, so this is the machine that was built by hand or whose @file{/usr/local} was
replaced - then ble.sh, which the shell's configuration reads, then heks-bash's
own install, which renders @file{~/.bashrc}, the completions and ble.sh's place
in them, and then heks-emacs', which writes @file{~/.emacs.d}.  Each is the
project's task, run in its own checkout: this module decides the order and says
what a machine without the checkout should do.

Both checkouts are fast-forwarded first, and for the same reason: a task is only
in a checkout new enough to carry it."
  (for-each (lambda (checkout)
              (unless (file-exists? (shell-checkout-directory checkout))
                (format (current-error-port)
                        "~a is not in ~a/Hacking: the installer's first item clones it~%"
                        checkout (or (getenv "HOME") "/home"))))
            (shell-checkouts))
  (unless (program-on-path? "emacs")
    ;; The script is what runs the build, and a machine that has never built this
    ;; editor has not got it yet: writing it first is what makes the command in
    ;; the log the command that finishes the job.
    (install-emacs-build-script)
    (format #t "\nno editor on PATH: building GNU Emacs from master (about an hour)\n"))
  (for-each shell-checkout-update (shell-checkouts))
  (for-each (lambda (argv)
              (run-package-command (car argv) (cdr argv)))
            (shell-install-plan)))

;;; shell.scm ends here
