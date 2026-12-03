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
;; The editor itself is the distribution's here.  heks-emacs' configuration wants
;; a modern Emacs, and @code{maak install-emacs} builds one from master for a
;; machine that wants everything the configuration can do; a machine that has
;; just been installed wants an editor that opens a window, and the
;; distribution's package is that in a minute rather than in an hour.  The build
;; installs into @file{/usr/local} and comes first on @code{PATH}, so the two do
;; not fight: @code{maak uninstall-emacs} is the way back.
;;
;; Nothing here is installed twice.  A machine that already has an @command{emacs}
;; keeps it - the check is @code{command -v}, not the package's name - so the
;; editor built from master is never shadowed by a second copy, and running this
;; again after the build adds nothing.

;;; Code:

(define-module (heks-linux shell)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux services)
  #:use-module (heks-linux validation)
  #:export (shell-emacs-package
            shell-checkouts
            shell-install-plan
            install-shell-emacs))

(define (shell-emacs-package)
  "Return the distribution package that provides a graphical Emacs.

Void's @code{emacs} is the GTK build and the only one it has.  Debian splits the
editor by toolkit and this is the one that draws a window: @code{emacs-nox} would
be an editor a keybinding cannot open, which is not what a configured editor is
for."
  (case (init-system)
    [(runit) "emacs"]
    [(systemd) "emacs-gtk"]
    [else (error "no Emacs package for this init system:" (init-system))]))

(define (shell-package-args)
  "Return the argument vector that installs Emacs with this machine's manager."
  (case (init-system)
    [(runit) (xbps-install-args (list (shell-emacs-package)))]
    [(systemd) (apt-install-args (list (shell-emacs-package)))]))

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

(define (shell-install-plan)
  "Return the commands that install the shell and the editor.

Three, in this order: the editor, when the machine does not have one; the shell
the keys and the bridges expect; and the editor's configuration.  The editor is
asked for by @code{command -v} rather than by a package name, because a machine
that built one from master has an editor already and a second copy in
@file{/usr/bin} would be the one behind it on @code{PATH}."
  (append (if (program-on-path? "emacs")
            '()
            (list (shell-package-args)))
          (map (lambda (entry)
                 (shell-checkout-args (car entry) (cdr entry)))
               '(("heks-bash" . "install-bash")
                 ("heks-emacs" . "install-emacs-config")))))

(define (install-shell-emacs)
  "Install and configure the shell and the editor this desktop is built around.

The distribution's Emacs when there is none, then heks-bash's own install - which
renders @file{~/.bashrc}, the completions and ble.sh's place in them - and then
heks-emacs', which writes @file{~/.emacs.d}.  Each is the project's task, run in
its own checkout: this module decides the order and says what a machine without
the checkout should do."
  (for-each (lambda (checkout)
              (unless (file-exists? (shell-checkout-directory checkout))
                (format (current-error-port)
                        "~a is not in ~a/Hacking: the installer's first item clones it~%"
                        checkout (or (getenv "HOME") "/home"))))
            (shell-checkouts))
  (for-each (lambda (argv)
              (run-package-command (car argv) (cdr argv)))
            (shell-install-plan)))

;;; shell.scm ends here
