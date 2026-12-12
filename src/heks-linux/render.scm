;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-render}: the desktop's files, rendered on demand.
;;
;; The live medium has no rendered desktop until this runs, and an installed
;; system whose channel pin moved, whose home was lost or whose palette switch
;; went wrong runs the same command.  What it is, is a list: eight tasks in the
;; order they have to happen, each one in its own checkout, each one run as the
;; account the files belong to and never as root.
;;
;; The list is the program.  It used to be eight `runuser ... bash -lc 'cd ... &&
;; maak ...' lines inside a rendered script, where the order was implicit in the
;; text and the two steps that are allowed to fail were an `|| echo' after a
;; backslash.  A row is `(@var{checkout} @var{task} @var{fatal?})` here, and the
;; spec reads the order and the flags as data.
;;
;; The login shell is load-bearing and stays: ~maak home-reconfigure~ runs the
;; manifest's shell, so it needs the account's own ~guix~ on @env{PATH}, and that
;; comes from the account's profile.  It is given the command as arguments -
;; @code{bash -lc 'exec "$@@"' bash maak -C ...} - so nothing here is a shell word
;; assembled out of data.

;;; Code:

(define-module (heks-linux render)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (render-steps
            render-checkout-dir
            render-argument-vector
            render-plan
            render-hacking-dir
            render-switch-user
            render-runner
            render-default-user
            render-require-root?
            render-account-exists?
            render-message-port
            render-running-as-root?
            render-account
            render-main))

;; ===========================================
;; What rendering is
;; ===========================================

;; The directory under the account's home that holds the checkouts, and the two
;; programs a step is run through.  Parameters, because a case plays a machine
;; whose checkout lives somewhere else and whose task runner is a stub.
(define render-hacking-dir
  (make-parameter "Hacking"))

(define render-switch-user
  (make-parameter "runuser"))

(define render-runner
  (make-parameter "maak"))

(define (render-steps)
  "Return what rendering does, in the order it has to happen.

Each step is @code{(@var{checkout} @var{task} @var{fatal?})}: the project in the
account's @file{~/Hacking}, the task runner task that renders it, and whether a
failure stops the rest.  The two that do not are the ones that need the network
for something the desktop can live without for a day - the three faces and the
store's development tooling - and a render that stopped at a font download would
leave a machine with no desktop at all.

The order is the one the shell script had, and it is not arbitrary: ble.sh is
installed before the configuration that loads it, or every session opens on a
missing file.

@example
(render-steps)
@result{} ((\"heks-linux\" \"home-reconfigure\" #t) ...)
@end example"
  '(("heks-linux" "home-reconfigure" #t)
    ("heks-bash" "install-ble-sh" #t)
    ("heks-bash" "install-bash" #t)
    ("heks-linux" "install-icon-files" #t)
    ("heks-linux" "install-font-files" #f)
    ("heks-linux" "install-wallpaper-files" #t)
    ("heks-emacs" "install-emacs-config" #t)
    ("heks-linux" "install-nix-packages" #f)))

(define (render-checkout-dir user checkout)
  "Return @var{checkout}'s directory in @var{user}'s home.

@example
(render-checkout-dir \"heks\" \"heks-bash\")
@result{} \"/home/heks/Hacking/heks-bash\"
@end example"
  (format #f "/home/~a/~a/~a" user (render-hacking-dir) checkout))

(define (render-argument-vector user step)
  "Return the argv that runs one @var{step} of the render as @var{user}.

The task runner takes the directory itself - @option{-C} - so the checkout is an
argument and not a @code{cd}.  @command{bash} is there for the login profile the
account's own @command{guix} lives in, and it is handed @code{exec \"$@@\"}: the
words after it are the command, and the shell never reads one of them.

@example
(render-argument-vector \"heks\" '(\"heks-bash\" \"install-bash\" #t))
@result{} (\"runuser\" \"-u\" \"heks\" \"--\" \"bash\" \"-lc\" \"exec \\\"$@@\\\"\"
    \"bash\" \"maak\" \"-C\" \"/home/heks/Hacking/heks-bash\" \"install-bash\")
@end example"
  (list (render-switch-user) "-u" user "--" "bash" "-lc" "exec \"$@\""
        "bash" (render-runner)
        "-C" (render-checkout-dir user (first step))
        (second step)))

(define (render-plan user)
  "Return every step of the render as @code{(@var{argv} . @var{fatal?})}, in order.

@example
(render-plan \"heks\")
@end example"
  (map (lambda (step)
         (cons (render-argument-vector user step) (third step)))
       (render-steps)))

;; ===========================================
;; Running it
;; ===========================================

;; A case plays a machine that is not root, whose account exists and whose home
;; is somewhere else.  Both questions are parameters for that reason: they are
;; the two facts `render-main' cannot read from a table, and a suite that needed
;; root and a real account would be a suite nobody runs.
(define render-require-root?
  (make-parameter #t))

(define render-account-exists?
  (make-parameter (lambda (user)
                    (command-output (list "id" "-u" user)))))

(define render-message-port
  (make-parameter (current-error-port)))

;; The account the image was built for.  It is a parameter rather than a constant
;; because the Debian medium builds its own, and because a case names one.
(define render-default-user
  (make-parameter "heks"))

(define (render-running-as-root?)
  "Return @code{#t} when this process may write another account's home."
  (zero? (getuid)))

(define (render-account)
  "Return the account to render for: the first argument, or the image's own.

A program's first argument is the account, because @command{heks-install} renames
the image's account to the name its person chose: the paths a render writes have
to name the account that is there now.

@example
(render-account)
@result{} \"heks\"
@end example"
  (let ((arguments (command-line)))
    (if (pair? (cdr arguments)) (second arguments) (render-default-user))))

(define* (render-main #:key user)
  "Render the desktop for @var{user}, or for the account named on the command line.

The argument is what a case needs and nothing else does: the program the medium
runs reads its account from its own command line.

A step that is not fatal says so and the render goes on; one that is stops it with
exit status 1, because a desktop rendered halfway is a machine that looks
installed and behaves like none of it.

@example
(render-main)
@end example"
  (let* ((account (or user (render-account)))
         (port (render-message-port)))
    (when (and (render-require-root?) (not (render-running-as-root?)))
      (format port "heks-render renders another user's home: run it as root~%")
      (exit 1))
    (unless ((render-account-exists?) account)
      (format port "no such account: ~a~%" account)
      (exit 1))
    (let loop ((plan (render-plan account)))
      (if (null? plan)
        (begin
          (format port "Heks GNU/Linux is rendered: log out and back in to see it.~%")
          0)
        (let ((argv (caar plan))
              (fatal? (cdar plan)))
          (if (zero? (command-run argv))
            (loop (cdr plan))
            (begin
              (format port "~a did not finish: run it again with~%  ~a~%"
                      (last argv) (command-line-text argv))
              (if fatal? 1 (loop (cdr plan))))))))))

;;; render.scm ends here
