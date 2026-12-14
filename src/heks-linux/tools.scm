;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The commands this project runs against itself, installed beside the dotfiles.
;;
;; `maak audit' works from a checkout and needs the checkout.  A pipeline, a CI
;; job and a bug report want the same answer from anywhere, under the name the
;; documentation uses: `heks-audit', `heks-pins', `heks-update',
;; `heks-describe', `heks-profile', `heks-users' and `heks-record-demo'.  So each
;; is a launcher that finds the source tree, gives Guile the modules, and hands
;; the arguments through.
;;
;; The launcher probes the plain `guile' once and falls back to the pinned
;; manifest shell: a machine that has the collection installed should start in a
;; fifth of a second, and a machine that does not should still start.  The probe
;; is a module load and nothing else - running the command twice to find out
;; whether it works is how an update becomes two updates.  Neither path writes
;; anything: `guix shell' on a realized manifest is a lookup, and
;; `--no-auto-compile' keeps Guile from writing a cache.
;;
;;; Code:

(define-module (heks-linux tools)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux prelude)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (heks-tools
            heks-tools-dir
            tool-launcher
            install-heks-tools))

(define s
  (scriba-auto-logger))

;; The seven programs, as (NAME MODULE).  `main` is the convention every module
;; here follows: it takes `(command-line)' and exits with its status.
(define heks-tools
  '((audit heks-linux audit)
    (pins heks-linux pins)
    (update heks-linux update)
    (describe heks-linux describe)
    (profile heks-linux profile-command)
    (users heks-linux users)
    ;; The demo GIF is recorded from a checkout rather than from a medium: the
    ;; palette switch it drives renders the tree's surfaces with `maak
    ;; install-theme' inside the checkout it was started from.
    (record-demo heks-linux record-demo)))

(define heks-tools-dir
  (make-parameter (format #f "~a/.local/bin" (or (getenv "HOME") "/tmp"))))

(define (tool-launcher name module)
  "Return one launcher script for @var{name} in @var{module}.

The launcher is @code{(heks-linux launcher)}'s: the @code{heks-*} commands and the
session's own programs - @command{heks-power} among them - are started the same
way, so there is one copy of the probe and one place to fix it.

@example
(tool-launcher \"audit\" \"heks-linux audit\")
@end example"
  (module-launcher (format #f "heks-~a" name) module))

(define (install-heks-tools)
  "Write the five launchers into @code{heks-tools-dir}, executable.

They are written through the same atomic writer as every dotfile here, so a
launcher being replaced while a pipeline runs it is either the old script or the
new one."
  (log-info s "Installing the heks commands")
  ;; A row is `(NAME heks-linux MODULE)`, so the module is everything after the
  ;; name: the launcher needs `(heks-linux audit)', and passing the second element
  ;; alone wrote `(@ (heks-linux) main)' into every script - a module that does
  ;; not exist, so every tool exited with a Guile error instead of running.
  (for-each (lambda (tool)
              (install-config-file! #:name (format #f "heks-~a" (first tool))
                                    #:dir (heks-tools-dir)
                                    #:contents (tool-launcher
                                                (first tool)
                                                (string-join
                                                 (map symbol->string (cdr tool))
                                                 " "))
                                    #:perms 493))
            heks-tools)
  (log-success s "Installed the heks commands"))

;;; tools.scm ends here
