;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; One program, in a sandbox, with the paths its profile grants.
;;
;; The tree configures three kinds of isolation and none of them is this one.
;; `distrobox.scm' builds one box that shares the home directory, the session bus
;; and the uid, which is a foreign distribution rather than a boundary;
;; `containers.scm' writes a podman policy that accepts anything, on purpose; and
;; a Flatpak's permissions are its own manifest's until #20 says otherwise.  So
;; "run *this* program with *these* files" had no answer, and an agent handed a
;; prompt could read every file its user could.
;;
;; The backend is `bubblewrap', and that is a decision rather than an assumption:
;;
;; - `bubblewrap' gives a mount namespace: `--ro-bind' the whole filesystem
;;   read-only, `--bind' a grant read-write, `--unshare-net' for a program that
;;   may not reach the network.  It costs one package on each target the tree
;;   supports - xbps, apt and zypper all carry it - and it needs unprivileged user
;;   namespaces, which the distribution enables.
;; - `landlock' would need no package at all: the kernel applies per-path rights
;;   to the process before `exec'.  It gives no network isolation and Guile ships
;;   no binding, so this tree would reach it through FFI.
;; - `systemd-run --user' hardens what systemd already runs, which is Debian and
;;   not Void, where the session is runit.
;;
;; What the runner does not isolate, and says so in @file{docs/sandbox.org}: the
;; compositor socket and the display, so a sandboxed program can still paste into
;; a window, and the session bus, so it can still start a service.  Path grants
;; are the request; a seccomp policy or a session-wide boundary is a different
;; project with a much larger failure surface.
;;
;; A profile is a record and the runner is a program of this module, so a machine
;; edits its grants in @file{$XDG_CONFIG_HOME/heks-linux/sandbox-settings.scm} and
;; nothing is sandboxed behind a person's back: the default list is empty.

;;; Code:

(define-module (heks-linux sandbox)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (sandbox-profile
            sandbox-profile?
            sandbox-profile-name?
            sandbox-profile-name
            sandbox-profile-command
            sandbox-profile-read-only
            sandbox-profile-read-write
            sandbox-profile-network?
            sandbox-profile-named
            sandbox-profile-expression
            sandbox-profiles-expression
            sandbox-profiles
            sandbox-backend
            sandbox-port
            sandbox-home
            sandbox-script-dir
            sandbox-script-filename
            sandbox-expand-home
            sandbox-mounts
            sandbox-argv
            sandbox-usage
            sandbox-main
            sandbox-config
            install-sandbox-config
            install-sandbox))

(define s
  (scriba-auto-logger))

;; --- A profile ---

(define-record-type <sandbox-profile>
  (%sandbox-profile name command read-only read-write network?)
  sandbox-profile?
  (name sandbox-profile-name)
  (command sandbox-profile-command)
  (read-only sandbox-profile-read-only)
  (read-write sandbox-profile-read-write)
  (network? sandbox-profile-network?))

(define (sandbox-profile-name? name)
  "Return @code{#t} when @var{name} can be a profile name.

A name is a symbol of lower-case ASCII letters, digits and dashes, because it
reaches the runner as a shell @code{case} pattern and as the word a person types:
a space, a quote or a glob in it would change the runner rather than select from
it, and a settings file is data from the machine.

@example
(sandbox-profile-name? 'browser)
@result{} #t
@end example"
  (and (symbol? name)
    (let ((text (symbol->string name)))
      (and (not (string-null? text))
        (every (lambda (character)
                 (memv character
                       (string->list
                        "abcdefghijklmnopqrstuvwxyz0123456789-")))
               (string->list text))))))

(define* (sandbox-profile name
                          #:key
                          command
                          (read-only '())
                          (read-write '())
                          (network? #t))
  "Return a sandbox profile called @var{name} for the program @var{command}.

@var{read-only} and @var{read-write} are the paths the program may reach, written
the way a person writes them - @code{$HOME/Documents}, @code{~/Downloads} - and
expanded against the machine's own home when the program runs.  Everything outside
them is read-only, and @var{network?} is whether the program keeps the network:
@code{#f} adds @code{--unshare-net}.

@example
(sandbox-profile 'browser
                 #:command \"chromium\"
                 #:read-only '(\"$HOME/Documents\")
                 #:read-write '(\"$HOME/Downloads\")
                 #:network? #t)
@end example"
  (unless (sandbox-profile-name? name)
    (error "sandbox-profile: not a profile name:" name))
  (unless (and (string? command) (not (string-null? command)))
    (error "sandbox-profile: a profile needs a program to run:" name))
  (%sandbox-profile name command read-only read-write network?))

;; The profiles a machine declares.  Empty, and that is the default on purpose: a
;; program started under a boundary nobody asked for is a program that breaks in
;; a way its user cannot explain, and this tree's rule is that a machine opts in.
;; A machine fills it from @file{sandbox-settings.scm}.  Parameters cannot carry
;; docstrings, so the record's is above and this one's is here.
(define sandbox-profiles
  (make-parameter '()))

;; The home a grant's `$HOME' or `~/' is written out against, and the directory
;; the runner is installed into.  Parameters so a render for another machine - or
;; a spec - can name them; both default to this machine's own.
(define sandbox-home
  (make-parameter (or (getenv "HOME") "/tmp")))

(define sandbox-script-dir
  (make-parameter (format #f "~a/.local/bin" (or (getenv "HOME") "/tmp"))))

(define sandbox-script-filename
  (make-parameter "heks-sandbox"))

;; --- The runner ---

(define (sandbox-expand-home path)
  "Return @var{path} with its leading @code{$HOME} or @code{~/} written out.

The program runs on the machine whose boundary it draws, so the home a grant names
is that machine's home.  Written out here, the path reaches the backend as one
absolute word that names nothing else."
  (let ((home (sandbox-home)))
    (cond
      [(string-prefix? "$HOME" path) (string-append home (substring path 5))]
      [(string-prefix? "~/" path) (string-append home (substring path 1))]
      [(string=? "~" path) home]
      [else path])))

(define (sandbox-profile-expression profile)
  "Return @var{profile} as the Scheme that declares it again in a launcher.

The grants travel as the profile wrote them - @code{$HOME/Documents} - because the
program that runs on the machine expands them against its own home, which is the
one the boundary is drawn on.
  "
  (format #f
          "(sandbox-profile '~a #:command ~s #:read-only '~s ~
#:read-write '~s #:network? ~s)"
          (sandbox-profile-name profile)
          (sandbox-profile-command profile)
          (sandbox-profile-read-only profile)
          (sandbox-profile-read-write profile)
          (sandbox-profile-network? profile)))

(define (sandbox-profiles-expression profiles)
  "Return @var{profiles} as the Scheme that declares them again in a launcher."
  (if (null? profiles)
    "'()"
    (format #f "(list ~a)"
            (string-join (map sandbox-profile-expression profiles) " "))))

(define (sandbox-profile-named profiles name)
  "Return the profile of @var{profiles} called @var{name}, or @code{#f}.

@var{name} is the word a person typed, and a profile name is a symbol, so the
comparison is of the two written forms.

@example
(sandbox-profile-named (sandbox-profiles) \"browser\")
@end example"
  (find (lambda (profile)
          (string=? name (symbol->string (sandbox-profile-name profile))))
        profiles))

;; ===========================================
;; The boundary, as an argument vector
;; ===========================================

;; The backend, which is the one package this boundary costs: xbps, apt and
;; zypper all carry bubblewrap, and it needs unprivileged user namespaces, which
;; the distributions this tree supports enable.
(define sandbox-backend
  (make-parameter "bwrap"))

(define sandbox-port
  (make-parameter (current-output-port)))

(define (sandbox-mounts profile)
  "Return the mounts @var{profile} asks for, as @command{bwrap} arguments.

Everything is mounted read-only first, and the grants go over it: the writable
ones before the read-only ones, because a later mount hides an earlier one - the
other order leaves @code{$HOME/Documents} writable under a writable home, which
is what the page promises it is not.  @file{/dev}, @file{/proc} and @file{/tmp}
are the three a program needs to start at all, and @file{/tmp} is a tmpfs so two
sandboxes cannot read each other's scratch files.

@example
(sandbox-mounts (sandbox-profile 'browser #:command \"chromium\"))
@end example"
  (let ((read-only (map (lambda (path)
                          (list "--ro-bind"
                                (sandbox-expand-home path)
                                (sandbox-expand-home path)))
                        (sandbox-profile-read-only profile)))
        (read-write (map (lambda (path)
                           (list "--bind"
                                 (sandbox-expand-home path)
                                 (sandbox-expand-home path)))
                         (sandbox-profile-read-write profile))))
    (append (list "--ro-bind" "/" "/"
                  "--dev-bind" "/dev" "/dev"
                  "--proc" "/proc"
                  "--tmpfs" "/tmp")
            (apply append read-write)
            (apply append read-only)
            (if (sandbox-profile-network? profile)
              '()
              (list "--unshare-net")))))

(define* (sandbox-argv profile args #:key (backend (sandbox-backend)))
  "Return the command that runs @var{profile} on @var{args}, inside its boundary.

The backend is the last thing to run, so nothing of this tree is left behind the
program: @var{args} are the program's own, after its name.

@example
(sandbox-argv (sandbox-profile 'browser #:command \"chromium\")
              '(\"--incognito\"))
@end example"
  (cons backend
        (append (sandbox-mounts profile)
                (list (sandbox-profile-command profile))
                args)))

;; ===========================================
;; The program
;; ===========================================

(define (sandbox-usage)
  "Return the program's usage text, as the lines to print."
  (list "usage: heks-sandbox PROFILE"
        "       heks-sandbox --list"))

(define* (sandbox-main args #:key (profiles (sandbox-profiles))
                       (backend (sandbox-backend))
                       (port (sandbox-port))
                       (error-port (current-error-port)))
  "Answer the runner's questions and exit.

@var{args} is @code{(command-line)}.  No argument is how a person asks what the
program does; @option{--list} is how a page and a person ask which profiles this
machine declared; anything else is the name of one, followed by the program's own
arguments.

@var{profiles} and @var{backend} are rendered into the launcher, because the
program that runs on the machine cannot read this module's settings.

A profile whose program is not installed is refused instead of started
half-sandboxed, and an unknown profile is a usage error: neither leaves the
backend running behind a program nobody asked for.

@example
(sandbox-main '(\"heks-sandbox\" \"browser\"))
@end example"
  (cond
    [(null? (cdr args))
     (for-each (lambda (line) (format error-port "~a~%" line))
               (sandbox-usage))
     (exit 2)]
    [(string=? "--list" (cadr args))
     (for-each (lambda (profile)
                 (format port "~a~%" (sandbox-profile-name profile)))
               profiles)
     (exit 0)]
    [else
      (let ((profile (sandbox-profile-named profiles (cadr args))))
        (unless profile
          (format error-port "heks-sandbox: no profile named ~a~%" (cadr args))
          (exit 2))
        (let ((program (sandbox-profile-command profile)))
          (unless (command-on-path? program)
            (format error-port "heks-sandbox: ~a is not installed~%" program)
            (exit 1)))
        (exit (command-run (sandbox-argv profile (cddr args) #:backend backend))))]))

(define (sandbox-config profiles)
  "Return @file{heks-sandbox}: the launcher of the runner for @var{profiles}.

The program is @code{sandbox-main}'s - a profile found by name, and the backend
started with that profile's mounts - and this is the file a machine runs.  The
profiles travel in the launcher expression, because a program running from the
payload cannot read this module's settings.

@example
(sandbox-config (list (sandbox-profile 'browser #:command \"chromium\")))
@end example"
  (machine-launcher (sandbox-script-filename) "heks-linux sandbox"
                    #:form (format #f
                                   "(sandbox-main (command-line) #:profiles ~a)"
                                   (sandbox-profiles-expression profiles))))

(define (install-sandbox-config)
  "Render @file{heks-sandbox} into @code{sandbox-script-dir}, executable.

The per-machine profiles come from
@file{$XDG_CONFIG_HOME/heks-linux/sandbox-settings.scm}, read before anything is
rendered, like every other surface."
  (load-local-overrides '(heks-linux sandbox) 'sandbox-settings)
  (log-info s "Installing the sandbox runner")
  (install-config-file! #:name (sandbox-script-filename)
                        #:dir (sandbox-script-dir)
                        #:contents (sandbox-config (sandbox-profiles))
                        #:perms 493)
  (log-success s "Installed the sandbox runner"))

(define (install-sandbox)
  "Install the sandbox story: the runner and its profiles.

There is nothing else to install - the boundary is the kernel's and the
backend's - so this is the one entry the task deck calls."
  (install-sandbox-config))
