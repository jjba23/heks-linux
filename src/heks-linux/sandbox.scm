;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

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
;; A profile is a record and the runner is a rendered script, so a machine edits
;; its grants in @file{$XDG_CONFIG_HOME/heks-linux/sandbox-settings.scm} and
;; nothing is sandboxed behind a person's back: the default list is empty.

;;; Code:

(define-module (heks-linux sandbox)
  #:declarative? #t
  #:use-module (heks-linux prelude)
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
            sandbox-profiles
            sandbox-home
            sandbox-script-dir
            sandbox-script-filename
            sandbox-expand-home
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
(sandbox-profile-name? 'zen-browser)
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
expanded against this machine when the runner is rendered.  Everything outside
them is read-only, and @var{network?} is whether the program keeps the network:
@code{#f} adds @code{--unshare-net}.

@example
(sandbox-profile 'browser
                 #:command \"zen-browser\"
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

The runner is a file on the machine it runs on, rendered by that machine, so the
home a grant names is that machine's home.  Written out here, the path reaches
the script as an absolute one that no shell can re-read as anything but itself."
  (let ((home (sandbox-home)))
    (cond
      [(string-prefix? "$HOME" path) (string-append home (substring path 5))]
      [(string-prefix? "~/" path) (string-append home (substring path 1))]
      [(string=? "~" path) home]
      [else path])))

(define (sandbox-path-array name paths)
  "Return @var{paths} as a bash array definition called @var{name}.

Each path is expanded and single-quoted, and an empty grant list is an empty
array rather than a missing one: the runner asks how many entries it has."
  (format #f "    ~a=(~a)\n"
          name
          (string-join (map (lambda (path)
                              (shell-single-quote (sandbox-expand-home path)))
                            paths)
                       " ")))

(define (sandbox-profile-arm profile)
  "Return the @code{case} arm that describes @var{profile} to the runner."
  (format #f "~a)\n    command=~a\n~a~a    network=~a\n    ;;\n"
          (sandbox-profile-name profile)
          (shell-single-quote (sandbox-profile-command profile))
          (sandbox-path-array "read_only" (sandbox-profile-read-only profile))
          (sandbox-path-array "read_write" (sandbox-profile-read-write profile))
          (if (sandbox-profile-network? profile) "yes" "no")))

(define (sandbox-config profiles)
  "Return the @file{heks-sandbox} runner, as text, for @var{profiles}.

The program reads its argument, finds the profile by name, and execs the backend
with the mounts that profile declares: the whole filesystem read-only, a
read-only grant as @code{--ro-bind}, a read-write grant as @code{--bind}, and
@code{--unshare-net} where the profile says the program may not reach the
network.

What that boundary is, exactly: it is a boundary over *writes* and over the
network.  The root is mounted read-only, so a path outside the grants is still
readable - what it cannot be is written - and a profile that means to keep a
program from reading a directory needs the directory left out of the mount
namespace, which is a different, much more fragile runner.  The page says so
where a person reads it.  A profile whose program is not installed is refused instead of started
half-sandboxed, and the backend is the last thing to run, so nothing is left
behind it.

@example
(sandbox-config (list (sandbox-profile 'browser #:command \"zen-browser\")))
@end example"
  (format #f "#!/usr/bin/env bash
# heks-sandbox - one program, in a sandbox, with the paths its profile grants.
#
# auto-generated file, DO NOT EDIT!
#
# Rendered by heks-linux from the profiles the machine declares in
# $XDG_CONFIG_HOME/heks-linux/sandbox-settings.scm.  The whole filesystem is
# mounted read-only, each grant is mounted over it with the reach the profile
# names, and a program the profile says may not reach the network is started
# with the network unshared.
#
# What this does not isolate: the compositor's socket and the display, so a
# sandboxed window is still a window, and the session bus, so a sandboxed program
# can still ask a service to do something.  See docs/sandbox.org.

set -u

backend=~a

profiles=~a

case \"${1:-}\" in
'')
    printf 'usage: heks-sandbox PROFILE\\n' >&2
    printf '       heks-sandbox --list\\n' >&2
    exit 2
    ;;
--list)
    for profile in $profiles; do
        printf '%s\\n' \"$profile\"
    done
    exit 0
    ;;
esac

name=\"$1\"
shift

case \"$name\" in
~a*)
    printf 'heks-sandbox: no profile named %s\\n' \"$name\" >&2
    exit 2
    ;;
esac

if ! command -v \"$command\" >/dev/null 2>&1; then
    printf 'heks-sandbox: %s is not installed\\n' \"$command\" >&2
    exit 1
fi

# The boundary itself: everything is mounted read-only, and the grants are
# mounted over it - a read-write one writable, a read-only one read-only.  /dev,
# /proc and /tmp are the three a program needs to start at all, and /tmp is a
# tmpfs so two sandboxes cannot read each other's scratch files.
args=(--ro-bind / / --dev-bind /dev /dev --proc /proc --tmpfs /tmp)

# The writable grants go on first and the read-only ones over them: a later
# mount hides an earlier one, so a read-only grant inside a writable parent is
# read-only only in this order.  The other way round leaves Documents writable
# under a writable home, which is what the page promises it is not.
if [ \"${#read_write[@]}\" -gt 0 ]; then
    for path in \"${read_write[@]}\"; do
        args+=(--bind \"$path\" \"$path\")
    done
fi

if [ \"${#read_only[@]}\" -gt 0 ]; then
    for path in \"${read_only[@]}\"; do
        args+=(--ro-bind \"$path\" \"$path\")
    done
fi

if [ \"$network\" = 'no' ]; then
    args+=(--unshare-net)
fi

exec \"$backend\" \"${args[@]}\" \"$command\" \"$@\"
"
          (shell-single-quote "bwrap")
          (shell-single-quote
           (string-join (map (lambda (profile)
                               (symbol->string (sandbox-profile-name profile)))
                             profiles)
                        " "))
          (string-join (map sandbox-profile-arm profiles) "\n")))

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
