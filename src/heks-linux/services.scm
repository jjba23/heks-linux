;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The questions a module may ask the machine about its init system and the
;; programs that live with a user's session.
;;
;; Void is the target, so runit is the answer this tree renders for when there
;; is nothing to ask.  systemd stays a supported answer because this tree also
;; installs onto Debian, whose package backend and init system differ while
;; everything above them does not.  What differs between them is small and worth
;; naming once:
;;
;; - Enabling a service at boot is a symlink into the supervisor's directory
;;   under runit and a systemctl call under systemd.  The service name is the
;;   same string in both, without the .service suffix the systemd call adds.
;; - A program that must run with a user's session is a systemd user unit when
;;   there is a user manager to start it.  Runit has no per-user supervisor
;;   unless one is installed beside it, so there the session starts the program
;;   itself, and it ends when the session does.
;; - Suspending, hibernating, rebooting and shutting down are *not* different
;;   under the two.  Void runs elogind, which provides loginctl, and loginctl
;;   asks the same thing of either manager.  So the power menu stays one line
;;   of shell and does not grow an abstraction of its own.
;;
;; Nothing here starts a service: the caller renders the argv and runs it, the
;; way every other installer in this tree is handed an argument vector rather
;; than a shell line.
;;
;;; Code:

(define-module (heks-linux services)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux prelude)
  #:export (init-system
            detected-init-system
            service-name?
            service-enable-command
            service-disable-command
            user-service-manager
            power-command
            power-script power-script-dir power-script-filename
            install-power-config))

;; What the machine runs as PID 1, read from the directory the system itself
;; keeps while it is running: systemd creates @file{/run/systemd/system} at boot
;; and nothing else does, and runit's supervisor keeps its runlevel under
;; @file{/run/runit/runsvdir}.  A machine with neither - a chroot being built, a
;; container, a rootfs - reads as Void's, which is the target this tree renders
;; for when there is nothing to ask.
;;
;; The probe takes the filesystem root as an argument so the answer can be
;; produced in a test instead of read off the machine running it, and the
;; parameter below is what every caller asks: a machine with an init system
;; neither name describes still says so in its local overrides, and
;; @code{(init-system 'openrc)} there is refused by the callers that cannot
;; answer it rather than guessed at.
(define (detected-init-system root)
  "Return the init system the machine rooted at @var{root} is running.

@var{root} is empty for the machine itself; a test passes a directory of its
own.  systemd is answered first because its directory only exists while it is
PID 1, while a runit left behind by an earlier boot keeps its own."
  (cond
    [(file-exists? (string-append root "/run/systemd/system"))
     'systemd]
    [(file-exists? (string-append root "/run/runit/runsvdir"))
     'runit]
    [else 'runit]))

(define init-system
  (make-parameter (detected-init-system "")))

;; The answer above is about the machine this process runs on, which is the wrong
;; question for a renderer that writes for another one: a build renders the
;; medium for the machine it will boot on, and says so itself instead of
;; inheriting the host's answer.  @code{as-void-target} in @code{(heks-linux
;; image)} and the systemd wrapper in @code{(heks-linux image debian)} are the two
;; places that do.

(define (service-name? name)
  "Return @code{#t} when @var{name} can name an init service.

The check is a shape check: a non-empty string that does not start with a
hyphen and holds only the characters service names use.  It cannot tell you
the service exists; only enabling it can.  What it does promise is that a name
cannot leave the directory it is read under, and cannot be read as an option."
  (and (string? name)
    (> (string-length name) 0)
    (not (char=? #\- (string-ref name 0)))
    (every (lambda (character)
             (or (char-alphabetic? character)
               (char-numeric? character)
               (memv character '(#\. #\- #\_ #\@))))
           (string->list name))))

(define (user-service-manager)
  "Return what starts a program that must live with the user's session.

@code{'user-manager} when systemd is PID 1: a user unit is enabled once and the
user manager starts it at every login.  @code{'session} when runit is: there is
no per-user supervisor unless one is installed beside it, so the session itself
starts the program - in this tree, Niri's startup list - and the program ends
with the session.

A caller asks this instead of testing @code{init-system} itself, so the answer
is spelled once and every user program follows the same one."
  (case (init-system)
    [(systemd) 'user-manager]
    [(runit) 'session]
    [else
      (error "user-service-manager: unknown init system:" (init-system))]))

(define (service-enable-command service)
  "Return the argument vector that enables @var{service} at boot.

Under runit the vector is a symlink into @file{/etc/runit/runsvdir/default}, the
set the supervisor starts: that is where @file{/var/service} points on a booted
machine and what @command{vsv} writes through.  The link goes to the directory
itself because @file{/var/service} is a chain of symlinks into @file{/run}, and
a system being built in a chroot has an empty @file{/run} - linking through it
there fails with @samp{File exists} and stops the build.  Under systemd it is
@command{systemctl enable}, with the unit suffix added here so a caller names
the service once, the way both managers spell it."
  (unless (service-name? service)
    (error "service-enable-command: not a service name:" service))
  (case (init-system)
    [(runit)
     (list "ln" "-sfn"
           (format #f "/etc/sv/~a" service)
           "/etc/runit/runsvdir/default/")]
    [(systemd)
     (list "systemctl" "enable" (format #f "~a.service" service))]
    [else
      (error "service-enable-command: unknown init system:" (init-system))]))

(define (service-disable-command service)
  "Return the argument vector that stops @var{service} starting at boot.

The other half of @code{service-enable-command}, spelled in the same place for
the same reason: a program that owns a console needs the program that was there
first to let go of it.  Under runit the link is removed - @option{-f}, because a
service that was never enabled is not a failure - and under systemd the unit is
disabled."
  (unless (service-name? service)
    (error "service-disable-command: not a service name:" service))
  (case (init-system)
    [(runit)
     (list "rm" "-f" (format #f "/etc/runit/runsvdir/default/~a" service))]
    [(systemd)
     (list "systemctl" "disable" (format #f "~a.service" service))]
    [else
      (error "service-disable-command: unknown init system:" (init-system))]))

(define (power-command action)
  "Return the argument vector that performs @var{action} on this machine.

@var{action} is one of @code{suspend}, @code{hibernate}, @code{reboot} or
@code{poweroff}.  The answer is @command{loginctl} under both init systems:
Void's elogind and systemd's logind both provide it, and asking the session
manager rather than the init system is what keeps a session's own policy -
inhibitors, a pending lock - in the way of a hasty reboot."
  (case action
    [(suspend hibernate reboot poweroff)
     (list "loginctl" (symbol->string action))]
    [else
      (error "power-command: unknown action:" action)]))

;; ===========================================
;; The command that leaves the session
;; ===========================================

;; One question, one answer, and it took a report to find out it is not one
;; line of shell.  `loginctl' is the right first answer under both init systems,
;; and on Void it is elogind's own client - but elogind does not reboot the
;; machine itself, it runs the distribution's `reboot', and a session that
;; cannot ask elogind (no seat, no session id, a policy that says no) is left
;; with nothing: the plain binary needs root, and a menu row that fails silently
;; is a menu row somebody clicks twice.
;;
;; So the verb is a program of its own, and every surface that ends a session
;; runs it: the session menu, the launcher's fallback menu and whatever a
;; person types.  The order is the machine's, narrowest first - the session
;; manager, the init system's own client, then the distribution's tool with the
;; elevation command and no prompt, because nobody can answer one from a menu.
(define power-script-filename
  (make-parameter "heks-power"))

(define power-home
  (make-parameter (or (getenv "HOME") "/tmp")))

(define power-script-dir
  (make-parameter (format #f "~a/.local/bin" (power-home))))

(define (power-script)
  "Return @file{heks-power}: the session's way out on either init system.

@code{poweroff}, @code{reboot}, @code{suspend}, @code{hibernate} and
@code{logout}.  A verb that did not happen says so on stderr, with the three
things that were tried, rather than exiting quietly - the failure this program
exists for is a row that nothing answers."
  "#!/bin/sh
# ====== Heks-Linux: the session's way out ======
#
# auto-generated file, DO NOT EDIT!

set -u

verb=\"${1:-}\"

case \"$verb\" in
    poweroff|reboot|suspend|hibernate) ;;
    logout)
        # The session manager ends it when it has the id; the account's own
        # sessions are what is left when it does not.
        loginctl terminate-session \"${XDG_SESSION_ID:-}\" 2>/dev/null && exit 0
        loginctl terminate-user \"$USER\" 2>/dev/null && exit 0
        # A session with neither logind nor elogind still has its compositor's
        # own exit verb: niri's on the tiling session, labwc's on the floating
        # one.  Asking the compositor is what signalling a guessed process would
        # have been, without the guess.
        niri msg action quit 2>/dev/null && exit 0
        labwc --exit 2>/dev/null && exit 0
        echo 'heks-power: logout did not happen: loginctl and the compositor refused' >&2
        exit 1
        ;;
    *)
        echo 'heks-power: poweroff, reboot, suspend, hibernate or logout' >&2
        exit 2
        ;;
esac

# elogind and logind both answer this for an active session without a password,
# and both keep the session's own policy in the way of a hasty reboot.
loginctl \"$verb\" 2>/dev/null && exit 0
# The second answer is for a systemd session whose bus is in the way rather than
# for systemd as a target: on Void there is no systemctl and this is one failure.
systemctl \"$verb\" 2>/dev/null && exit 0
# The last resort is the distribution's own tool - runit's `reboot' and
# `poweroff' are one binary under two names - and it needs root.  `-n' is what
# keeps a menu row from hanging on a prompt nobody is watching for.
sudo -n \"$verb\" 2>/dev/null && exit 0
doas -n \"$verb\" 2>/dev/null && exit 0

echo \"heks-power: $verb did not happen: loginctl, systemctl and elevation all refused\" >&2
exit 1
")

(define (install-power-config)
  "Write @file{heks-power} to @code{power-script-dir} with mode #o755."
  (install-config-file! #:name (power-script-filename)
                        #:dir (power-script-dir)
                        #:contents (power-script)
                        #:perms 493))
