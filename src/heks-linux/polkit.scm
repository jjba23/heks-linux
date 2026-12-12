;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The rule that makes the administration group an administrator at the desk.
;;
;; polkit is the program that decides whether an action is allowed, and it asks
;; one question per action: is this subject in a group, and what should happen
;; when it is.  By default every privileged action of a desktop session -
;; turning the machine off, suspending it, changing the network - is
;; `auth_admin', which means the answer is a password typed into the agent's
;; dialog.  That is the right answer for an account that is not an
;; administrator, and the wrong one for the account that is: the person who can
;; already run anything as root should not be asked to prove it before closing
;; the lid.
;;
;; What this file grants is deliberately two things and not "everything":
;;
;; - logind's power actions - power-off, reboot, suspend, hibernate, hybrid
;;   sleep, suspend-then-hibernate - with the `-multiple-sessions' spelling of
;;   each, because a session that has a second login on the machine is still the
;;   administrator's own machine; and
;; - NetworkManager's actions, by prefix, because "manage the network" is one
;;   right and not a menu of them: connecting to a network, changing a saved
;;   connection, turning Wi-Fi off and on, and the sharing modes that edit the
;;   firewall are the same administrator's job.
;;
;; Everything else keeps the distribution's answer, which is the dialog for a
;; person with the password and a refusal for one without.
;;
;; Both distributions' groups are named because the group is the
;; distribution's: Void's administrator is in `wheel', and Debian's is in
;; `sudo'.  A machine whose account is in neither is a machine this rule does
;; not touch.

;;; Code:

(define-module (heks-linux polkit)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux prelude)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (polkit-rules-dir
            polkit-rules-filename
            polkit-rules-path
            polkit-staging-dir
            polkit-admin-groups
            polkit-power-actions
            polkit-network-prefix
            polkit-virtualisation-prefix
            polkit-wheel-rules
            install-polkit-rules
            stage-polkit-rules))

(define s
  (scriba-auto-logger))

(define polkit-rules-dir
  (make-parameter "/etc/polkit-1/rules.d"))

;; The number in front is polkit's own ordering: files are read in name order,
;; 49 runs before the 50 the distribution ships, and the first rule to return an
;; answer wins.  A distribution file that grants something this one refuses
;; therefore still has its say where this rule stays silent, and a grant this
;; file makes is not taken back by a later one.
(define polkit-rules-filename
  (make-parameter "49-heks-wheel.rules"))

(define (polkit-rules-path)
  "Return the path the rule is installed at, as the machine sees it."
  (format #f "~a/~a" (polkit-rules-dir) (polkit-rules-filename)))

(define polkit-admin-groups
  (make-parameter '("wheel" "sudo")))

;; The power actions, spelled as logind's policy names them.  Each has a
;; `-multiple-sessions' twin, which is the one polkit asks when a second account
;; is logged in: an administrator's own machine with a guest session open is
;; still the administrator's own machine, so both are granted.
(define polkit-power-actions
  (make-parameter
   '("org.freedesktop.login1.power-off"
     "org.freedesktop.login1.power-off-multiple-sessions"
     "org.freedesktop.login1.reboot"
     "org.freedesktop.login1.reboot-multiple-sessions"
     "org.freedesktop.login1.suspend"
     "org.freedesktop.login1.suspend-multiple-sessions"
     "org.freedesktop.login1.hibernate"
     "org.freedesktop.login1.hibernate-multiple-sessions"
     "org.freedesktop.login1.hybrid-sleep"
     "org.freedesktop.login1.hybrid-sleep-multiple-sessions"
     "org.freedesktop.login1.suspend-then-hibernate"
     "org.freedesktop.login1.suspend-then-hibernate-multiple-sessions")))

(define polkit-network-prefix
  (make-parameter "org.freedesktop.NetworkManager."))

;; libvirt's actions, by their namespace: connecting to the system daemon,
;; defining a guest, starting one, changing the network it sits on.  libvirt
;; ships a policy of its own that asks for a password and a rule that answers
;; members of its `libvirt' group - and an account that installed this desktop is
;; in `wheel' or `sudo', not in a group a package made on the day libvirt was
;; installed.  So the same administrator who turns the machine off and changes
;; its network is the one who starts a virtual machine.
(define polkit-virtualisation-prefix
  (make-parameter "org.libvirt."))

(define (polkit-wheel-rules)
  "Return @file{49-heks-wheel.rules}: what an administrator is not asked about.

The rule reads the subject's groups, then answers three questions: is this one
of logind's power actions, one of NetworkManager's, or one of libvirt's.  A
`yes' is returned for those and `null' for everything else, which is polkit's
way of saying \"no opinion\": the next rule is asked, and with none left the
distribution's own answer stands - the dialog for an account with the password,
a refusal for one without.

The groups are a parameter so a machine whose administrator is in a group named
something else can say so; the actions are one too, so a machine can take one
back without giving up the rest."
  (format #f
          "/* ~a -- written by Heks-Linux.
 *
 * The account in the administration group is this machine's administrator, and
 * the three things an administrator does all day are asked for through polkit:
 * turning the machine off or suspending it, changing the network, and starting
 * or stopping the virtual machines this desktop can host.  Asking that person
 * for their password on every lid close is not a check, it is a habit - and a
 * habit of typing a password without reading what was asked.
 *
 * What is granted is these three families of actions and nothing else: every
 * other privileged action still goes to the distribution's rule, which asks for
 * the password through the agent or refuses.
 *
 * The group is the distribution's: Void's administrator is in `wheel', Debian's
 * is in `sudo'.  A machine whose account is in neither is not touched by this
 * file.  Edit it - it is configuration, not a build artifact - or delete it to
 * get the distributions' answers back.
 */

/* Names are camelCase on purpose: JavaScript has no hyphens in identifiers,
 * and a rule polkitd cannot parse is a rule that grants nothing - silently. */
var heksAdminGroups = [~a];
var heksPowerActions = [~a];
var heksNetworkPrefix = ~a;
var heksVirtualisationPrefix = ~a;

polkit.addRule(function (action, subject) {
    var i;
    for (i = 0; i < heksAdminGroups.length; i = i + 1) {
        if (!subject.isInGroup(heksAdminGroups[i])) {
            continue;
        }
        if (heksPowerActions.indexOf(action.id) !== -1) {
            return polkit.Result.YES;
        }
        if (action.id.indexOf(heksNetworkPrefix) === 0) {
            return polkit.Result.YES;
        }
        if (action.id.indexOf(heksVirtualisationPrefix) === 0) {
            return polkit.Result.YES;
        }
        return null;
    }
    return null;
});
"
          (polkit-rules-path)
          (string-join (map (lambda (group)
                              (format #f "\"~a\"" group))
                            (polkit-admin-groups))
                       ", ")
          (string-join (map (lambda (action)
                              (format #f "\"~a\"" action))
                            (polkit-power-actions))
                       ",\n                       ")
          (format #f "\"~a\"" (polkit-network-prefix))
          (format #f "\"~a\"" (polkit-virtualisation-prefix))))

(define* (install-polkit-rules #:key (dir (polkit-rules-dir)))
  "Write the administration rule into @var{dir}.

The directory is polkit's own, which means it belongs to root: the image
builders call this with the rootfs they are assembling - @file{root/etc/...} on
Void, @file{config/includes.chroot/etc/...} on Debian - and a machine that is
already installed runs the task that wraps this as the administrator.

Nothing is written when a running polkit would not read it: the file name is the
one polkit's directory is scanned for, and the mode is the readable-by-all one
every policy file carries, because polkitd drops its privileges before it reads
them."
  (log-info s "Installing the polkit administration rule")
  (install-config-file! #:name (polkit-rules-filename)
                        #:dir dir
                        #:contents (polkit-wheel-rules)
                        #:perms 420)
  (log-success s "Installed the polkit administration rule"))

(define polkit-staging-dir
  (make-parameter
   (format #f "~a/.cache/heks-linux/polkit" (or (getenv "HOME") "/tmp"))
   (lambda (dir)
     "Return the private directory a task stages the rule in before root installs it.

Not a fixed path under @file{/tmp}: the file is installed by root, so a
predictable name another account can write is a way to have root install a rule
of that account's choosing - and a polkit rule is code.  This one is under the
user's own cache, made private, so only the      account that renders it can replace it."
     dir)))

(define* (stage-polkit-rules #:key (dir (polkit-staging-dir)))
  "Write the rule into @var{dir} under the name it is installed as, and say where.

A task that installs into @file{/etc} runs as root, and the renderer needs no
root at all: this writes the text where the user can, prints the path, and
leaves the one privileged command to the task that asked for it.  @var{dir}
defaults to @code{polkit-staging-dir}, which is private to the user and not a
name another account can predict and replace.  The file is written readable by
everyone, because polkitd stops being root before it reads one."
  (install-polkit-rules #:dir dir)
  ;; The directory, not the file: root reads the file, and only this account
  ;; may replace it in between.
  (chmod dir #o700)
  (let ((path (format #f "~a/~a" dir (polkit-rules-filename))))
    (chmod path 420)
    (format #t "~a~%" path)
    path))

;;; polkit.scm ends here
