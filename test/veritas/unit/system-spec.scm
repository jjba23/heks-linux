;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux system).
;;
;; The module answers two questions about a machine - which services it should
;; have enabled at boot, and which of those it already has - and the second one
;; is a file lookup for both init systems, so the cases are a made-up root and
;; the commands the module says are missing.  No machine is touched: a scratch
;; directory standing in for @file{/etc} is the whole fixture.
;;
;; The case worth having is the idempotent one.  A reconfigure that re-runs
;; `systemctl enable --now libvirtd.service' on a machine that has had it since
;; the install is a command that costs a second per service and prints nothing,
;; and it hides the day it stops being a no-op.  So a machine whose links are
;; all there is asserted to produce no command at all, and a machine that has
;; drifted is asserted to produce exactly the ones it is missing.
;;
;; The other case that earns its keep is the service the machine does not ship:
;; a payload-only name like `heks-snapshot' on a machine that never ran this
;; tree's build is not a service to enable, and a reconfigure that failed on it
;; would fail on the first machine it was not written on.

;;; Code:

(define-module (veritas unit system-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux system)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:export (spec))

;; One scratch root per case, named for the process and a counter rather than
;; for a random number: the suite runs its cases in fibers inside one process,
;; and two cases that drew the same number would write into one tree.
(define scratch-counter 0)

(define (machine . paths)
  "Return a scratch root in which every one of PATHS exists.

PATHS are relative to the root and are directories, which is all a probe that
asks `file-exists?' needs: the link `enable' writes and the directory a package
ships answer the same question."
  (set! scratch-counter (+ scratch-counter 1))
  (let ((root (format #f "/tmp/heks-system-spec-~a-~a"
                      (getpid) scratch-counter)))
    (for-each (lambda (path)
                (system* "mkdir" "-p" (format #f "~a/~a" root path)))
              paths)
    root))

(define (mentions? commands path)
  "Return @code{#t} when one of COMMANDS names PATH."
  (not (eq? #f (member path (append-map identity commands)))))

(define (wants? commands argv)
  "Return @code{#t} when COMMANDS holds a command with ARGV's words."
  (not (eq? #f (member argv commands))))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (runit-cases)
  "Return the cases for a Void machine."
  (let* ((root (machine "etc/sv/dbus" "etc/sv/libvirtd" "etc/sv/virtlogd"
                        "etc/sv/greetd" "etc/sv/agetty-tty1"
                        "etc/runit/runsvdir/default/dbus"
                        "etc/runit/runsvdir/default/greetd"
                        "etc/runit/runsvdir/default/agetty-tty1"))
         (commands (system-pending-commands #:root root #:init 'runit)))
    (list
     (assert-true (wants? commands (list "ln" "-sfn" "/etc/sv/libvirtd"
                                         "/etc/runit/runsvdir/default/"))
       #:name "A service with no link is linked, through Void's own command")
     (assert-true (wants? commands (list "ln" "-sfn" "/etc/sv/virtlogd"
                                         "/etc/runit/runsvdir/default/"))
       #:name "And so is the log daemon libvirtd connects to")
     (assert-true (not (mentions? commands "/etc/sv/dbus"))
       #:name "A service that is already linked is not linked again")
     (assert-true (not (mentions? commands "/etc/sv/greetd"))
       #:name "And one that is linked and shipped is not asked about twice")
     (assert-true (not (mentions? commands "heks-snapshot"))
       #:name "A service this machine does not ship is skipped, not failed")
     (assert-true (not (mentions? commands "nix-daemon"))
       #:name "So is nix-daemon on a machine without Nix")
     (assert-true (wants? commands
                          (list "touch"
                                (format #f "~a/etc/sv/agetty-tty1/down" root)))
       #:name "The getty greetd took the console from is parked with a down file")
     (assert-true (wants? commands
                          (list "rm" "-f"
                                "/etc/runit/runsvdir/default/agetty-tty1"))
       #:name "And its link comes out, so a login prompt cannot come back"))))

(define (provisioned-cases)
  "Return the cases for a machine that has nothing to change."
  (let*
    ((root (machine "etc/sv/dbus" "etc/sv/libvirtd" "etc/sv/virtlogd"
                    "etc/sv/greetd" "etc/sv/agetty-tty1/down"
                    "etc/runit/runsvdir/default/dbus"
                    "etc/runit/runsvdir/default/libvirtd"
                    "etc/runit/runsvdir/default/virtlogd"
                    "etc/runit/runsvdir/default/greetd"))
     (commands (system-pending-commands #:root root #:init 'runit)))
    (list
     (assert-equal #:expect '() #:got commands
       #:name "A machine that is provisioned has no command left to run"))))

(define (systemd-cases)
  "Return the cases for a Debian machine."
  (let* ((root (machine "usr/lib/systemd/system/bluetooth.service"
                        "etc/systemd/system/multi-user.target.wants/bluetooth.service"
                        "usr/lib/systemd/system/virtlogd.socket"))
         (commands (system-pending-commands #:root root #:init 'systemd)))
    (list
     (assert-true (wants? commands
                          (list "systemctl" "enable" "--now"
                                "virtlogd.socket"))
       #:name "A unit that is not enabled is enabled and started")
     (assert-true (not (mentions? commands "bluetooth.service"))
       #:name "A unit that is already in a wants directory is left alone")
     (assert-true (not (mentions? commands "libvirtd.service"))
       #:name "A unit the machine does not have is skipped, not failed"))))

(define (dry-run-cases)
  "Return the cases for the plan without the changes."
  (let* ((root (machine "etc/sv/libvirtd" "etc/sv/greetd"))
         (printed (with-output-to-string
                    (lambda ()
                      (system-reconfigure #:root root #:init 'runit
                                          #:dry-run? #t))))
         (again (with-output-to-string
                  (lambda ()
                    (system-reconfigure #:root root #:init 'runit
                                        #:dry-run? #t)))))
    (list
     (assert-true (contains? printed "ln -sfn /etc/sv/libvirtd")
       #:name "A dry run prints the command it would run")
     (assert-true (contains? printed "commands to run")
       #:name "And how many there are, so a run is not a surprise")
     (assert-true (string=? printed again)
       #:name "It changes nothing, so the second run prints the same plan"))))

(define system-suite
  (suite "The Machine Is Caught Up With The Tree"
    (test "A Void Machine Gets The Links It Is Missing" (runit-cases))
    (test "A Debian Machine Gets The Units It Is Missing" (systemd-cases))
    (test "A Provisioned Machine Runs Nothing" (provisioned-cases))
    (test "A Dry Run Says What Would Happen" (dry-run-cases))))

(define (spec)
  (veritas-run system-suite))
