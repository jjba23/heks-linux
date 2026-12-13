;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A machine's boot state, derived from the lists the mediums build from.
;;
;; The image enables a set of services and parks a getty, and that is the last
;; moment anything looks at it.  A machine then drifts: a service joins the list
;; after the machine was installed, an upgrade re-links the getty the build took
;; away, and a name that lives in the payload rather than in a package arrives
;; with the next unpack.  Nothing asks afterwards, and the failure is silent,
;; which is the whole reason this module exists - `virt-manager' connected to a
;; libvirtd that was running perfectly, and the first install died in createXML
;; because the daemon it hands a guest's console to had never been linked.
;;
;; So the question the build answers is asked again, of a running machine: one
;; list per init system, a probe that is a file lookup for both, and the commands
;; the probes say are missing.  It is idempotent by construction - the probes
;; read exactly what `enable' writes - and it is fast because a machine that is
;; already provisioned runs nothing at all.
;;
;; The lists live here rather than in the two image modules so that a
;; reconfigure does not load a build: `image-services' and
;; `debian-enabled-services' are these two lists, so there is one answer to
;; "what should be running" and no third place to forget it.

;;; Code:

(define-module (heks-linux system)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux services)
  #:export (system-runit-services
            system-systemd-units
            system-nix-service
            system-getty-service
            system-wanted-services
            system-service-enabled?
            system-pending-services
            system-enable-command
            system-pending-commands
            system-elevated-commands
            system-reconfigure
            main))

;; What a Void machine starts at boot.  The command per service comes from
;; (heks-linux services), so this is one list and not two: runit links a service
;; into the supervisor's directory, systemd enables its unit.
;;
;; chronyd is the clock.  It is not a session service, and it is here because
;; boot is when it is needed: everything that verifies a certificate - the store
;; the setup installs, the first package the machine fetches - fails on a clock
;; that started from the firmware's idea of the time.
;;
;; heks-snapshot is the daily snapshot of the root subvolume and the cleanup that
;; keeps them from filling the disk.  It is here rather than among the extras
;; because an install that carries a BTRFS layout and takes no snapshots is a
;; layout nobody can roll back; the name is the program's and the service's both.
;;
;; socklog-unix and nanoklogd are the machine's log: every service Void ships
;; hands its output to vlogger, which is syslog(3), and syslog(3) with no daemon
;; on /dev/log is a message thrown away.  What is on the console instead is the
;; kernel's own printk - and a daemon that logged through /dev/kmsg - so a
;; machine with no syslog is one where the login prompt is written through and
;; nothing anybody said about it was kept.  See (heks-linux logging).
(define system-runit-services
  (append '("dbus" "elogind" "polkitd" "rtkit" "NetworkManager" "chronyd"
            "nftables"
            ;; Bluetooth.  `bluez' is on the command line list and a package is
            ;; not a daemon: Void ships the service as `bluetoothd' and links
            ;; nothing into the runsvdir, so a machine with the package and no
            ;; link has no `org.bluez' behind the name.  What that looks like
            ;; from the desktop is not an error - `bluetoothctl show' blocks
            ;; waiting for a daemon that was never started - so the bar's
            ;; reading is a command that has to be killed and a Bluetooth that
            ;; is reported absent.  The service checks dbus before it execs and
            ;; runsv restarts it until dbus answers, so the link is all it wants.
            "bluetoothd"
            ;; Power profiles.  The bar's power-profile module runs
            ;; `powerprofilesctl', which is this daemon's client; with the
            ;; package and no service the module returns nothing and hides
            ;; itself, so the desktop shows no power tile and nothing says why.
            "power-profiles-daemon"
            ;; The virtual machines.  `libvirt' is a package and a package is
            ;; not a daemon: until this link is there, `virt-manager' opens a
            ;; window that cannot connect, and what it says is a connection
            ;; error rather than a machine whose host service was never started.
            ;; virtlogd is the second half, and the reason is a report: libvirtd
            ;; hands a guest's console output to virtlogd over
            ;; `/run/libvirt/virtlogd-sock' and never starts the daemon that
            ;; listens on it - socket activation is systemd's, and there is none
            ;; under runit.  So the machine has libvirtd running, connects fine,
            ;; and the first install dies in createXML with "Failed to connect
            ;; socket to '/run/libvirt/virtlogd-sock'".  virtlockd is a third
            ;; service and not enabled: it is the disk-locking daemon qemu.conf
            ;; has to ask for by name (`lock_manager'), and it asks for none.
            "libvirtd" "virtlogd"
            "heks-snapshot" "plymouth-quit" "greetd")
          logging-services))

;; What a Debian machine enables at boot.  Debian's `bluez' carries
;; `bluetooth.service' and a preset of its own, and a medium whose enable never
;; ran has the package, the hardware and no daemon - which does not look like a
;; stopped service from the desktop.  `bluetoothctl' blocks waiting for
;; `org.bluez' instead of failing, so a bar that asks it for a reading gets a
;; command that has to be killed and a Bluetooth it reports as absent.
;;
;; `virtlogd.socket' is named even though `libvirtd.service`'s own `Also=` drags
;; it in, because the thing that goes wrong when nobody declares the log daemon
;; is the report this list answers: `libvirtd' writes a guest's console to
;; `/run/libvirt/virtlogd-sock' and does not start the listener.  A unit named
;; here is one that is enabled and then asked about, not one another unit
;; promises.
(define system-systemd-units
  '("bluetooth.service"
    "power-profiles-daemon.service"
    "libvirtd.service"
    "virtlogd.socket"))

;; The service a Nix install ships, which no other package here provides: a
;; machine without Nix has no such directory, and the filter in
;; `system-wanted-services' is what makes the link optional.
(define system-nix-service
  "nix-daemon")

;; The console greetd draws on, spelled the way Void's getty for it is: the
;; getty that has to be parked and the terminal the prompt takes are one console,
;; and a second spelling of it is how the two stop matching.  `(heks-linux image)`
;; builds the same link for the medium.
(define (system-getty-service)
  "Return the name of Void's getty service for the console greetd takes."
  (format #f "agetty-tty~a" (greeter-vt)))

;; ===========================================
;; What the machine should have
;; ===========================================

(define* (system-wanted-services #:key (root "") (init (init-system)))
  "Return the services or units this machine should have enabled at boot.

The list is the target's, filtered by what the machine actually ships: a
payload-only name - `heks-snapshot', `plymouth-quit' - is on the list for a
machine this tree installed and has no directory on one it did not, and asking
for it there would be a reconfigure that fails where it is least useful.

@var{root} is empty for the machine itself; a test passes a scratch directory,
the way @code{detected-init-system} takes one."
  (case init
    [(runit)
     (filter (lambda (service)
               (file-exists? (format #f "~a/etc/sv/~a" root service)))
             (append system-runit-services (list system-nix-service)))]
    [(systemd)
     (filter (lambda (unit)
               (any (lambda (directory)
                      (file-exists?
                       (format #f "~a~a/~a" root directory unit)))
                    '("/usr/lib/systemd/system" "/lib/systemd/system"
                      "/etc/systemd/system")))
             system-systemd-units)]
    [else '()]))

;; ===========================================
;; What the machine has
;; ===========================================

;; Enabled means one thing on each target, and both are a file to look at: runit
;; starts what is linked into the supervisor's directory, and `systemctl enable'
;; writes a symlink in a `*.wants' directory and nothing else.  Asking the file
;; rather than asking a daemon is what makes this fast, and what lets the answer
;; be produced for a scratch root in a test.
(define* (system-service-enabled? service #:key (root "") (init (init-system)))
  "Return @code{#t} when @var{service} is enabled at boot on this machine."
  (case init
    [(runit)
     (file-exists? (format #f "~a/etc/runit/runsvdir/default/~a" root service))]
    [(systemd)
     (let ((directory (format #f "~a/etc/systemd/system" root)))
       (any (lambda (entry)
              (and (string-suffix? ".wants" entry)
                (file-exists? (format #f "~a/~a/~a" directory entry service))))
            (catch #t
                   (lambda () (scandir directory))
                   (lambda arguments '()))))]
    [else #f]))

(define* (system-pending-services #:key (root "") (init (init-system)))
  "Return the services this machine should have enabled and does not."
  (remove (lambda (service)
            (system-service-enabled? service #:root root #:init init))
          (system-wanted-services #:root root #:init init)))

(define* (system-enable-command service #:key (init (init-system)))
  "Return the argv that enables @var{service} at boot and starts it now.

Runit's is @code{service-enable-command}: the link into the supervisor's
directory is picked up by @command{runsvdir} and the service starts.  Systemd's
cannot be that function - it appends @file{.service} to the name it is given,
which is right for a name and wrong for a unit, and half this list is sockets -
so the unit is enabled exactly as it is written, with @option{--now} because a
unit enabled and not started is the state this module exists to end."
  (case init
    [(runit) (service-enable-command service)]
    [(systemd)
     (unless (service-name? service)
       (error "system-enable-command: not a unit name:" service))
     (list "systemctl" "enable" "--now" service)]
    [else
      (error "system-enable-command: unknown init system:" init)]))

(define* (system-pending-commands #:key (root "") (init (init-system)))
  "Return one argv per thing this machine should have and does not.

The services come first, through @code{system-enable-command}, and then - on
runit - the console greetd took: the build parks its getty with a @file{down}
file and takes the link away, and both are checked here because
@command{xbps-reconfigure -fa} re-links every getty whose @file{down} file is
gone, which is a login prompt drawn under the greeter's box."
  (append
   (map (lambda (service)
          (system-enable-command service #:init init))
        (system-pending-services #:root root #:init init))
   (case init
     [(runit)
      (let* ((getty (system-getty-service))
             (down (format #f "~a/etc/sv/~a/down" root getty))
             (link (format #f "~a/etc/runit/runsvdir/default/~a" root getty)))
        (if (member "greetd" (system-wanted-services #:root root #:init init))
          (append (if (file-exists? down) '() (list (list "touch" down)))
                  (if (file-exists? link)
                    (list (service-disable-command getty))
                    '()))
          '()))]
     [else '()])))

;; ===========================================
;; Running it
;; ===========================================

(define (system-root?)
  "Return @code{#t} when this process is already root."
  (zero? (getuid)))

(define* (system-elevated-commands commands #:key (root? (system-root?)))
  "Return @var{commands} with the escalation command in front of each.

The escalation is @command{sudo}, because both targets ship it and the installer
writes the rule that lets `wheel' use it; @option{-n} because the password is
asked once, before the first command, and a prompt in the middle of a run is a
run that half happened.  Root runs them as they are."
  (if root?
    commands
    (map (lambda (argv) (append '("sudo" "-n") argv)) commands)))

(define (system-ask-root!)
  "Ask for root once, in the foreground, where a password can be typed.

@command{sudo true} is the prompt and nothing else: it asks only when the answer
is not already cached, so a machine that has just been asked is not asked again."
  (format (current-error-port)
          "heks-system: root is needed to enable these; asking once~%")
  (zero? (command-run '("sudo" "true"))))

(define (system-report port commands)
  "Print @var{commands} as the plan they are, one line each."
  (format port "heks-system: ~a command~a to run~%"
          (length commands) (if (= 1 (length commands)) "" "s"))
  (for-each (lambda (argv) (format port "  ~a~%" (command-line-text argv)))
            commands))

(define* (system-reconfigure #:key (root "") (init (init-system))
                             (dry-run? #f) (port (current-output-port)))
  "Enable everything this machine should have and does not.

Returns @code{#t} when the machine is provisioned afterwards, @code{#f} when a
command failed or root was refused.  @var{dry-run?} prints the plan and runs none
of it, which is what a command that writes to @file{/etc} owes a person before
they type their password."
  (let ((commands (system-pending-commands #:root root #:init init)))
    (cond
      [(null? commands)
       (format port "heks-system: nothing to do, this machine matches the tree~%")
       #t]
      [dry-run?
        (system-report port commands)
        #t]
      [(and (not (system-root?)) (not (system-ask-root!)))
       (format (current-error-port)
               "heks-system: root was refused; nothing was changed~%")
       #f]
      [else
        (system-report port commands)
        (let loop ((remaining (system-elevated-commands commands))
                   (failed '()))
          (if (null? remaining)
            (begin
              (if (null? failed)
                (format port "heks-system: this machine matches the tree~%")
                (format (current-error-port)
                        "heks-system: ~a of these did not work, the first being ~a~%"
                        (length failed)
                        (command-line-text (car failed))))
              (null? failed))
            (loop (cdr remaining)
                  (if (zero? (command-run (car remaining)))
                    failed
                    (append failed (list (car remaining)))))))])))

(define (usage port)
  (format port "heks-system - enable what this machine should have started at boot

Usage: heks-system [OPTIONS]

  -n, --dry-run    Print the commands and change nothing
  -h, --help       This text

The list is the one the mediums build from: the services a Void machine links
into runit's runlevel and the units a Debian machine enables, filtered by what
this machine actually ships.  A machine that is already provisioned runs no
command at all.

Exit status: 0 when the machine is provisioned, 1 when a command failed or root
was refused, 2 for a usage error.
"))

(define (main args)
  "Entry point for @command{heks-system}; @var{args} is @code{(command-line)}."
  (let loop ((remaining (cdr args))
             (dry-run? #f))
    (cond
      [(null? remaining)
       (exit (if (system-reconfigure #:dry-run? dry-run?) 0 1))]
      [(member (car remaining) '("-h" "--help"))
       (usage (current-output-port))
       (exit 0)]
      [(member (car remaining) '("-n" "--dry-run"))
       (loop (cdr remaining) #t)]
      [else
        (format (current-error-port) "heks-system: unknown option ~a~%"
                (car remaining))
        (usage (current-error-port))
        (exit 2)])))

;;; system.scm ends here
