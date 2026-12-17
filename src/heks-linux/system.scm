;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A machine's system-wide state, derived from the lists the mediums build from.
;;
;; The image enables a set of services, parks a getty, puts the account in the
;; groups a desktop needs and writes the two rules that make an administrator at
;; the desk - and that is the last moment anything looks at it.  A machine then
;; drifts: a service joins the list after the machine was installed, an upgrade
;; re-links the getty the build took away, a group a package creates arrives
;; after the account was made.  Nothing asks afterwards, and the failure is
;; silent, which is the whole reason this module exists - `virt-manager'
;; connected to a libvirtd that was running perfectly, and the first install died
;; in createXML because the daemon it hands a guest's console to had never been
;; linked.
;;
;; So the question the build answers is asked again, of a running machine, and
;; the answers are the same four kinds:
;;
;;   - services, one list per init system, enabled through that init system's own
;;     command;
;;   - the groups the account that administers the machine is in, per target,
;;     because Void's administrator is in `wheel' and Debian's in `sudo';
;;   - the files that make that membership and the network mean something:
;;     sudo's rule for the group, the polkit rule that stops asking the
;;     administrator for a password on every lid close, and the host firewall -
;;     written, and loaded with `nft -f', only when the machine's copy is not
;;     the tree's;
;;   - and the getty greetd took the console from, parked the way the build parks
;;     it.
;;
;; Every probe is a file, a directory listing or one `id', and every command is
;; idempotent, so this is fast because there is nothing to do on a machine that
;; already matches: no command runs, and no password is asked for.  What it does
;; not touch is the machine's own policy beyond that ruleset - the sysctl drop-in
;; and the kernel command line.  Those are a machine's decisions once it is
;; installed, and a reconfigure that overwrote them would be a reconfigure nobody
;; dares run.  A machine that has changed its firewall on purpose does not run
;; this task, the way it does not run one that overwrote its own rules.

;;; Code:

(define-module (heks-linux system)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:use-module (heks-linux containers)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux services)
  #:export (system-runit-services
            system-systemd-units
            system-nix-service
            system-getty-service
            system-sudoers-filename
            system-sudoers-path
            system-sudoers
            system-firewall-filename
            system-firewall-path
            system-firewall-conf
            system-firewall-shipped?
            system-admin-groups
            system-account
            system-account-groups
            system-wanted-services
            system-service-enabled?
            system-pending-services
            system-pending-groups
            system-wanted-files
            system-pending-files
            system-stage-dir
            system-staged-path
            system-stage-files
            system-enable-command
            system-pending-commands
            system-elevated-commands
            system-root-granted?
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
            ;; The unattended upgrade: the machine that upgraded itself is the
            ;; one this release is about, and it is on unless the machine says
            ;; otherwise in @file{upgrade-settings.scm}.
            "heks-upgrade"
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
    "virtlogd.socket"
    ;; The host firewall: Debian's package ships the unit and leaves it
    ;; disabled, so a machine with the package and no enable has the ruleset on
    ;; disk and an empty kernel.
    "nftables.service"
    ;; The unattended upgrade: the medium carries the unit and the timer (see
    ;; (heks-linux image debian)), and this is what enables them.
    "heks-upgrade.timer"
    ;; The first boot that finishes an install: Debian's installer runs nothing of
    ;; this tree's, so the medium's unit does it (see (heks-linux image debian)).
    ;; Only a machine installed from that medium carries the unit, and the filter
    ;; above is what leaves every other machine alone.
    "heks-firstboot.service"))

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
;; The account that administers the machine
;; ===========================================

;; sudo's rule for the administrator's group.  Void's sudo has the line commented
;; out in its own @file{/etc/sudoers} and its installer writes this drop-in
;; instead; Debian's sudo ships `%sudo ALL=(ALL:ALL) ALL` and makes the account a
;; member, so this file is Void's answer and is not written on Debian.
(define system-sudoers-filename
  (make-parameter "10-heks-wheel"))

(define (system-sudoers-path)
  "Return the path the account's administration rule is installed at."
  (format #f "/etc/sudoers.d/~a" (system-sudoers-filename)))

(define (system-sudoers)
  "Return @file{/etc/sudoers.d/10-heks-wheel}: who administers this machine.

Not a @code{NOPASSWD} rule: sudo asks for the account's own password, which the
installer sets.  That is what makes this an administration right rather than a
machine anybody who walks up to the keyboard can change."
  "# /etc/sudoers.d/10-heks-wheel -- written by Heks-Linux.
#
# The desktop's account is in wheel, and this is the half of that permission
# sudoers has to agree with.  sudo asks for the account's own password, so this is
# an administration right and not a machine anybody at the keyboard can change -
# and it is not the only way in either: root has its own password.
%wheel ALL=(ALL:ALL) ALL
")

;; The host firewall.
;;
;; A desktop with no rules accepts an inbound connection to every port anything
;; on it happens to be listening on - an editor's language server, a dev server,
;; a container's published port, a music daemon - and on the network the machine
;; is on now, those are reachable by whoever else is on it.  What is below is the
;; smallest ruleset that is both closed and unsurprising: replies to what this
;; machine asked for, loopback, the ICMP a network needs to work at all, the
;; DHCP, mDNS and SSDP a laptop needs before it has an address, and the DHCP a
;; guest on libvirt's NAT bridge sends to this machine's own server.
;;
;; What is deliberately *not* here.  No rule for SSH: no image this tree builds
;; starts sshd, so an inbound rule for it is a hole in front of a program that is
;; not running, kept open for the day somebody starts it.  No @code{forward}
;; chain either - podman installs its own chains for the traffic it forwards, and
;; a second policy in front of them is a container whose published port is
;; reachable on the host and not from the network.  A machine that runs a server
;; writes its own rule for it, in a file that sorts after this one.
;;
;; The text is here and not in `(heks-linux image)' because two writers need it:
;; the image installs it into the medium and the system this tree installs, and
;; `heks-system' puts it on a machine that was installed before it - a guest that
;; could not get an address was a ruleset one line older than this.
(define system-firewall-filename
  (make-parameter "nftables.conf"))

(define (system-firewall-path)
  "Return the path the firewall ruleset is installed at.

@file{/etc/nftables.conf} is where Void's @code{nftables} package puts its own
and where its runit service reads it - and Debian's package and systemd unit
read the same path - so a machine that enabled the service before this rule
arrived has it replaced by the same file."
  (format #f "/etc/~a" (system-firewall-filename)))

(define (system-firewall-conf)
  "Return @file{/etc/nftables.conf}: this machine's host firewall."
  "# /etc/nftables.conf -- written by Heks-Linux.
#
# A stateful host firewall.  Everything arriving unasked is dropped, which is
# what a machine that has never opened an inbound port should answer; what is
# accepted below is the traffic that makes a network work rather than the
# traffic that serves something.

flush ruleset

table inet filter {
  chain input {
    type filter hook input priority filter; policy drop;

    # What this machine asked for, and the ICMP errors that belong to it.  The
    # related half is what lets an FTP data channel or an ICMP error through
    # without a rule of their own.
    ct state established,related accept
    # A packet that is none of the states tracked: not part of any connection.
    ct state invalid drop

    # This machine talking to itself.  Without it, a local service is a service
    # no local program can reach.
    iif lo accept

    # The ICMP a network needs: echo for `ping', and the errors that make path
    # MTU discovery and traceroute work instead of hang.
    meta l4proto { icmp, ipv6-icmp } accept

    # A laptop has to join a network before it can use one.
    udp sport 67 udp dport 68 accept          # DHCPv4 reply
    udp sport 547 udp dport 546 accept         # DHCPv6 reply
    udp dport 5353 accept                      # mDNS, so .local resolves
    udp dport 1900 accept                      # SSDP, so media servers appear

    # A guest has to join one too, and libvirt's NAT network keeps its DHCP
    # server - dnsmasq - on this machine, listening on the virtual bridge.  The
    # request a guest broadcasts arrives through this machine's own input chain,
    # so a policy drop leaves the guest asking nobody: what it says is IP
    # configuration could not be reserved.  The bridge only: the wire is still
    # closed.
    #
    # That dnsmasq is the guest's resolver as well, and its queries arrive the
    # same way.  Without port 53 a guest has an address, a default route and a
    # ping that answers - so the installer calls the machine online - and no name
    # for a URL: every fetch in it fails with `Transient resolver failure', and
    # the guest tools and the upgrade are skipped for a network that was there.
    iifname \"virbr*\" udp dport { 53, 67, 547 } accept
    iifname \"virbr*\" tcp dport 53 accept

    # Nothing else arrives unasked.  Dropped rather than rejected, so scanning
    # this machine learns nothing from the answer it does not get.
    counter drop
  }
}
")

;; The groups the account that administers this machine is in.  Each target's
;; list is its own, and the difference is not a preference:
;;
;;   - the administrator's group is the distribution's: Void's is `wheel' and
;;     Debian's is `sudo', and `(heks-linux polkit)' names both because the rule
;;     is one file for two machines;
;;   - `socklog' is Void's, because Void's log is a daemon whose files are
;;     `root:socklog' - Debian's is the journal and a group there would be a name
;;     nothing reads;
;;   - `video', `audio', `input', `kvm', `plugdev' and `libvirt' are the
;;     hardware and the virtual machines, and both distributions have them.
;;
;; A group the machine does not have is filtered out by `system-pending-groups'
;; rather than failed: `plugdev' is missing on a machine whose packages did not
;; arrive, and the account still belongs in the others.
(define* (system-admin-groups #:key (init (init-system)))
  "Return the groups the administering account should be in on this target."
  (case init
    [(runit)
     '("wheel" "video" "audio" "input" "kvm" "plugdev" "socklog" "libvirt")]
    [(systemd)
     '("sudo" "video" "audio" "input" "kvm" "plugdev" "libvirt")]
    [else '()]))

(define (system-account)
  "Return the account this task provisions.

@env{SUDO_USER} first: a person who ran the whole program as root is still the
account the desktop belongs to, and root is not in the groups a session needs."
  (or (getenv "SUDO_USER")
    (and=> (getpwuid (getuid)) passwd:name)
    (getenv "USER")))

(define* (system-account-groups #:optional (user (system-account)))
  "Return the groups @var{user} is in now, as names.

One @command{id} rather than a parse of @file{/etc/group}: the question is what
the kernel and PAM say about this account, which includes anything NSS answers
and excludes a group whose membership is written but not in effect."
  (and user
    (let ((answering (command-output (list "id" "-nG" user))))
      (if answering
        (remove (lambda (name) (string=? "" name))
                (string-split answering #\space))
        '()))))

(define* (system-pending-groups #:key (root "") (init (init-system))
                                (groups (system-account-groups)))
  "Return the groups this account should be in and is not.

A group the machine does not declare is not one to join, so the list is filtered
by @file{/etc/group}: the answer to \"does this machine have a `libvirt' group\"
is whether the package that makes it arrived."
  (let ((there (system-group-names root)))
    (remove (lambda (group)
              (or (not (member group there))
                (member group groups)))
            (system-admin-groups #:init init))))

(define (system-group-names root)
  "Return every group name @file{/etc/group} under @var{root} declares."
  (let ((file (format #f "~a/etc/group" root)))
    (if (file-exists? file)
      (filter-map (lambda (line)
                    (let ((name (car (string-split line #\:))))
                      (and (not (string=? "" name)) name)))
                  (string-split (call-with-input-file file get-string-all)
                                #\newline))
      '())))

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
                    systemd-unit-directories))
             system-systemd-units)]
    [else '()]))

;; Where a unit file lives: Debian's own under `/lib' on an older machine and
;; `/usr/lib' on a newer one, and anything the administrator wrote by hand.
(define systemd-unit-directories
  '("/usr/lib/systemd/system" "/lib/systemd/system" "/etc/systemd/system"))

(define* (system-firewall-shipped? #:key (root "") (init (init-system)))
  "Return @code{#t} when this machine ships the service that reads the ruleset.

A machine whose package list never carried @code{nftables} has nothing to load
the rules with, and a reconfigure that ran `nft' there would fail where it can
least be helped.  The ruleset file is written all the same: the day the package
arrives, the rules are already in the file its service reads."
  (case init
    [(runit) (file-exists? (format #f "~a/etc/sv/nftables" root))]
    [(systemd)
     (any (lambda (directory)
            (file-exists?
             (format #f "~a~a/nftables.service" root directory)))
          systemd-unit-directories)]
    [else #f]))

;; ===========================================
;; What the machine has
;; ===========================================

;; Enabled means one thing on each target, and both are a file to look at: runit
;; starts what is linked into the supervisor's directory, and `systemctl enable'
;; writes a symlink in a `*.wants' directory and nothing else.  Asking the file
;; rather than asking a daemon is what makes this fast, and what lets the answer
;; be produced for a scratch root in a test.
;;
;; The systemd probe reads every unit directory and not only `/etc': a preset
;; that ran on the package's behalf - Debian's own bluetooth is one - leaves the
;; wants link beside the vendor's unit file, and a machine whose service is
;; already enabled by the package is one this task should not touch.
(define* (system-service-enabled? service #:key (root "") (init (init-system)))
  "Return @code{#t} when @var{service} is enabled at boot on this machine."
  (case init
    [(runit)
     (file-exists? (format #f "~a/etc/runit/runsvdir/default/~a" root service))]
    [(systemd)
     (any (lambda (directory)
            (any (lambda (entry)
                   (and (string-suffix? ".wants" entry)
                     (file-exists?
                      (format #f "~a~a/~a/~a" root directory entry service))))
                 (system-directory-entries
                  (format #f "~a~a" root directory))))
          systemd-unit-directories)]
    [else #f]))

;; `scandir` answers #f for a directory that is not there rather than throwing,
;; and a missing unit directory is a directory with no units in it.
(define (system-directory-entries path)
  "Return the entries of @var{path}, or @code{()} when there is no such directory."
  (catch #t
         (lambda () (or (scandir path) '()))
         (lambda arguments '())))

(define* (system-pending-services #:key (root "") (init (init-system)))
  "Return the services this machine should have enabled and does not."
  (remove (lambda (service)
            (system-service-enabled? service #:root root #:init init))
          (system-wanted-services #:root root #:init init)))

;; ===========================================
;; The files, and what the machine already says
;; ===========================================

(define* (system-wanted-files #:key (init (init-system)))
  "Return @code{(PATH CONTENTS MODE)} for every file this machine should carry.

Three files: sudo's rule for Void's `wheel' group, the polkit rule that answers
the three families of action an administrator does all day without a dialog, and
the host firewall.  Debian's half of the first is a group and a rule the
distribution already ships, so it writes the other two."
  (append
   (if (eq? init 'runit)
     (list (list (system-sudoers-path) (system-sudoers) #o440))
     '())
   (list (list (polkit-rules-path) (polkit-wheel-rules) #o644)
         (list (system-firewall-path) (system-firewall-conf) #o644))))

(define* (system-pending-files #:key (root "") (init (init-system)))
  "Return the files this machine should carry and does not, or has differently.

The comparison is the contents, not the date: these files are the tree's text,
a machine that carries the same bytes is one this task leaves alone, and a
machine whose file was edited says which one in the plan."
  (filter (lambda (file)
            (not (system-file-current? (format #f "~a~a" root (car file))
                                       (cadr file))))
          (system-wanted-files #:init init)))

(define (system-file-current? path contents)
  "Return @code{#t} when @var{path} holds @var{contents}.

The comparison is the bytes.  What it cannot read it compares by size: sudo's
drop-in is `root:root' and mode 0440, so the account that runs this cannot open
it - and a task that decided a file it cannot read was stale would rewrite
root's file on every run, which is a reconfigure nobody would run twice.  A file
whose size is not the tree's text is still one the install command replaces."
  (catch 'system-error
         (lambda ()
           (and (file-exists? path)
             (string=? (call-with-input-file path get-string-all) contents)))
         (lambda arguments
           (and (file-exists? path)
             (= (stat:size (stat path)) (string-length contents))))))

;; A file under `/etc' is installed by root and rendered by nobody: the text is
;; written where the account can, and the one privileged command is `install'.
;; The directory is the user's own cache and not a fixed name under `/tmp': a
;; polkit rule is code, and a predictable path another account can write is a way
;; to have root install that account's rule.
(define system-stage-dir
  (make-parameter
   (format #f "~a/.cache/heks-linux/system" (or (getenv "HOME") "/tmp"))))

(define (system-staged-path dir path)
  "Return where @var{path}'s new contents are written before root installs them."
  (format #f "~a/~a" dir (basename path)))

(define (system-make-directory! dir)
  "Make @var{dir} and its parents, and say nothing when it is already there."
  (let ((parent (dirname dir)))
    (unless (or (string=? parent dir) (file-exists? parent))
      (system-make-directory! parent)))
  (catch 'system-error
         (lambda () (mkdir dir #o700) #t)
         (lambda arguments #f)))

(define* (system-stage-files files #:key (dir (system-stage-dir)))
  "Write @var{files} into @var{dir} and return their paths, one per file.

The staging is the account's work and needs no root; the installing is the one
command per file that does."
  (system-make-directory! dir)
  (chmod dir #o700)
  (map (lambda (file)
         (let ((staged (system-staged-path dir (car file))))
           (call-with-output-file staged
                                  (lambda (port) (display (cadr file) port)))
           (chmod staged #o600)
           staged))
       files))

;; ===========================================
;; The plan
;; ===========================================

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

(define* (system-subids-present? #:key (root "") (user (system-account)))
  "Return @code{#t} when @var{user} has a range in @file{/etc/subuid} and subgid.

A line counts when it names the account: the files are a list of accounts, not
one account's file, so a machine with a second person's line and not this one's
is still a machine where this account cannot run a rootless container."
  (every (lambda (path)
           (catch 'system-error
                  (lambda ()
                    (call-with-input-file path
                                          (lambda (port)
                                            (let loop ((line (read-line port)))
                                              (cond
                                                [(eof-object? line) #f]
                                                [(string-prefix?
                                                  (format #f "~a:" user) line)
                                                 #t]
                                                [else (loop (read-line port))])))))
                  (lambda arguments #f)))
         (list (format #f "~a~a" root (containers-subuid-path))
               (format #f "~a~a" root (containers-subgid-path)))))

(define* (system-pending-commands #:key (root "") (init (init-system))
                                  (groups (system-account-groups))
                                  (user (system-account))
                                  (stage (system-stage-dir)))
  "Return one argv per thing this machine should have and does not.

The files come first, because sudo's rule is what makes the rest of a run
possible for an account that is in `wheel' and cannot use it yet; then the
groups, then the services, then - on runit - the console greetd took: the build
parks its getty with a @file{down} file and takes the link away, and both are
checked here because @command{xbps-reconfigure -fa} re-links every getty whose
@file{down} file is gone, which is a login prompt drawn under the greeter's box.

@var{groups} is what the account has now and @var{user} is the account, so a run
from
a test can name both instead of asking the machine, and @var{stage} is where the
files' new text was written."
  (append
   (map (lambda (file)
          (list "install" "-D" "-m" (format #f "~o" (caddr file))
                (system-staged-path stage (car file))
                (car file)))
        (system-pending-files #:root root #:init init))
   ;; The ruleset the file above carries is text until nft reads it: writing a
   ;; machine's /etc/nftables.conf does not change what the kernel filters, and
   ;; a guest whose DHCP request the old ruleset drops keeps being dropped.  The
   ;; reload runs only when the file was written, and only where the nftables
   ;; service exists to read it - a machine without the package has nothing to
   ;; load the rules with.
   (if (and (system-firewall-shipped? #:root root #:init init)
         (member (system-firewall-path)
                 (map car (system-pending-files #:root root #:init init))))
     (list (list "nft" "-f" (system-firewall-path)))
     '())
   (map (lambda (group)
          (list "usermod" "-aG" group user))
        (system-pending-groups #:root root #:init init #:groups groups))
   ;; The ids a rootless container maps: podman and distrobox run the account's
   ;; containers as a range it does not own, and `usermod' is what writes the
   ;; line shadow's own tools read.  Only when the account has none - the files
   ;; hold every account, and a second line for one of them is not a fix.
   (if (system-subids-present? #:root root #:user user)
     '()
     (list (list "usermod"
                 "--add-subuids" (containers-subid-range)
                 "--add-subgids" (containers-subid-range)
                 user)))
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
writes the rule that lets the administrator's group use it; @option{-n} because
the password is asked once, before the first command, and a prompt in the middle
of a run is a run that half happened.  Root runs them as they are."
  (if root?
    commands
    (map (lambda (argv) (append '("sudo" "-n") argv)) commands)))

(define* (system-root-granted? #:key (root? (system-root?))
                               (run command-run)
                               (port (current-error-port)))
  "Return @code{#t} when this process may run the plan as root.

A cached answer is not a question: @command{sudo -n true} answers without a
prompt when the credential is already held - a task run a moment before in the
same terminal leaves one - and this says nothing then.  Only when it is not
there does the sentence go out and @command{sudo -v} ask, once: a machine told
it is being asked while the task proceeds without a prompt is the report that
sent this in.

@var{root?} is whether this process is root, @var{run} is how a command is run
and @var{port} is where the sentence goes, so a spec can answer as a credential
cache and as a terminal without having either.
"
  (or root?
    (zero? (run '("sudo" "-n" "true")))
    (begin
      (format port
              "heks-system: root is needed to provision this machine; asking once~%")
      (zero? (run '("sudo" "-v"))))))

(define (system-target-label init)
  "Return the target and init system @var{init} names, for a person to read."
  (case init
    [(runit) "Void (runit)"]
    [(systemd) "Debian (systemd)"]
    [else (format #f "~a" init)]))

(define (system-report port commands)
  "Print @var{commands} as the plan they are, one line each."
  (format port "heks-system: ~a command~a to run~%"
          (length commands) (if (= 1 (length commands)) "" "s"))
  (for-each (lambda (argv) (format port "  ~a~%" (command-line-text argv)))
            commands))

(define (system-run! commands)
  "Run @var{commands} with root, and return the ones that failed."
  (let loop ((remaining (system-elevated-commands commands))
             (failed '()))
    (if (null? remaining)
      failed
      (loop (cdr remaining)
            (if (zero? (command-run (car remaining)))
              failed
              (append failed (list (car remaining))))))))

(define (system-remind-groups port added)
  "Say that a new group needs a session started after it."
  (unless (null? added)
    (format port "heks-system: the account is in ~a now; log out and back in~%"
            (string-join added ", "))))

(define* (system-reconfigure #:key (root "") (init (init-system))
                             (dry-run? #f)
                             (groups (system-account-groups))
                             (user (system-account))
                             (port (current-output-port)))
  "Provision everything this machine should have system-wide and does not.

The services, the account's groups, the three files the tree writes - sudo's
rule, the polkit rule, the host firewall - and the console greetd took.  Returns
@code{#t} when the machine matches the tree afterwards, @code{#f} when a command
failed or root was refused.

@var{dry-run?} prints the plan and runs none of it - and stages none of it
either, so the answer a person reads is the answer they would get - which is what
a command that writes to @file{/etc} owes them before they type a password.

@var{groups} and @var{user} are the account the machine is provisioned for, and
they default to asking it; a test names both so the answer does not depend on the
machine the suite runs on."
  (let* ((files (system-pending-files #:root root #:init init))
         (commands (system-pending-commands #:root root #:init init
                                            #:groups groups
                                            #:user user))
         (added (system-pending-groups #:root root #:init init
                                       #:groups groups)))
    (format port "heks-system: ~a, account ~a~%"
            (system-target-label init)
            (or user "unknown"))
    (cond
      [(null? commands)
       (format port "heks-system: nothing to do, this machine matches the tree~%")
       #t]
      [dry-run?
        (system-report port commands)
        (system-remind-groups port added)
        #t]
      [else
        ;; The files are the account's to write and the plan above is what root
        ;; runs, so staging comes first: the install commands copy from there.
        (system-stage-files files)
        (system-report port commands)
        (if (system-root-granted?)
          (let ((failed (system-run! commands)))
            (if (null? failed)
              (begin
                (format port "heks-system: this machine matches the tree~%")
                (system-remind-groups port added)
                #t)
              (begin
                (format (current-error-port)
                        "heks-system: ~a of these did not work, the first being ~a~%"
                        (length failed)
                        (command-line-text (car failed)))
                #f)))
          (begin
            (format (current-error-port)
                    "heks-system: root was refused; nothing was changed~%")
            #f))])))

(define (usage port)
  (format port "heks-system - provision this machine the way the tree declares

Usage: heks-system [OPTIONS]

  -n, --dry-run    Print the plan and change nothing
  -h, --help       This text

What it checks, on Void and on Debian:

  services   the ones this machine should have enabled at boot, through its own
             init system, filtered by what the machine actually ships
  groups     the groups the account that administers it belongs in, filtered by
             the ones /etc/group declares
  rules      sudo's drop-in for Void's wheel group, the polkit rule that stops
             asking the administrator for a password, and the host firewall -
             written, and loaded with nft, only when the machine's is not the
             tree's
  console    the tty1 getty greetd took, parked so the prompt owns the screen

Every probe is a file, a directory listing or one id, so a machine that already
matches runs no command and asks for no password.  The sysctl drop-in and the
kernel command line are not touched: those belong to whoever installed it.

Exit status: 0 when the machine matches the tree, 1 when a command failed or
root was refused, 2 for a usage error.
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
