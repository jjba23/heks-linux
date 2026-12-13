;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The desktop as two artefacts, both built by Void's own tools.
;;
;; void-mklive is a set of shell scripts: mkrootfs.sh builds a rootfs tarball
;; from packages, mklive.sh builds a live ISO.  Neither runs a configuration
;; phase, and that is the shape this module uses.
;;
;;   - The installed system is a rootfs.  mkrootfs.sh produces the base, the
;;     build unpacks it, installs the desktop's packages with xbps, runs
;;     config.sh in the chroot, and packs the result.  What comes out installs
;;     by being unpacked into a mounted filesystem - the docs use a LUKS2
;;     volume with BTRFS inside it - which is why the disk tools are in the
;;     base package list rather than left to the medium.
;;   - The live medium is mklive.sh with the same package list and the same
;;     payload, so the desktop can be booted and looked at, and the installer
;;     on the medium is what puts it on a disk.
;;
;; Nothing here is a distribution's idea of a desktop: no pattern, no GNOME, no
;; display manager.  The session is Niri, the prompt is greetd with tuigreet,
;; and every package in packages.txt is there because a surface in this tree
;; runs it.
;; The kernel is a parameter because Void's kernel packages carry their
;; version, and a name that ages out should be one line to change.
;;
;; config.sh is the only part that runs as root inside the target, and it is
;; written to be read: one log, one way to fail, one phase per question.
;; Anything that differs between runit and systemd comes from
;; (heks-linux services), so the script is not a second place where the init
;; system is decided.
;;
;;; Code:

(define-module (heks-linux image)
  #:declarative? #t
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux boot)
  #:use-module (heks-linux bridges)
  #:use-module (heks-linux dconf)
  #:use-module (heks-linux grub)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux gtk)
  #:use-module (heks-linux identity)
  #:use-module (heks-linux kitty)
  #:use-module (heks-linux labwc)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux lambdock)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux mako)
  #:use-module (heks-linux niri)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux platform)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux rofi)
  #:use-module (heks-linux services)
  #:use-module (heks-linux session)
  #:use-module (heks-linux snapshots)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux virtual-machine)
  #:use-module (heks-linux waybar)
  #:use-module (heks-linux balkr)
  #:use-module (heks-linux capture)
  #:use-module (heks-linux command)
  #:use-module (heks-linux gagn)
  #:use-module (heks-linux gna)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux kveld)
  #:use-module (heks-linux loka)
  #:use-module (heks-linux skyla)
  #:use-module (heks-linux vindauga)
  #:use-module (heks-linux wallpaper)
  #:use-module (heks-linux welcome)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (image-name
            image-version
            image-artefact-version
            image-git-version
            image-user
            image-user-home
            image-checkouts
            image-upstream
            image-kernel
            image-kernel-arguments
            image-dracut-hostonly?
            image-dracut-conf-filename
            image-dracut-conf
            image-description-dir
            image-packages-filename
            image-config-script-filename
            image-rootfs-script-filename
            image-iso-script-filename
            image-payload-dir
            image-module-files
            install-image-modules!
            image-payload-path
            image-payload-script-filename
            image-installer-filename
            image-installer-facts
            image-installer-script
            image-setup-filename
            image-setup-script
            image-package-sets-manager
            image-network-ready-shell
            image-firstboot-service-filename
            image-firstboot-service-path
            image-rendered-paths
            image-rendered-commands
            image-rendered-verify-lines
            image-live-payload-dir
            image-help-filename
            image-share-dir
            image-elogind-core-service-filename
            image-elogind-core-service
            image-sessions-core-service-filename
            image-sessions-core-service
            image-chpasswd-pam-filename
            image-chpasswd-pam
            image-wheel-sudoers-filename
            image-wheel-sudoers-path
            image-wheel-sudoers
            image-nix-conf-filename
            image-nix-conf
            image-hardening-filename
            image-hardening-path
            image-hardening-conf
            image-firewall-filename
            image-firewall-path
            image-firewall-conf
            image-home-dir
            image-locales
            image-locale-catalogue-path
            image-locale-po-path
            install-image-locales!
            image-home-path
            install-image-home!
            image-dialog-theme-filename
            image-dialog-theme
            image-dialog-theme-contrast-filename
            image-dialog-theme-contrast
            image-services
            image-live-excluded-services
            image-live-services
            image-live-consoles
            image-live-installer-service
            image-live-gui-filename
            image-live-gui-service
            image-live-gui-menu
            image-quickstart
            image-build-log
            image-base-packages
            image-toolchain-packages
            image-network-packages
            image-xbps-dir
            image-packages
            image-description
            image-config-script
            image-rootfs-script
            image-iso-script
            image-build-launcher
            image-guile-program
            image-payload-script
            image-required-paths
            image-required-commands
            install-image-config))

;; ===========================================
;; What the image is called, and who it belongs to
;; ===========================================

(define image-name
  "heks-linux")

;; The version the two artefacts are named after.
;;
;; It is the tag the build came from rather than a number kept in this file:
;; it was 0.1.0 while the tree was tagged v5.6.0, so the ISO and the rootfs
;; tarball said a version this project never released, and a person downloading
;; one had no way to tell which release they were getting.  A build that is not
;; on a tag says how far off it is (`5.6.0-3-gbe1de47`), and one made from a
;; modified tree says so as well, so an artefact's name is never a claim its
;; contents do not meet.
(define (image-artefact-version described)
  "Return @var{described}, a @command{git describe} answer, as a version.

The leading @code{v} of a tag goes: it is the tag's spelling, not the
version's.  Anything a filename cannot hold is folded to a hyphen, and an empty
or missing answer is @code{#f} - a tree with no git, or one with no tags in it,
has no version to give and the caller falls back."
  (let* ((trimmed (if described
                    (string-trim-both described)
                    ""))
         (version (if (string-prefix? "v" trimmed)
                    (substring trimmed 1)
                    trimmed)))
    (and (not (string-null? version))
      (string-map (lambda (character)
                    (if (or (char-alphabetic? character)
                          (char-numeric? character)
                          (memv character '(#\. #\- #\_)))
                      character
                      #\-))
                  version))))

(define (image-git-version)
  "Return the version the checkout this is rendered in is at, or @code{#f}.

@command{git describe --tags --dirty} answers with the tag itself when HEAD is
on one and with @code{<tag>-<commits>-g<hash>} when it is not, which is the
difference between a build of a release and a build of whatever came after it.
A tree without git - a tarball of this project, a sandbox with no repository -
answers nothing and is not an error."
  (image-artefact-version
   (catch #t
          (lambda ()
            (syscall "git describe --tags --dirty 2>/dev/null" #:silent? #t))
          (lambda (key . args) #f))))

(define image-version
  (make-parameter (or (image-git-version) "0.1.0")))

;; The live user: the account the greeter logs in on the live medium, and the
;; account the build installs the desktop into.
(define image-user
  (make-parameter "heks"))

(define (image-user-home)
  "Return the live user's home inside the image.

It is spelled out rather than computed from @code{(getenv \"HOME\")} because it
is a path *inside another filesystem*: the one the build is not running in."
  (format #f "/home/~a" (image-user)))

(define image-upstream
  (make-parameter "https://github.com/jjba23"))

(define image-checkouts
  (make-parameter
   '(("heks-linux" . "trunk")
     ("heks-emacs" . "trunk")
     ("heks-bash" . "trunk"))))

;; The kernel.  Void's kernel packages carry their version - `linux6.18' is a
;; package, not an alias - so a pinned one starts refusing to install the day
;; the repository drops it, and until then the image boots a kernel the
;; distribution has already moved past.  `linux-mainline' is the metapackage
;; void-packages keeps pointed at the newest mainline kernel: one word here, and
;; the image follows the repositories without this file changing.
(define image-kernel
  (make-parameter "linux-mainline"))

;; What the medium adds to the kernel command line, beyond what a boot loader
;; puts there.
;;
;; One entry is not optional: dracut starts plymouthd whenever the module is in
;; the initramfs, whatever the theme, and the command line is the switch -
;; `getargbool 1 plymouth.enable' - so a medium whose splash is on is a medium
;; whose passphrase prompt is drawn under a logo on hardware it has never met.
;; The rest is a medium of one's own: `rd.overlay=LABEL=heks-overlay' is what
;; makes a live stick keep its changes (see `docs/portable.org'), `nomodeset'
;; what a machine whose graphics the medium does not know asks for, and a serial
;; console what a headless one asks for.  Retyping either at the boot menu of
;; every boot is what this parameter is for.
(define image-kernel-arguments
  (make-parameter plymouth-kernel-argument))

;; Is the initramfs built for one machine, or for any?
;;
;; Void's kernel post-install hook runs dracut after every install and upgrade,
;; and dracut builds a *host-only* image when something tells it to: one carrying
;; the modules and the firmware of the machine it runs on.  That is the right
;; answer for a machine rebuilding its own kernel and the wrong one for a medium,
;; whose machine is not this one - so the image carries a drop-in that says
;; `hostonly="no"` and the initramfs it ships boots anywhere.  A medium built
;; without that answer boots with whatever dracut guessed from a chroot that has
;; no /sys, which is a decision nobody made.
;;
;; #t is for the image that is for one machine: the person building it for their
;; own disk gets the smaller image dracut can make when it knows the hardware.
(define image-dracut-hostonly?
  (make-parameter #f))

(define image-dracut-conf-filename
  (make-parameter "99-heks.conf"))

(define (image-dracut-conf)
  "Return the dracut drop-in the image's @file{/etc/dracut.conf.d} carries.

It is read by the kernel's post-install hook during the build and by every
kernel upgrade on the installed machine, which is why it is a file in the image
rather than a flag passed once."
  (format #f
          "# heks-linux: the initramfs this image builds
#
# Read by dracut, which the kernel's post-install hook runs after every install
# and upgrade.  `hostonly=\"yes\"' builds an image carrying only the modules and
# firmware of the machine dracut is running on: correct for a machine rebuilding
# its own kernel, wrong for a medium that boots on somebody else's.  The answer
# here is written down rather than left to what dracut can find out from a
# build chroot, because a chroot with no /sys is not a machine.
#
# A person building this image for their own disk sets `image-dracut-hostonly?' to
# #t in (heks-linux image) and gets the smaller one back.
hostonly=\"~a\"
"
          (if (image-dracut-hostonly?) "yes" "no")))

;; ===========================================
;; Where the build is written
;; ===========================================

(define image-description-dir
  (make-parameter "dist/image"))

(define image-packages-filename
  (make-parameter "packages.txt"))

(define image-config-script-filename
  (make-parameter "config.sh"))

(define image-rootfs-script-filename
  (make-parameter "build-rootfs.sh"))

(define image-iso-script-filename
  (make-parameter "build-iso.sh"))

;; The overlay: everything under here is copied onto the image's root.
(define image-payload-dir
  (make-parameter "root/usr/local/lib/heks-linux"))

(define image-payload-script-filename
  (make-parameter "heks-render"))

;; The installer, written into the payload beside heks-render: the live medium
;; runs it to put this system on a disk, and the installed system keeps a copy so
;; one disk can make another.
(define image-installer-filename
  (make-parameter "heks-install"))

;; The half of the payload that belongs to the medium alone.  build-rootfs.sh
;; copies `root/' into the installed system and never this, so a service or a
;; document that only makes sense on a live medium cannot leak onto a disk.
(define image-live-payload-dir
  (make-parameter "live"))

;; The one command a person who is lost can remember.
(define image-help-filename
  (make-parameter "heks-help"))

;; The files both systems keep in one place: the quickstart a lost person opens,
;; and the theme the wizard's screens are drawn with.
(define (image-share-dir)
  "Return the directory the medium and the installed system share their files in."
  "/usr/local/share/heks-linux")

;; dialog reads its palette from a file, and its own is somebody else's: cyan on
;; blue with white bars.  This one is green ink on a dark screen with a warm
;; title, which is the first thing a person sees of this system - the welcome
;; screen, before anything has been written anywhere.
(define image-dialog-theme-filename
  (make-parameter "dialogrc"))

;; The same theme in white on black, for the wizard's high-contrast screen
;; choice.  A second file rather than a switch inside the first: dialog reads one
;; file per run, and a person who needs this needs it for every screen of the
;; install, including the one that asks.
(define image-dialog-theme-contrast-filename
  (make-parameter "dialogrc-contrast"))

;; The greeter's file is rendered twice because it is read from two places:
;; mklive.sh copies the payload's /etc/greetd for the live medium, which boots
;; without config.sh, and config.sh installs it from beside itself, the only
;; path that exists before the desktop does.
(define image-greeter-config-filename
  (make-parameter "greetd.toml"))

;; The prompt's own settings, the same way: rendered into the payload under a
;; name of its own, and installed by config.sh where tuigreet reads it.
(define image-greeter-ui-filename
  (make-parameter "tuigreet.toml"))

;; The build's own record, left in the image on purpose: when a booted system is
;; wrong, the first useful file is the one that says how it was made.
(define image-build-log
  "/var/log/heks-image.log")

;; ===========================================
;; What "finished" looks like
;; ===========================================

;; The machine's own posture, as one @file{/etc/sysctl.d} drop-in.  Void applies
;; every @file{.conf} in that directory at boot, before anything owns a console,
;; so these are true from the first process.  None of them is a guess about
;; hardware: they are the settings a desktop that is not a soft target has, and a
;; machine that wants one back writes a file that sorts after this one.
;;
;; What is deliberately *not* here.  @code{kernel.yama.ptrace_scope} would stop a
;; debugger attaching to a process it did not start, which is exactly what this
;; desktop's editor does; @code{net.ipv4.conf.all.rp_filter} breaks the
;; asymmetric route a virtual machine's bridge and some VPNs have.  Both are one
;; line in a later file for a machine that wants them, and neither is worth
;; breaking a working machine for.
(define image-hardening-filename
  (make-parameter "60-heks-hardening.conf"))

(define (image-hardening-path)
  "Return the path the hardening sysctl drop-in is installed at."
  (format #f "/etc/sysctl.d/~a" (image-hardening-filename)))

(define (image-hardening-conf)
  "Return the hardening sysctl drop-in, as text.

@code{kptr_restrict} keeps kernel addresses out of a user's @command{/proc}, and
@code{dmesg_restrict} keeps the kernel log root's - both are how a local bug
becomes a working exploit.  The network lines refuse routing advice that arrives
over the wire, keep SYN cookies on, and give IPv6 a temporary address that
changes, so a laptop is not recognised by its address on every network it joins.
The two @code{fs.protected} lines are the kernel's own defaults made explicit:
a link in a shared directory does not become a handle on a file somebody else
owns."
  "# /etc/sysctl.d/60-heks-hardening.conf -- written by Heks-Linux.
#
# Kernel addresses and the kernel log are root's business: a program in user
# space that can read either can usually turn a bug of its own into a working
# exploit.
kernel.kptr_restrict = 1
kernel.dmesg_restrict = 1

# No routing advice from the wire, and a SYN flood does not exhaust the queue.
net.ipv4.tcp_syncookies = 1
net.ipv4.conf.all.accept_redirects = 0
net.ipv4.conf.default.accept_redirects = 0
net.ipv4.conf.all.send_redirects = 0
net.ipv4.conf.default.send_redirects = 0
net.ipv6.conf.all.accept_redirects = 0
net.ipv6.conf.default.accept_redirects = 0

# A privacy address that changes, so a machine is not the same address on every
# network it joins.
net.ipv6.conf.all.use_tempaddr = 2
net.ipv6.conf.default.use_tempaddr = 2

# A link in a world-writable directory is not a handle on somebody else's file.
fs.protected_symlinks = 1
fs.protected_hardlinks = 1
")

;; The host firewall.
;;
;; A desktop with no rules accepts an inbound connection to every port anything
;; on it happens to be listening on - an editor's language server, a dev server,
;; a container's published port, a music daemon - and on the network the machine
;; is on now, those are reachable by whoever else is on it.  What is below is the
;; smallest ruleset that is both closed and unsurprising: replies to what this
;; machine asked for, loopback, the ICMP a network needs to work at all, and the
;; DHCP, mDNS and SSDP a laptop needs before it has an address.
;;
;; What is deliberately *not* here.  No rule for SSH: no image this tree builds
;; starts sshd, so an inbound rule for it is a hole in front of a program that is
;; not running, kept open for the day somebody starts it.  No @code{forward}
;; chain either - podman installs its own chains for the traffic it forwards, and
;; a second policy in front of them is a container whose published port is
;; reachable on the host and not from the network.  A machine that runs a server
;; writes its own rule for it, in a file that sorts after this one.
(define image-firewall-filename
  (make-parameter "nftables.conf"))

(define (image-firewall-path)
  "Return the path the firewall ruleset is installed at.

@file{/etc/nftables.conf} is where Void's @code{nftables} package puts its own
and where its runit service reads it, so a machine that enabled the service
before this drop-in existed has it replaced by the same rule."
  (format #f "/etc/~a" (image-firewall-filename)))

(define (image-firewall-conf)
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

    # Nothing else arrives unasked.  Dropped rather than rejected, so scanning
    # this machine learns nothing from the answer it does not get.
    counter drop
  }
}
")

;; The other half of the account's administration right.  The image builds the
;; account in wheel, and wheel means nothing to sudo until sudoers carries a line
;; for it: Void's sudo ships that line commented out, and it has been spelled
;; `# %wheel<TAB>ALL=(ALL)<TAB>ALL' and `# %wheel ALL=(ALL:ALL) ALL' in different
;; releases, so a `sed' over that file - which the installer used to do - matched
;; neither and left `sudo' refusing the account with "not in the sudoers file".
;;
;; A drop-in in sudo's own include directory is the file this tree owns, and
;; @file{/etc/sudoers} includes it; no package ships a file by this name, so an
;; upgrade cannot take the rule away.
(define image-wheel-sudoers-filename
  (make-parameter "10-heks-wheel"))

(define (image-wheel-sudoers-path)
  "Return the path the account's administration rule is installed at."
  (format #f "/etc/sudoers.d/~a" (image-wheel-sudoers-filename)))

(define (image-wheel-sudoers)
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

;; The home a machine can log into before it has a store to render one with.
;; `heks-setup' writes every file of the desktop and needs Guix first, and Guix
;; needs a network: a person who installs from this medium and boots it has a
;; compositor whose configuration does not exist yet, which is a screen with a
;; cursor on it.  These files are that gap closed - rendered at build time by the
;; same modules that render the rest, and copied into the account's home by the
;; configuration phase.  `heks-render' writes all of them again for the machine
;; it actually is, so this is a first set and not a second source of truth.
(define image-home-dir
  (make-parameter "home"))

(define (image-home-path file)
  "Return the absolute path of @var{file} in the home the payload carries."
  (format #f "/usr/local/lib/heks-linux/~a/~a" (image-home-dir) file))

(define (without-local-overrides thunk)
  "Call @var{thunk} with no per-machine overrides for it to read.

The image is this tree's own defaults: `$XDG_CONFIG_HOME/heks-linux/*.scm' on the
machine that builds it is that machine's desktop, and an artefact that carried it
would hand one person's palette to everybody who installs the medium.  The
parameter is what the reader asks, rather than the environment: a render runs
beside other threads, and the environment is one value they all share."
  (parameterize ((local-overrides? #f)) (thunk)))

(define (with-image-home thunk)
  "Call @var{thunk} with @env{HOME} set to the home the medium installs into.

Every module that writes a path into a file expands a leading @file{~/} with
@env{HOME} at the moment it renders, and this render runs on the machine that
builds the medium: without this line the bar's palette glyph, the compositor's
palette key, the picker's clone directory and the capture script all named the
*builder's* home - a path the installed machine does not have, and a key that
opens nothing.  The directories the render writes are parameters and are
unchanged; this is the home the paths inside the files name.

The environment is the right place for it rather than a parameter per module
because the value is a *path inside other people's files* - the clone the picker
runs in, the folder the capture stack writes to - and every module that expands
@file{~/} asks @env{HOME} for it at render time.  Renders are one at a time (see
@code{render-surfaces!}), so the variable is this render's for as long as it
takes, and it is put back the way it was found."
  (let ((previous (getenv "HOME")))
    (dynamic-wind
      (lambda () (setenv "HOME" (image-user-home)))
      thunk
      (lambda () (setenv "HOME" (or previous "/tmp"))))))

(define* (install-image-home! #:key dir)
  "Render the home the image carries into @var{dir}.

The compositor's configuration is the one a session cannot start without: no
keybindings is a screen with a cursor on it and no way to open anything.  The
terminal's and the bar's are what make the first window and the first bar this
desktop's rather than their own defaults, and the same is true of every other
surface the prompt's sessions start: labwc's file is the second session's
keybindings, mako's is where a notification is drawn, the toolkit's two files
are the palette every GTK window is painted with, the session runs the two dconf
writers it finds in @file{~/.local/bin}, and the dock's definition is what makes
the dock this desktop's shelf rather than lambdock's fallback."
  (with-image-home
    (lambda ()
      (without-local-overrides
       (lambda ()
         (parameterize ((niri-config-dir (format #f "~a/.config/niri" dir))
                        (niri-script-dir (format #f "~a/.local/bin" dir))
                        (kitty-config-dir (format #f "~a/.config/kitty" dir))
                        (balkr-config-dir (format #f "~a/.config/balkr" dir))
                        (gagn-config-dir (format #f "~a/.config/gagn" dir))
                        (gna-config-dir (format #f "~a/.config/gna" dir))
                        (hittir-config-dir (format #f "~a/.config/hittir" dir))
                        (hittir-session-menu-dir
                         (format #f "~a/.local/bin" dir))
                        ;; The session's way out is a program of its own: the
                        ;; menu and the key run it, and it writes to the same
                        ;; bin directory as the rest of the payload's scripts.
                        (power-script-dir (format #f "~a/.local/bin" dir))
                        (kveld-config-dir (format #f "~a/.config/kveld" dir))
                        (loka-config-dir (format #f "~a/.config/loka" dir))
                        (skyla-config-dir (format #f "~a/.config/skyla" dir))
                        (vindauga-config-dir
                         (format #f "~a/.config/vindauga" dir))
                        ;; The wallpaper set is a path the installed account will
                        ;; use, not a path on the build machine: the catalogue is
                        ;; the target home's.  The current picture is not rendered
                        ;; at all - it is Skýla's own state file, written by its
                        ;; control verbs on the machine that runs them.
                        (wallpaper-catalog-dir
                         (format #f "~a/.config/digital-art-dreams"
                                 (image-user-home)))
                        ;; The bar and the launcher a machine without the
                        ;; collection draws with, and the two session files both
                        ;; shells read.
                        (waybar-config-dir (format #f "~a/.config/waybar" dir))
                        (waybar-system-menu-dir (format #f "~a/.local/bin" dir))
                        (waybar-media-menu-dir (format #f "~a/.local/bin" dir))
                        (waybar-language-script-dir (format #f "~a/.local/bin" dir))
                        (rofi-config-dir (format #f "~a/.config/rofi" dir))
                        (rofi-power-menu-dir (format #f "~a/.local/bin" dir))
                        (rofi-theme-menu-dir (format #f "~a/.local/bin" dir))
                        ;; The second session, the notifications, the toolkit and
                        ;; the dock: the prompt offers labwc beside niri, a session
                        ;; with no notification daemon drops every message a
                        ;; program sends, and a toolkit or a dock without a file of
                        ;; its own wears its defaults rather than this palette.
                        (labwc-config-dir (format #f "~a/.config/labwc" dir))
                        (mako-config-dir (format #f "~a/.config/mako" dir))
                        (gtk3-config-dir (format #f "~a/.config/gtk-3.0" dir))
                        (gtk4-config-dir (format #f "~a/.config/gtk-4.0" dir))
                        (gtk-dconf-script-dir (format #f "~a/.local/bin" dir))
                        (dconf-config-dir (format #f "~a/.local/bin" dir))
                        (lambdock-config-dir (format #f "~a/.config/lambdock" dir))
                        ;; The card a session says hello with.  heill with no
                        ;; file of this tree's draws its own built-in screen, so
                        ;; this is the difference between the first login being
                        ;; the desktop's greeting and being the program's demo.
                        (welcome-config-dir (format #f "~a/.config/heill" dir))
                        (session-start-dir
                         (format #f "~a/.local/bin" dir))
                        (session-portals-dir
                         (format #f "~a/.config/xdg-desktop-portal" dir))
                        (session-path-dir (format #f "~a/.config/environment.d" dir))
                        ;; Where the capture stack writes: the script embeds the
                        ;; directories, and they are the payload's, not the building
                        ;; account's - the home it renders against is set below.
                        (capture-script-dir (format #f "~a/.local/bin" dir))
                        (capture-videos-dir
                         (format #f "~a/Videos" (image-user-home)))
                        ;; The bridge file the palette picker opens in Emacs, and
                        ;; the directory the session's ssh agent listens in: both
                        ;; defaults are computed when their module loads, so a
                        ;; render on the building machine has to be told whose
                        ;; home it is writing about.
                        (emacs-bridge-dir
                         (format #f "~a/.emacs.d" (image-user-home)))
                        (ssh-config-dir (format #f "~a/.ssh" (image-user-home)))
                        ;; The picker's *command* is written into the bar's file
                        ;; and the card's, so it names the account's own script:
                        ;; the payload's copy is written below, into the
                        ;; payload, and a path to it is a path the machine does
                        ;; not have.
                        (theme-picker-dir
                         (format #f "~a/.local/bin" (image-user-home))))
           (install-niri-config)
           (install-kitty-config)
           (install-balkr-config)
           (install-gagn-config)
           (install-gna-config)
           (install-hittir-config)
           (install-kveld-config)
           (install-loka-config)
           (install-skyla-config)
           (install-vindauga-config)
           (install-wallpaper-config)
           (install-waybar-config)
           (install-rofi-config)
           (install-labwc-config)
           (install-mako-config)
           (install-gtk3-config)
           (install-gtk4-config)
           (install-dconf-config)
           ;; The dock's settings name the folder its Downloads stack shows, and
           ;; its installer makes every folder it names: on this machine that is
           ;; the building account's, so it is the one path in the payload that
           ;; stays the builder's until a render on the machine writes the real
           ;; one.  The stack is an empty folder rather than a broken dock.
           (install-lambdock-config)
           (install-welcome-config)
           (install-session-config)
           ;; `heks-power' is a program rather than a file, and the session
           ;; menu that runs it is hittir's surface: both are written here so
           ;; the medium carries them into the machine it installs.
           (install-power-config)
           ;; The two scripts no surface writes for itself: the capture stack and
           ;; the palette picker.  They are written here rather than by their own
           ;; installers because those installers also make the directories the
           ;; programs write into, and on this machine those are the building
           ;; account's, not the account the medium will have.
           (install-config-file! #:name (capture-script-filename)
                                 #:dir (capture-script-dir)
                                 #:contents (capture-script)
                                 #:perms 493)
           ;; The picker is written here too, and for the same reason: its
           ;; installer writes to `theme-picker-dir`, which is the account's
           ;; path - the path the bar's file and the card name - and not the
           ;; payload's.
           (install-config-file! #:name (theme-picker-filename)
                                 #:dir (format #f "~a/.local/bin" dir)
                                 #:contents (make-theme-picker-script)
                                 #:perms 493)))))))

;; The languages the medium speaks, as the directories @file{/usr/share/locale}
;; names.  English is not among them: the English is the msgid, which is what a
;; machine with no catalogue reads, so a language left out of this list is a
;; language that falls back rather than one that breaks.
(define image-locales
  (make-parameter '("de" "es" "fr" "ja" "nl" "pt" "ru" "zh")))

(define (image-locale-catalogue-path language)
  "Return the path @var{language}'s catalogue is installed at in the image."
  (format #f "/usr/share/locale/~a/LC_MESSAGES/~a.mo" language text-domain))

(define (image-locale-po-path language)
  "Return the po file @var{language}'s catalogue is compiled from.

The po files are the source a translation is edited in; a catalogue is what a
running program reads, and the two are different files."
  (format #f "po/~a.po" language))

(define* (install-image-locales! #:key dir)
  "Compile every catalogue the medium carries into @var{dir}.

@command{msgfmt} is gettext's compiler and it is in the development manifest
with the rest of the tooling, because a render is where a po becomes a mo.  The
payload carries them for both media: the installed system finds them under
@file{/usr/share/locale} like any other translation, and the live medium needs
them there before the wizard draws its second screen."
  (for-each
   (lambda (language)
     (let* ((target (format #f "~a/~a/LC_MESSAGES" dir language))
            (po (image-locale-po-path language))
            (mo (format #f "~a/~a.mo" target text-domain)))
       (ensure-directory-tree! target)
       (unless (zero? (system* "msgfmt" "-o" mo po))
         (error "install-image-locales!: msgfmt refused the catalogue:" po))))
   (image-locales)))

;; What the packed image must contain, as absolute paths and why.  These are the
;; files the *build* writes; the desktop's own files are in
;; `image-rendered-paths' - they are rendered here, and they are rendered again
;; by `heks-setup' on the machine.  The store is the odd one: the build installs
;; it, and what it does not do is pull the pin.
(define image-required-paths
  (append
   '(("/usr/local/bin/heks-install" . "the installer")
     ("/usr/local/bin/heks-setup" . "the first setup")
     ("/usr/local/bin/heks-render" . "the renderer")
     ("/usr/local/bin/heks-snapshot" . "the snapshots")
     ("/usr/local/bin/heks-help" . "the quickstart")
     ;; The store travels with the medium: the build runs Guix's own installer,
     ;; and these two files are what make it a store the machine can use - the
     ;; command every account finds on its PATH, and the daemon runit starts.
     ("/usr/local/bin/guix" . "the store, on every account's PATH")
     ("/etc/sv/guix-daemon/run" . "the store's daemon, which runit starts at boot")
     ("/usr/local/bin/heks-session" . "the program a session starts through")
     ("/usr/local/lib/heks-linux/heks-install" . "the installer the medium runs")
     ("/usr/local/share/heks-linux/quickstart.txt" . "the quickstart page")
     ("/etc/greetd/config.toml" . "the login prompt")
     ("/etc/tuigreet/config.toml" . "the way the prompt looks")
     ("/etc/os-release" . "what the system says it is")
     ("/etc/issue" . "the banner a getty prints")
     ("/etc/pam.d/chpasswd" . "the account tools' password stack")
     ("/usr/share/plymouth/themes/heks/heks.script" . "the boot splash")
     ("/etc/plymouth/plymouthd.conf" . "which boot theme to draw")
     ("/etc/sv/plymouth-quit/run" . "the service that ends the splash"))
   ;; The two files the prompt's silence is made of: the kernel's console
   ;; loglevel, and the syslog daemon every other service's log/run writes to.
   ;; A machine that boots without either is a prompt with the kernel's last
   ;; minute written through it, or a machine whose logs go nowhere at all - and
   ;; neither is visible until somebody has to diagnose the login itself.
   (list (cons (console-sysctl-path) "the console's loglevel")
         (cons (image-hardening-path) "the machine's hardening")
         ;; The account is in wheel; without this rule the group means nothing to
         ;; sudo, and every install task in this tree stops at its first command.
         (cons (image-wheel-sudoers-path) "who administers the machine")
         ;; The same group at the desk: polkit is what the power menu and the
         ;; network applet ask, and the rule in this file is what answers them
         ;; without a dialog.
         (cons (polkit-rules-path)
               "the administrator's power and network rule")
         ;; The first login's own files: a session with no configuration is a
         ;; screen with a cursor on it until a store can render one.
         (cons (image-home-path ".config/niri/config.kdl")
               "the compositor's configuration, before a store can render it")
         (cons (image-home-path ".config/kitty/kitty.conf")
               "the terminal's settings, for the first window")
         (cons (image-home-path ".config/balkr/settings.scm")
               "the bar's settings, for the account that starts it")
         (cons (image-home-path ".config/gagn/settings.scm")
               "the desktop cards' settings")
         (cons (image-home-path ".config/gna/settings.scm")
               "the notification daemon's settings")
         (cons (image-home-path ".config/hittir/settings.scm")
               "the launcher's settings")
         (cons (image-home-path ".config/kveld/settings.scm")
               "the night light's settings")
         (cons (image-home-path ".config/loka/settings.scm")
               "the lock screen's settings")
         (cons (image-home-path ".config/skyla/settings.scm")
               "the wallpaper engine's settings")
         (cons (image-home-path ".config/vindauga/settings.scm")
               "the display studio's settings")
         ;; The card a session greets its account with.  It is the first thing
         ;; drawn and the last file anybody thinks of: heill with no file of
         ;; this tree's draws its own built-in screen instead.
         (cons (image-home-path
                (format #f ".config/heill/~a" (welcome-config-filename)))
               "the welcome card, which the session opens with")
         ;; The rest of the session's surfaces, rendered by the modules that
         ;; render every other file of the desktop: the second session the
         ;; prompt offers, the notifications, the toolkit and the dock.  Each
         ;; one is a program the session starts, and a program with no file of
         ;; its own draws its defaults instead of this palette.
         (cons (image-home-path
                (format #f ".config/labwc/~a" (labwc-config-filename)))
               "the stacking session's configuration")
         (cons (image-home-path
                (format #f ".config/labwc/~a" (labwc-autostart-filename)))
               "what the stacking session starts with")
         (cons (image-home-path
                (format #f ".config/mako/~a" (mako-config-filename)))
               "where a notification is drawn")
         (cons (image-home-path
                (format #f ".config/gtk-3.0/~a" (gtk3-config-filename)))
               "the toolkit's palette, for GTK 3")
         (cons (image-home-path
                (format #f ".config/gtk-4.0/~a" (gtk4-config-filename)))
               "and for GTK 4")
         (cons (image-home-path
                (format #f ".local/bin/~a" (gtk-dconf-script-filename)))
               "the toolkit's dconf writer, which the session runs")
         (cons (image-home-path
                (format #f ".local/bin/~a" (dconf-config-filename)))
               "the settings writer beside it")
         (cons (image-home-path
                (format #f ".config/lambdock/~a" (lambdock-settings-filename)))
               "the dock's definition")
         ;; The bar and the launcher a machine without the collection draws
         ;; with: the session starts Waybar when Bálkr is not installed, and Rofi
         ;; is what its launcher key opens.
         (cons (image-home-path ".config/waybar/config.jsonc")
               "the bar, for a machine without the collection")
         (cons (image-home-path ".config/rofi/config.rasi")
               "the launcher, for a machine without the collection")
         ;; The two session files: the portal's back ends - GNOME's segfaults
         ;; under Niri on Debian - and the PATH that reaches ~/.local/bin.
         (cons (image-home-path ".config/xdg-desktop-portal/niri-portals.conf")
               "which portal back end answers")
         (cons (image-home-path ".config/environment.d/10-heks-path.conf")
               "the PATH a session's programs are found on")
         ;; The boot menu: without the theme it is GRUB's own grey, without the
         ;; entries there is no rescue shell, and without the defaults there is
         ;; no kernel command line at all.
         (cons (grub-theme-path) "the boot menu's theme")
         (cons (grub-background-path) "the picture behind the boot menu")
         (cons (grub-entries-path) "the boot menu's own entries")
         (cons "/etc/default/grub" "the boot menu's defaults")
         (cons "/etc/sv/socklog-unix/run"
               "the syslog the services write to"))
   ;; The prompt's session list, one entry per session (heks-linux greeter)
   ;; offers: a machine that packs without them has a prompt with one session and
   ;; no way to pick another.
   (map (lambda (session)
          (cons (format #f "~a/~a" greeter-session-dir
                        (greeter-session-filename session))
                (format #f "the ~a session" (car session))))
        greeter-sessions)))

;; The commands the packed image must answer with.  `guix' and `maak' are absent
;; on purpose: the image carries the Void packages and the tools that install the
;; stores, and the stores themselves are built after the disk is written.
(define image-required-commands
  '("nix" "niri" "labwc" "kitty" "emacs"
    ;; The fallbacks the session starts when the collection's own programs are
    ;; not there: the bar, the launcher and the notification daemon.  They are
    ;; distribution packages on both targets, so a medium without them is a
    ;; session with no bar and no message rather than one bar less.
    "waybar" "rofi" "mako"
    "cryptsetup" "mkfs.btrfs" "mkfs.ext4" "grub-install"
    "parted" "dialog" "heks-install" "heks-setup" "heks-render"
    "heks-snapshot"
    ;; The virtual machines, asked as the three commands a host is: the monitor
    ;; a guest runs on, the client that talks to the daemon, and the window a
    ;; person opens.  A package list that named them and an image that did not
    ;; carry them is a build that says so here rather than a machine whose
    ;; `virt-manager' is a command nobody has.
    "qemu-system-x86_64" "virsh" "virt-manager"))

;; What `heks-setup' must have produced in the account's home.  It is the old
;; build check, moved to the machine that renders the files: a setup that stops
;; before this is a desktop that boots to a bar-less session.
(define image-rendered-paths
  '((".config/niri/config.kdl" . "the compositor's configuration")
    (".config/balkr/settings.scm" . "the bar's configuration")
    (".config/balkr/labwc-settings.scm" . "the floating session's bar")
    (".config/gagn/settings.scm" . "the desktop cards' configuration")
    (".config/gna/settings.scm" . "the notification daemon's configuration")
    (".config/hittir/settings.scm" . "the launcher's configuration")
    (".config/kveld/settings.scm" . "the night light's configuration")
    (".config/loka/settings.scm" . "the lock screen's configuration")
    (".config/skyla/settings.scm" . "the wallpaper engine's configuration")
    (".config/vindauga/settings.scm" . "the display studio's configuration")
    ;; The surfaces the prompt's sessions and their programs start with: a
    ;; render that wrote the tiling session and stopped there leaves the second
    ;; one with no keybindings, the notifications at mako's defaults and the
    ;; dock with no shelf to draw.
    (".config/labwc/rc.xml" . "the stacking session's configuration")
    (".config/mako/config" . "where a notification is drawn")
    (".config/gtk-3.0/settings.ini" . "the toolkit's palette")
    (".config/lambdock/settings.scm" . "the dock's definition")
    ;; The two programs the menus and the keys name by their bare name: a
    ;; session whose keys open nothing is a render that stopped before these.
    (".local/bin/heks-capture" . "the capture stack")
    (".local/bin/heks-theme-menu" . "the palette picker")
    (".local/bin/heks-session-start" . "what a session starts")
    (".bashrc" . "the shell")
    (".emacs.d/init.el" . "the editor")
    (".local/share/icons/Tela" . "the icon themes")))

;; What a finished setup must have on the account's PATH.  The collection's
;; programs are here because they arrive from the same flake and are what the
;; session is used with: a render that installed the bar and not the dock
;; leaves a desktop one edge emptier than the one this tree describes.
(define image-rendered-commands
  '("guix" "maak"
    "balkr" "gagn" "gna" "hittir" "kveld" "loka" "skyla" "vindauga"
    "lambdock"))

;; ===========================================
;; The packages
;; ===========================================

;; base-system is Void's own "a machine that boots" package, dracut is the
;; initramfs generator Void uses, and the kernel is the parameter above.  The
;; disk tools are here because the install path this image documents is a
;; LUKS2 volume with BTRFS inside it, booted by GRUB: a rootfs that cannot
;; format, open or boot its own disk is only half an installed system.  What
;; is *not* here: a desktop metapackage, a display manager, a browser.
(define (image-base-packages)
  "Return the packages: a system, an initramfs, a kernel, and its disk tools."
  (list "base-system" "dracut" (image-kernel)
        ;; The clock is one of the few things a machine cannot be wrong about
        ;; quietly: a certificate is valid over a window, so a first boot in
        ;; 1970 fails every fetch - the Guix installer included - with an error
        ;; about TLS rather than about the time.  chrony keeps it right from the
        ;; first minutes on the network.
        "chrony"
        ;; The disk tools are here because the medium installs itself: it
        ;; partitions with parted, formats the boot partitions, opens a LUKS2
        ;; container, makes BTRFS inside it, and installs a boot loader for
        ;; whichever firmware the machine has.  Void splits GRUB by target, and
        ;; until 2.12 the BIOS modules were a package of their own: `grub-i386-pc'
        ;; is not published any more, `grub' installs /usr/lib/grub/i386-pc
        ;; itself, and naming the old subpackage stops the install at
        ;; "ERROR: Package 'grub-i386-pc' not found in repository pool."
        ;; `grub-x86_64-efi' still carries the modules the UEFI path reads.
        "cryptsetup" "btrfs-progs" "e2fsprogs" "parted" "dialog"
        "grub" "grub-x86_64-efi" "dosfstools" "efibootmgr"
        ;; The locales.  Void's glibc carries C and POSIX and nothing else, so a
        ;; machine that answered "the language is nl_NL" without this package
        ;; has a LANG no program can resolve: the desktop falls back to C, and
        ;; the answer the wizard took the trouble to check does nothing at all.
        ;; The package is the prebuilt set, so nothing is generated at boot.
        "glibc-locales"))

;; What the build needs to finish itself: git clones the checkouts, curl
;; fetches, guile renders and nix installs the shell the distribution does not
;; carry.  A machine does not need these to run the desktop, which is why they
;; are the toolchain and not the session - and why a workstation's own list
;; carries the compilers this one leaves out.
;;
;; wget and gnupg are here for the Guix installer `heks-setup' runs: wget
;; downloads the signing key and the tarball, and gpg verifies them.  Without
;; the pair the installer stops before it installs anything.
(define image-toolchain-packages
  '("curl" "git" "gnupg" "guile" "nix" "wget"
    ;; dracut strips the initramfs when `strip' is on PATH and says so when it
    ;; is not - `Could not find strip. Not stripping the initramfs.' - which is
    ;; the difference between a generic image of every module and all of
    ;; `linux-firmware' being a hundred-odd megabytes and it being three times
    ;; that.  It is here for the installs after this one as well: the kernel's
    ;; hook runs on every upgrade of the installed machine.
    "binutils"))

;; What a machine needs to reach a network, and to be reachable from one.
;;
;; The kernel's own drivers ship with the kernel; what a card loads afterwards
;; is firmware, and a card without it is a device that never appears.  The
;; `linux-firmware' meta package is the whole bundle Void splits - amd, the
;; network blobs (Intel, MediaTek, Atheros, Realtek) and broadcom - because the
;; firmware must be there before the interface exists: nothing on a live medium
;; can know which card this machine has, and a wireless device that is missing
;; its firmware is not a device a person can then install one for.
;;
;; The cost is real and worth naming: half a gigabyte, in the medium and in the
;; installed system, where it is what makes the machine's own network work on
;; the first boot rather than after a trip to another machine for a download.
;; What is *not* here: `linux-firmware-intel', `-nvidia' and `-qualcomm' (GPU
;; and SoC microcode, no network in them), and `broadcom-wl-dkms', the non-free
;; driver for the oldest Broadcom cards - it compiles against a running kernel,
;; which a live medium has no toolchain for, and `brcmfmac' covers the rest.
(define image-network-packages
  '("linux-firmware"
    ;; The supplicant NetworkManager drives.  It comes in with NetworkManager as
    ;; a dependency; naming it here is what keeps wireless working if that ever
    ;; stops being true.
    "wpa_supplicant"))

;; The packages this project builds for Void, rather than fetches.
;;
;; The collection's programs and maak are Void packages in their own trees, and
;; this repository keeps the copies it builds in `packaging/void/' - see
;; `maak xbps-build', which leaves the built .xbps files in `dist/xbps'.  The
;; build installs whatever it finds there - every program in
;; `collection-desktop-names' and every Guile library in
;; `collection-library-managers' - so an image made after that task carries the
;; bar, the cards, the notification daemon, the launcher, the night light, the
;; lock screen, the wallpaper engine, the dock, the task runner and the command
;; line tools on the medium, and in the system the medium installs, instead of
;; fetching them from the two stores after the disk is written.
;;
;; Nothing here is required.  A build that did not run `maak xbps-build` has no
;; directory to read, and is exactly the image it was before: the render fills the
;; desktop from the Nix list, which is what every other machine does.
(define image-xbps-dir
  (make-parameter "dist/xbps"))

(define (image-packages)
  "Return every package the image carries, deduplicated and sorted.

The session, the desktop, the command line and the fonts come from
@code{(heks-linux packages xbps)}'s own lists, so an image and a hand-installed
machine cannot disagree about what the desktop is.  The greeter and the
medium's own window are read here rather than taken from that module's union
because mklive.sh is handed names, not a backend - the prompt is greetd's, and
cage is what gives the medium's tty2 menu a screen.  The repositories come
from the same module for the same reason: the non-free tree is enabled by a
package, and the image installs it, so the system the medium unpacks has it."
  (map xbps-package-name
       (package-sorted-set
        (append (image-base-packages)
                image-toolchain-packages
                image-network-packages
                (heks-linux-repository-xbps)
                greeter-packages
                plymouth-packages
                ;; The syslog the services' log/run scripts write to, and the
                ;; kernel's ring buffer beside it: see (heks-linux logging).
                logging-packages
                ;; Not the prompt's: heks-live-gui is a kiosk window on the
                ;; medium's second console, and cage is what opens it.
                (list "cage")
                (heks-linux-session-xbps)
                (heks-linux-desktop-xbps)
                (heks-linux-cli-xbps)
                (heks-linux-font-xbps))
        xbps-package-name)))

;; ===========================================
;; What the build runs inside the image
;; ===========================================

;; The machine a rendered script runs on, which is not the machine that renders
;; it.  `init-system' answers with the host's own init system, and the build runs
;; on whatever a developer has - a config.sh full of `systemctl enable' would
;; stop at its first service inside a Void chroot with "systemctl: command not
;; found", leaving a rootfs whose services were never enabled.  So every script
;; this module renders for its own image says runit, and the one image that is
;; not Void - Debian's medium, in (heks-linux image debian) - says systemd there.
(define (as-void-target thunk)
  "Call @var{thunk} with the init system the image this module describes runs."
  (parameterize ((init-system 'runit)) (thunk)))

(define (image-script-prelude)
  "Return the shell every phase is written in: one log, one way to fail."
  (format #f "#!/bin/bash
# ====== Heks-Linux image build ======
#
# auto-generated file, DO NOT EDIT!
#
# Runs inside the target's chroot while the image is being built: as root, with
# the network up and with no init system running - so it may write files and
# enable the services the installed machine will start at boot.  Nothing here
# starts a daemon.  Guix is the exception to `no store in this image': the build
# runs the project's own installer, because a machine installed from this medium
# should have `guix' on its first boot.  The *pin* is still the machine's, and
# `heks-setup' is what pulls it.

set -euo pipefail

LOG=~a
install -d -m 755 \"$(dirname \"$LOG\")\"
touch \"$LOG\"

log() { printf '[heks-image] %s\\n' \"$*\" | tee -a \"$LOG\"; }
phase() { log ''; log \"========== $* ==========\"; }

# One way to fail, and it names the command that stopped it.
die() { log \"FAILED: $*\"; log \"the whole record is $LOG\"; exit 1; }
trap 'die \"line $LINENO: $BASH_COMMAND\"' ERR
"
          image-build-log))

;; The services the session needs at boot.  The command per service comes from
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
(define image-services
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
            ;; ONE service and not three: Void ships virtlogd and virtlockd
            ;; beside libvirtd, and libvirtd starts the one it needs.
            "libvirtd"
            "heks-snapshot" "plymouth-quit" "greetd")
          logging-services))

;; What the medium does not start of those.  The medium exists to install, so it
;; boots into the installer on tty1 and leaves greetd out: a graphical prompt
;; over a desktop that has not been rendered yet is a black screen with a login
;; box on it, and it would want the console the installer draws on.  Its root is
;; a squashfs, so it has no BTRFS subvolume to snapshot and nothing to roll back
;; to either, and a snapshot service there would log a failure at every boot.
;;
;; plymouth-quit is here for a different reason: mklive enables the services it
;; is handed before it copies the payload, so a service that lives in this tree
;; and not in a package is a name it refuses.  The medium still quits its splash
;; - the link is shipped in the payload's own half instead.
(define image-live-excluded-services
  '("greetd" "heks-snapshot" "plymouth-quit"))

(define (image-live-services)
  "Return the services the live medium enables at boot."
  (remove (lambda (service)
            (member service image-live-excluded-services))
          image-services))

(define (image-service-lines)
  "Return one line per service that enables it at boot, and the console greetd takes.

The first console has one owner.  greetd draws the prompt there, so Void's getty
for that console is a second program writing to the same screen - two prompts
are no prompt.  The gettys on the other consoles stay, and that is what makes
@kbd{Ctrl+Alt+F4} a login with a shell on it on a machine whose session will not
start.

Two things park that getty, and they are not the same thing twice.  The link is
removed here, so the payload the medium installs does not carry one - and the
payload also carries a @file{down} file beside the getty, because the installer
ends with @command{xbps-reconfigure -fa}: that re-runs runit-void's post-install,
which re-links every getty whose @file{down} file is absent, and a getty that
came back at the end of the install drew a login prompt under greetd's box.

nix-daemon is not in @code{image-services} because its service ships with the
nix package rather than living in this tree: a machine whose package did not
carry one says so in the log and boots without Nix, which is what the desktop
does with the store anyway - it is the development tooling, not the session."
  (string-append
   (string-join
    (map (lambda (service)
           (string-join (service-enable-command service) " "))
         image-services)
    "\n")
   "\n"
   ;; Tolerated rather than required, hence the `||' the other lines do not
   ;; need: the link is the same one every other service gets.
   (format #f "~a 2>/dev/null || log \"nix-daemon service missing\""
           (string-join (service-enable-command "nix-daemon") " "))
   "\n"
   (string-join (service-disable-command (image-greetd-getty)) " ")))

;; The console greetd draws on, spelled the way Void's getty for it is: the
;; getty that has to be parked and the terminal the prompt takes are one
;; console, and a second spelling of it is how the two stop matching.
(define (image-greetd-getty)
  "Return the name of Void's getty service for the console greetd takes."
  (format #f "agetty-tty~a" (greeter-vt)))

;; elogind's second starter, taken away in stage 1.  A parameter like the other
;; payload names: the spec reads the file by the same name the build writes.
(define image-elogind-core-service-filename
  (make-parameter "11-heks-elogind.sh"))

;; The packages' own session entries, taken away for the same reason and in the
;; same place: niri ships one whose Exec is `niri-session', and on runit that
;; script finds no service manager to hand the session to and exits - a session
;; picked from the prompt would end where it started.  labwc's own entry works,
;; but it is a second entry for the session this tree lists, and a menu that
;; asks the same question twice is a menu somebody answers wrong.  Stage 1 is
;; where it holds: an upgrade that writes the files back is undone by the next
;; boot, which a build-time removal would not be.
(define image-sessions-core-service-filename
  (make-parameter "12-heks-sessions.sh"))

(define (image-sessions-core-service)
  "Return the stage 1 script that leaves the prompt one entry per session.

The list a person picks from is @code{greeter-sessions}, rendered into
@file{/usr/share/wayland-sessions} by this build: the entries this tree writes
are the ones whose commands work here, so the packages' entries are noise at
best and a session that cannot start at worst."
  "#!/bin/sh
# ====== Heks-Linux: one entry per session ======
#
# auto-generated file, DO NOT EDIT!
#
# (heks-linux greeter) renders the sessions this system offers into
# /usr/share/wayland-sessions, with the command that starts each one on runit.
# A package's own entry is either a duplicate of one of those or, for niri,
# `Exec=niri-session' - a wrapper that wants a service manager this system does
# not run and exits without starting the compositor.  Removing them here, before
# the prompt reads the directory, is what leaves one entry per session.
rm -f /usr/share/wayland-sessions/niri.desktop
rm -f /usr/share/wayland-sessions/labwc.desktop
")

;; shadow's own PAM file for `chpasswd', replacing the one Void's package
;; installs.  Void gives every account tool the `chage' stack, whose password
;; line is `pam_permit', and `chpasswd' walks PAM unless it is handed a crypt
;; method - so on a stock Void machine `chpasswd user:password' exits 0 having
;; changed nothing, which is a silent way to leave an account locked.  This is
;; the file shadow ships and documents, and /etc/pam.d is in shadow's
;; `conf_files', so an upgrade leaves it alone instead of putting the silent one
;; back.  The installer does not depend on it: it names the crypt method.
(define image-chpasswd-pam-filename
  (make-parameter "chpasswd"))

(define (image-chpasswd-pam)
  "Return @file{/etc/pam.d/chpasswd}, as shadow documents it.

@code{pam_rootok} lets root through without a second password,
@code{pam_permit} is the account check every account tool shares, and the
password line is the machine's own stack - the one @command{passwd} uses."
  "#%PAM-1.0
auth		sufficient	pam_rootok.so
account		required	pam_permit.so
password	include		system-auth
")

;; Void's `nix' package writes a @file{/etc/nix/nix.conf} with the build users
;; group in it and nothing else.  The commands the desktop's own tasks use -
;; @command{nix profile add}, and the flake at the root of a checkout - are
;; experimental, and Nix refuses them until a file names them; the failure is a
;; sentence about a feature, which reads as a broken task rather than a machine
;; that was never configured for it.  The file is the image's, so the store works
;; before anything asks it for a package, and @file{/etc/nix/nix.conf} is one of
;; Void's @code{conf_files}: an upgrade leaves it alone.
(define image-nix-conf-filename
  (make-parameter "nix.conf"))

(define (image-nix-conf)
  "Return @file{/etc/nix/nix.conf}: the store's settings the desktop needs."
  "# /etc/nix/nix.conf -- written by Heks-Linux; edit (heks-linux image) instead.
#
# `nix profile' and the flake at the root of a checkout are Nix's experimental
# commands.  Every task that installs the shell, the dock and the language
# servers runs one of them, and without this line each one stops with a message
# about an experimental feature rather than about the machine.
experimental-features = nix-command flakes

# The two settings Void's package writes, kept so this file replaces it rather
# than half of it: the daemon builds as the nixbld group it created, and the
# sandbox stays off, which is how Void builds packages and what a container
# without user namespaces can do.
build-users-group = nixbld
sandbox = false
")

(define (image-elogind-core-service)
  "Return the stage 1 script that leaves elogind one starter.

elogind ships a D-Bus activation file, so a program that asks for
@code{org.freedesktop.login1} before the supervised daemon owns the name gets a
second elogind - started by dbus, without the cgroup and the runtime directories
Void's wrapper mounts for it.  That one cannot register the session it was asked
for, which is a login that fails; the runit service then finds the pid file taken
and exits with @code{already running as PID}, and runsv starts it again as fast
as it can fork - a line on the console, and a machine that never reaches a
prompt.

Removing the file is what leaves the service the only elogind.  It happens in
stage 1, before the supervisor starts, so an elogind upgrade that writes the file
back is undone by the next boot; a build-time removal would not be."
  "#!/bin/sh
# ====== Heks-Linux: one elogind ======
#
# auto-generated file, DO NOT EDIT!
#
# A second elogind is started by dbus activation, before the supervised one owns
# the name: it runs without the wrapper that mounts the cgroup elogind needs, so
# the sessions it is asked to register do not start, and the runit service exits
# with \"already running as PID\" and is started again as fast as runsv can fork.
# The file goes, and the service stays the only elogind.
rm -f /usr/share/dbus-1/system-services/org.freedesktop.login1.service
")

(define (image-checkout-lines)
  "Return the lines that clone the three projects into the live user's home."
  (let ((home (image-user-home)))
    (string-join
     (map (lambda (checkout)
            (format #f "git -C ~a/Hacking clone --quiet --depth 1 --branch ~a ~a/~a.git ~a"
                    home (cdr checkout) (image-upstream)
                    (car checkout) (car checkout)))
          (image-checkouts))
     "\n")))

;; The pictures the wallpaper engine rotates through, as the repository they come
;; from.  They are not a checkout: none of them is a program, `maak' never runs
;; inside them, and they land where `wallpaper-catalog-dir' points for the
;; installed account rather than under Hacking.
(define image-wallpaper-collection
  (make-parameter "digital-art-dreams"))

(define (image-wallpaper-clone-lines)
  "Return the shell that puts the wallpaper collection in the image's home.

The Skýla settings this tree renders name pictures by absolute path, so a
collection that arrives after the first login is a black background until it
does - and the first login is the one that has no network to fetch it with.  So
the medium carries the pictures the way it carries the compositor's config: a
shallow clone beside the other checkouts, into the directory the rendered
settings already read.

It is around five hundred megabytes, which is why it has a phase of its own and
a line that says so: a build that spends a minute there is not stuck."
  (let ((home (image-user-home))
        (name (image-wallpaper-collection)))
    (format #f "install -d -o ~a -g users ~a/.config
git -C ~a/.config clone --quiet --depth 1 ~a/~a.git ~a"
            (image-user) home home (image-upstream) name name)))

(define* (image-check-lines #:key paths commands user)
  "Return the shell that checks @var{paths} and @var{commands} and counts what is missing.

@var{paths} is a list of @code{(ABSOLUTE-PATH . WHAT-IT-IS)} pairs and
@var{commands} a list of program names asked for on @var{user}'s @code{PATH}.
The message is a person's words, so it is rendered as a double-quoted string:
\"the compositor's configuration\" inside single quotes ends the quote early and
swallows the checks after it, which is a readiness check that quietly checks
less."
  (string-join
   (append
    (map (lambda (required)
           (format #f "check_path ~s ~s" (car required) (cdr required)))
         paths)
    (map (lambda (command)
           (format #f "check_command ~a" command))
         commands))
   "\n"))

(define (image-verify-lines)
  "Return the checks that decide whether the packed image is finished.

The image carries Void, the session, the disk tools and the three commands that
finish the job on the installed machine.  The desktop's own files are not part of
this: they are rendered by `heks-setup', after the stores are built there."
  (image-check-lines #:paths image-required-paths
                     #:commands image-required-commands
                     #:user (image-user)))

(define (image-emacs-lines)
  "Return the shell that builds the editor this medium carries.

GNU Emacs from its own master branch, with the recipe of `(heks-linux emacs)' -
the same launcher the installed system keeps in its payload, so a machine built
from this medium rebuilds with the command the medium itself ran.  The build
needs a compiler, and the compiler is not what a desktop is: the phase after it
is the recipe's own `clean', which removes the build dependencies and the tree
and leaves the editor.

The check at the end is not decoration.  `make install' into a chroot can succeed
while the binary it wrote cannot run - a library it linked against was removed
with the compiler - and a medium whose editor does not answer is a medium that
boots into a desktop with no editor on it.  It asks the binary the recipe
installed, by its path: the chroot's @env{PATH} is the calling shell's, so
`command -v emacs' answered whether @file{/usr/local/bin} happened to be on the
build host's PATH, and on the machine this was written for it was not."
  (let ((script (format #f "/usr/local/lib/heks-linux/~a"
                        (emacs-build-script-filename)))
        (editor (format #f "~a/bin/emacs" (emacs-prefix))))
    (format #f "~a build
~a clean
~a --version >/dev/null 2>&1 || die 'the editor did not install'
log \"the editor came from master: $(~a --version | head -n 1)\""
            script script editor editor)))

(define (image-rendered-verify-lines)
  "Return the checks that decide whether `heks-setup' finished.

The home is spelled @code{\"$home\"} and not the image's own account: the script
is given the account to set up, and it is usually not the one the image was built
with."
  (image-check-lines
   #:paths
   (map (lambda (required)
          (cons (format #f "$home/~a" (car required)) (cdr required)))
        image-rendered-paths)
   #:commands image-rendered-commands
   #:user "$user"))

(define (image-config-script)
  "Return config.sh: the whole build inside the image, in order.

It is rendered for the machine it will run on - Void, whose services runit
starts - and not for the machine the build happens on: see
@code{as-void-target}.

The store is the one network phase that is not a clone: Guix has no package on
either of the two distributions, so the build runs the project's own installer
and the medium carries the binary installation it leaves.  That is what makes
`guix' answer on the first boot of a machine installed from this ISO.  What it
does *not* do is pull the pin - the channels this tree is tested against are
several gigabytes, they are the machine's own, and `heks-setup' fetches them
there.  Nix is a package and is installed as one."
  (as-void-target image-config-script-body))

(define (image-config-script-body)
  "Return the body of config.sh, rendered for the Void target it runs on."
  (let ((user (image-user))
        (home (image-user-home)))
    (string-append
     (image-script-prelude)
     "\n"
     (format #f "phase \"the machine\"
echo ~a > /etc/hostname
printf 'LANG=~a.UTF-8\\n' > /etc/locale.conf
ln -sfn /usr/share/zoneinfo/~a /etc/localtime || log \"no timezone database\"
# What this system is.  base-files ships /etc/os-release as a symlink into
# /usr/lib, which a package upgrade rewrites, so the link goes and a file of
# this tree's own takes its place.  /etc/issue is the line a getty prints above
# the login prompt on every console the prompt does not own.
rm -f /etc/os-release
install -m 644 /usr/local/lib/heks-linux/os-release /etc/os-release
install -m 644 /usr/local/lib/heks-linux/issue /etc/issue

phase \"the login\"
# The greeter's own file, rendered by (heks-linux greeter) and carried in the
# payload: greetd reads exactly this path.
install -d -m 755 /etc/greetd
install -m 644 /usr/local/lib/heks-linux/~a /etc/greetd/config.toml
# And the prompt's own settings, which tuigreet reads from a path of its own: a
# tuigreet that does not know a key ignores it, so this file makes the prompt
# plainer or prettier and never leaves it absent.
install -d -m 755 /etc/tuigreet
install -m 644 /usr/local/lib/heks-linux/~a /etc/tuigreet/config.toml

~a

phase \"the account\"
# The desktop is rendered into one account's home on the installed machine, so
# the account has to exist here first.  Its password is locked: the installer
# renames it and sets the one the person typed, and the live medium has an
# account of its own - nothing logs in as this one until that happens.
#
# The account reads the machine's logs: /var/log/socklog belongs to root and to
# the socklog group, and the person who owns the machine is the one who reads
# them - the group exists by now because the syslog package was installed before
# this phase ran.
#
# `libvirt' is the group that owns the virtual machines' socket: without it an
# account opens virt-manager and is told it cannot connect, which reads as a
# broken host rather than a missing group.
if ! id -u ~a >/dev/null 2>&1; then
    useradd -m -G wheel,video,audio,input,kvm,plugdev,socklog,libvirt \
        -s /bin/bash ~a
fi
passwd -l ~a >/dev/null 2>&1 || log \"no passwd tool: the account keeps no password\"
# A login shell reads .bash_profile, not .bashrc - and it is the login shell
# that puts the account's Guix profile on the PATH.  Without this line `bash -lc'
# finds no maak, and every phase of `heks-setup' after the stores is a command
# that does not exist.
if [ ! -e ~a/.bash_profile ]; then
    printf '%s\\n' '[ -f \"$HOME/.bashrc\" ] && . \"$HOME/.bashrc\"' > ~a/.bash_profile
    chown ~a:users ~a/.bash_profile
fi

phase \"the account's own files\"
# The first login has a home.  The compositor's configuration, the terminal's
# settings and the bar's travel with the image, rendered by the same modules that
# render every other file of the desktop: without them a session starts with no
# keybinding and no way to open anything, which is what a machine installed from
# this medium used to look like until `heks-setup' could reach a network and a
# store.  They are copied, not linked, because the payload is read-only in
# spirit: `heks-render' rewrites all of them for the machine this turns out to
# be, and a link into the payload would have it write there instead.
#
# The home is spelled out and not read from a variable: this script runs as the
# image's own account, which is the one rendered above, while `$home' is what
# `heks-render' and `heks-setup' read - they are handed an account, and it is
# usually not this one.  A `$home' here is a name nothing sets, and `set -u'
# answers it by ending the build in this phase.
if [ -d /usr/local/lib/heks-linux/~a ]; then
    cp -a /usr/local/lib/heks-linux/~a/. \"~a/\"
    chown -R ~a:users \"~a\"
    log \"the first login has a home: compositor, terminal and bar settings\"
else
    log 'the payload carries no home: the first login starts with niri defaults'
fi

phase \"the store\"
# Guix is the one program of the desktop that no distribution packages, and the
# medium carries it for the same reason it carries the bar: a machine installed
# from this ISO should have `guix' on its first boot, not an hour of downloads
# after it.  The build runs the project's own installer - the block `heks-setup'
# runs as well - and gives runit the daemon, which the installer does not know.
#
# What is *not* here is the pin: `guix pull' of the channels this tree is tested
# against is a machine's own, and several gigabytes of it.  A first boot with a
# network does that, and `heks-setup' skips the install because the store is
# already there.
if [ -x /var/guix/profiles/per-user/root/current-guix/bin/guix ]; then
    log 'the store is already here'
else
~a
fi
~a
/usr/local/bin/guix --version \\
    || die 'the store did not install: the medium would boot without guix'

phase \"the editor, and the downloads beside it\"
# GNU Emacs from master, not the release Void packages: native compilation ahead
# of time, tree-sitter, and the pure GTK build that talks to the compositor
# without Xwayland.  The payload carries the recipe - the same launcher the
# installed system keeps - and this is the cold path of it: dependencies, clone,
# compile, install, and then the clean phase that takes the compiler away again.
#
# The two downloads this build also needs are fetched while it compiles, and are
# joined after it.  The editor is an hour of every core and the clones are two
# minutes of network - an hour and two minutes of wall clock bought nothing, and
# a git clone wants the opposite of what `make -j' wants.
install -d -o ~a -g users ~a/Hacking
# In a subshell, not one command at a time: `&' binds to a single command, and a
# block of three clones backgrounded that way runs the first two in the
# foreground and reports only the third.
(
~a
) &
checkouts=$!
# The pictures the settings name by absolute path, and the reason a first login
# with no network still has a wallpaper: a shallow clone into the directory the
# engine already reads, beside the checkouts rather than after them.
(
~a
) &
collection=$!
~a

phase \"the downloads that ran beside the editor\"
wait \"$checkouts\"
chown -R ~a:users ~a/Hacking
wait \"$collection\"
chown -R ~a:users ~a/.config/digital-art-dreams
log \"the collection is in the home: the first login has a wallpaper\"

# The session's own programs are not here.  The bar, the cards, the notification
# daemon, the launcher, the night light, the lock screen, the wallpaper engine,
# Lambdock is a package this repository builds -
# `packaging/void/', installed by the medium when it was built after
# `maak xbps-build' - and none of them is on the Nix list, so there is nothing to
# override: the machine has them from its own package manager, which is what
# upgrades them, and a store plays no part in a session starting.
"
             (heks-linux-hostname)
             (heks-linux-language)
             (heks-linux-timezone)
             (image-greeter-config-filename)
             (image-greeter-ui-filename)
             (image-service-lines)
             user user user home home user home
             (image-home-dir) (image-home-dir) home user home
             (image-guix-install-lines) (image-store-enable-lines)
             user home (image-checkout-lines) (image-wallpaper-clone-lines)
             (image-emacs-lines)
             user home user home)
     "\n"
     (format #f "phase \"the tools that finish the job\"
# Four commands, and they are the whole of what the medium promises: render the
# desktop, set the machine up from nothing, install this system on a disk, and
# snapshot it before and after.  They travel with the installed system as well as
# with the medium, so a disk made from this rootfs can make another one.
for tool in ~a ~a ~a ~a; do
    install -m 755 \"/usr/local/lib/heks-linux/$tool\" \"/usr/local/bin/$tool\"
done

phase \"is it ready?\"
missing=0
check_path() {
    if [ -e \"$1\" ]; then log \"ok      $1 ($2)\"; else \\
        log \"MISSING $1 ($2)\"; missing=$((missing + 1)); fi
}
check_command() {
    if runuser -u ~a -- bash -lc \"command -v $1 >/dev/null 2>&1\"; then
        log \"ok      $1 on the user's PATH\"
    else
        log \"MISSING $1 on the user's PATH\"; missing=$((missing + 1))
    fi
}
~a
[ \"$missing\" -eq 0 ] || die \"$missing thing(s) missing from the image\"
log \"ready: the session, the disk tools and the commands that set the desktop up are here\"
"
             (image-payload-script-filename)
             (image-installer-filename)
             (image-setup-filename)
             (snapshot-filename)
             user
             (image-verify-lines)))))

;; ===========================================
;; The build scripts' launchers
;; ===========================================

(define (image-guile-program)
  "Return the @command{guile} on this machine's @env{PATH}, as an absolute path.

It is the interpreter that runs the renderer, so a description rendered here finds
the same one when the build it describes is started, even as root - see
@code{image-build-launcher} for why that matters.  @code{#f} when there is none,
and the launcher has two more answers before it gives up."
  (command-output (list "sh" "-c" "command -v guile")))

(define* (image-build-launcher #:key name src form)
  "Return the shell that runs a build program of this tree, as its launcher.

What a person runs to build a medium - @file{build-rootfs.sh}, @file{build-iso.sh} -
is no longer a script: the steps are argument vectors in a module of this tree,
@code{(heks-linux image build)} for the two Void artefacts and
@code{(heks-linux image debian-build)} for the Debian one.  This file is what finds
an interpreter for that program, and it is shell for that reason alone.  It is the
program that runs when nothing else works, and a task starts it as root, which
means its @env{PATH} is root's and not the one the renderer had.

So it asks four places, in this order:

@itemize
@item @env{HEKS_GUILE}, which a person or a task sets to say which interpreter to
  use - the one escape hatch a machine needs when none of the rest is right.
@item the @command{guile} that rendered the description, by the absolute path it
  had.  A store path does not care whose @env{PATH} it is on, which is what makes
  a build started through @code{sudo} work on a machine whose root account has no
  Guile of its own - a Guix machine's, or a distribution's where Guix was
  installed into one account.
@item @command{guile} on @env{PATH}, for a description carried to another machine.
@item the project's manifest shell, when there is a checkout beside the
  description.
@end itemize

@var{src} is the payload's @file{src} inside the description, relative to the
directory the launcher is in: the modules travel with the build, so a description
copied somewhere else still runs.  @var{form} is the call, rendered with the
settings the module cannot read - the artefact's name, the container's image - and
it is one single-quoted shell word, so the launcher's shell reads none of it.

@example
(image-build-launcher #:name \"build-iso.sh\"
                      #:src \"config/includes.chroot/usr/local/lib/heks-linux/src\"
                      #:form \"((@ (heks-linux image debian-build) debian-build-main) (cdr (command-line)))\")
@end example"
  (format #f "#!/usr/bin/env bash
# ====== Heks-Linux: ~a ======
#
# auto-generated file, DO NOT EDIT!
#
# The build is a program of this tree; this file is what finds an interpreter for
# it.  It is started as root by `maak', so it may not assume the PATH that
# rendered it: HEKS_GUILE, then the interpreter that rendered this description,
# then the one on PATH, then the project's manifest shell.

set -eu
here=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd -P)
src=\"$here/~a\"
expr=~a
rendered=~a

if [ -n \"${HEKS_GUILE:-}\" ]; then
    interpreter=$HEKS_GUILE
elif [ -x \"$rendered\" ]; then
    interpreter=$rendered
elif command -v guile >/dev/null 2>&1; then
    interpreter=guile
elif command -v guix >/dev/null 2>&1 && [ -f \"$here/../../manifest.scm\" ]; then
    exec guix shell -m \"$here/../../manifest.scm\" -- \\
        guile --no-auto-compile -L \"$src\" -c \"$expr\" \"$here\" \"$@\"
else
    echo \"~a: no Guile to run this build with\" >&2
    echo 'Install guile, or set HEKS_GUILE to the one to use.' >&2
    exit 2
fi

exec \"$interpreter\" --no-auto-compile -L \"$src\" -c \"$expr\" \"$here\" \"$@\"
"
          name src
          (shell-single-quote form)
          (shell-single-quote (or (image-guile-program) "/nonexistent/guile"))
          name))

;; ===========================================
;; The two artefacts
;; ===========================================

(define (image-host-prelude)
  "Return the shell both build scripts open with: one directory, one namespace.

The build is the one task in this tree that runs as root and mounts things - the
host's /proc, /sys and /dev inside the target, and whatever void-mklive mounts
for itself - so it opens by taking a mount namespace of its own: a build that
dies takes its mounts with it, instead of leaving a bind mount of the host's /dev
where the next `rm -rf' walks into it.  It also moves every temporary file it
makes out of /tmp, which is a tmpfs on most machines and therefore RAM, and it
carries the one function an artefact is handed off with: its SHA-256, written
beside it."
  "set -euo pipefail

here=\"$(CDPATH= cd -- \"$(dirname \"$0\")\" && pwd)\"
self=\"$here/$(basename \"$0\")\"
# `here' is the description, `dist/image'; the checkout is the two directories
# above it, and the one thing this build reads that is not part of the
# description: `maak xbps-build' leaves the collection's own packages in
# `dist/xbps'.  Taken from `here' rather than from the directory the build was
# started in, so `bash dist/image/build-rootfs.sh' finds them anyway.
checkout=\"$(CDPATH= cd -- \"$here/../..\" && pwd)\"

# ---- the machine this runs on ----
# Every mount below this line lives in a namespace of this build's own, private
# and gone when the process is.  Without it a build that is killed - a full
# disk, an out-of-memory kill, a terminal closed at the wrong moment - leaves a
# bind mount of the host's /dev, /proc and /sys behind in the work directory,
# and the next run's rm -rf walks into them: deleting the host's device nodes,
# with every command that writes to /dev/null failing afterwards.  A machine is
# not worth a build that cannot be interrupted.
if [ \"${HEKS_IMAGE_ISOLATED:-0}\" = 0 ]; then
    if command -v unshare >/dev/null 2>&1 \\
        && unshare --mount --propagation private true 2>/dev/null; then
        echo \"==> isolated: this build's mounts go when it does\"
        HEKS_IMAGE_ISOLATED=1 exec unshare --mount --propagation private -- \"$self\" \"$@\"
    fi
    echo \"==> no mount namespace on this host: a build that dies leaves its mounts behind\" >&2
fi

# /tmp is a tmpfs on most machines, and a tmpfs is RAM: a base rootfs, an
# unpacked copy of it and a squashfs image beside them are several gigabytes
# held in memory before they are written, which is a machine that swaps itself
# to a standstill rather than a build that fills a disk.  Temporary files go
# beside the build, on the filesystem the build is on.
tmp=\"$here/tmp\"
install -d \"$tmp\"
export TMPDIR=\"$tmp\"

mklive=\"${MKLIVE_DIR:-$here/void-mklive}\"

# void-mklive installs and queries packages with xbps, which a host that is not
# Void does not carry.  A static build beside this script is what the build uses
# when it is there - the whole point of building from another distribution - and
# a host that has xbps of its own is not disturbed.
if [ -d \"$here/xbps-static/usr/bin\" ]; then
    PATH=\"$here/xbps-static/usr/bin:$PATH\"
    export PATH
fi

# void-mklive configures packages by chrooting into the target, and builds the
# medium's EFI loader by handing GRUB's grub-mkstandalone to xbps-uchroot.  Both
# xbps - which writes a package's INSTALL script - and grub-mkstandalone make
# their temporary files in $TMPDIR.  The TMPDIR exported above is a path on this
# machine, so inside the target it does not exist: a package's post-install step
# dies with \"INSTALL script failed to execute the post ACTION: No such file or
# directory\" and the EFI loader with \"cannot make temporary directory\", which
# is the last step of a medium that took an hour.  A wrapper that clears TMPDIR
# gives the target its own /tmp and leaves the disk-backed directory to the
# host, which is what the export above is for.
if [ -z \"${HEKS_IMAGE_TMPDIR_SHIM:-}\" ]; then
    for tool in chroot xbps-uchroot xbps-uunshare; do
        real=\"$(command -v \"$tool\")\" || continue
        printf '#!/bin/sh\\nexec env -u TMPDIR %s \"$@\"\\n' \"$real\" > \"$tmp/$tool\"
        chmod 755 \"$tmp/$tool\"
    done
    PATH=\"$tmp:$PATH\"
    HEKS_IMAGE_TMPDIR_SHIM=1
    export PATH HEKS_IMAGE_TMPDIR_SHIM
fi

# checksum FILE: write FILE.sha256 beside it and print what it says.
#
# A medium or a rootfs handed to somebody else is only worth what can be
# checked, and the check is the one `sha256sum -c' does: the digest names the
# artefact's own file name, so it is written from the artefact's directory and
# verifies wherever the two end up together.  Both artefacts get one, because the
# tarball is what the medium installs and the ISO is what carries the tarball.
checksum() {
    local file=\"$1\" dir base
    [ -f \"$file\" ] || {
        echo \"no such artefact: $file\" >&2
        return 1
    }
    dir=\"$(CDPATH= cd -- \"$(dirname \"$file\")\" && pwd)\"
    base=\"$(basename \"$file\")\"
    ( cd \"$dir\" && sha256sum \"$base\" > \"$base.sha256\" )
    echo \"==> sha256\"
    cat \"$dir/$base.sha256\"
}
")

(define (image-rootfs-script)
  "Return build-rootfs.sh: the installed system, as a tarball.

This is the half void-mklive does not do: mkrootfs.sh builds a base from
packages and stops, so the build unpacks it, installs the desktop with xbps,
runs config.sh in the chroot and packs the result."
  (format #f "#!/bin/bash
# ====== Heks-Linux: the installed system ======
#
# auto-generated file, DO NOT EDIT!

~a
arch=\"~a\"
out=\"$here/~a-~a-rootfs.$arch.tar.xz\"
work=\"$here/work-rootfs\"
# Uncompressed on the way through: this file is unpacked seconds after it is
# written, so the xz pass mkrootfs.sh runs by default is work deleted before the
# build reads it - and `-9' on a couple of gigabytes is minutes of every core.
# The artefact this build *keeps* is compressed at the other end, once.
rootfs=\"$here/work-base.tar\"

# The editor's build tree, kept between builds.  GNU Emacs from master is the
# hour of this build, and a second build of a medium whose master has not moved
# fetches the same commit: the tree is mounted into the target at the path the
# recipe uses for an image, so `git reset --hard' leaves every object in place
# and `make' compiles only what changed.  It lives beside the build rather than
# in the target, which is also why the medium does not carry it and why the
# recipe's clean leaves it alone.
emacs_cache=\"$here/emacs-build\"
emacs_tree=\"$work/var/tmp/heks-emacs-build\"

# The three filesystems the configuration phase cannot run without, mounted into
# the target and unmounted on the way out.  Recursive and slave, the way a
# chroot is mounted: a plain bind of /dev leaves out /dev/pts and /dev/shm, and
# without --make-rslave the target could unmount the host's own mounts from
# inside.  The trap is what makes an aborted build clean up after itself.
pseudofs=\"proc sys dev\"

mount_pseudofs() {
    for tree in $pseudofs; do
        install -d \"$work/$tree\"
        mount --rbind \"/$tree\" \"$work/$tree\"
        mount --make-rslave \"$work/$tree\"
    done
    install -d \"$emacs_cache\" \"$emacs_tree\"
    mount --bind \"$emacs_cache\" \"$emacs_tree\"
}

# unmount_tree PATH: unmount PATH and everything under it, and detach what `-R'
# gave up on.  `-R' stops at the first child it cannot unmount - one mount in
# /dev that this namespace does not know is enough - and leaves the whole tree
# mounted, and the packing step's `rm -rf --one-file-system' then refuses to walk
# into it: the build ends after four gigabytes of tarball are written, saying
# `rm: skipping ...' and nothing else.  A detached mount is not a mountpoint, so
# the directory underneath it is what gets deleted.
unmount_tree() {
    umount -R -f \"$1\" 2>/dev/null || true
    if mountpoint -q \"$1\"; then
        umount -l \"$1\" 2>/dev/null || true
    fi
}

umount_pseudofs() {
    unmount_tree \"$emacs_tree\"
    for tree in $pseudofs; do
        unmount_tree \"$work/$tree\"
    done
}
trap umount_pseudofs EXIT
trap 'exit 130' INT TERM

[ -x \"$mklive/mkrootfs.sh\" ] || {
    echo \"void-mklive is not here. Clone it first:\" >&2
    echo \"  git clone https://github.com/void-linux/void-mklive $mklive\" >&2
    exit 1
}

echo \"==> the base: mkrootfs.sh ($arch)\"
# void-mklive's scripts open with `. ./lib.sh', so they run from their own
# directory and not from wherever the caller stands.  Every path they are handed
# is absolute for that reason.
cd \"$mklive\"
# void-mklive caches the packages it downloads under the current directory - by
# default that is its own checkout, where a retry after a failure would fetch a
# gigabyte again into a directory a re-clone would throw away.  Keep the cache
# beside the build instead.
export XBPS_CACHEDIR=\"--cachedir=$here/xbps-cache/$arch\"
install -d \"$here/xbps-cache/$arch\"

# Low priority: this build runs for an hour beside a desktop somebody is using.
nice -n 19 ./mkrootfs.sh -b base-system -z none -r \"~a\" -o \"$rootfs\" \"$arch\"

echo \"==> unpacking it\"
# A mount from a build that died here is not deleted: rm would descend into it
# and delete the host's own filesystem instead of the work directory.  It stops
# the build with the one command that cleans it up.
for tree in $pseudofs; do
    if [ -e \"$work/$tree\" ] && mountpoint -q \"$work/$tree\"; then
        echo \"FAILED: $work/$tree is still a mount from a build that did not finish\" >&2
        echo \"  clean it up first: maak image-clean\" >&2
        exit 1
    fi
done
if [ -e \"$emacs_tree\" ] && mountpoint -q \"$emacs_tree\"; then
    echo \"FAILED: $emacs_tree is still a mount from a build that did not finish\" >&2
    echo \"  clean it up first: maak image-clean\" >&2
    exit 1
fi
rm -rf --one-file-system \"$work\"
install -d \"$work\"
tar -xpf \"$rootfs\" -C \"$work\"
cp /etc/resolv.conf \"$work/etc/resolv.conf\"

# The three pseudo filesystems, mounted here and kept until the packing.  They
# are not a convenience of the configuration phase: a package's post-install hook
# is a program, and the kernel's own runs dracut, which reads /proc to see what
# the machine has and needs /dev/fd for the process substitutions in its module
# scripts.  Without them the hook still writes an initramfs - a warning, and an
# image built for a machine with no devices - and the medium carries it.
#
# The editor's build tree is mounted with them and is the one mount that outlives
# the build: it is a cache, and a second build pays the hour only when Emacs'
# master has moved.
echo \"==> the editor's build tree: $emacs_cache (kept between builds)\"
mount_pseudofs

# The initramfs's own settings, in the target before the kernel's hook reads
# them.  The payload copy below lands after the packages are installed, which is
# one kernel too late.
install -D -m 644 \"$here/root/etc/dracut.conf.d/~a\" \\
    \"$work/etc/dracut.conf.d/~a\"

# mkrootfs.sh reconfigures the base itself and does not stop when a package
# fails there, so the tarball it hands back can hold a package that was never
# configured: the error scrolls past among a hundred lines of downloads, and the
# image packed from it boots into a system whose post-install steps never ran.
# 'uu' is xbps's word for unpacked and not configured.
unconfigured=\"$(chroot \"$work\" xbps-query -l | awk '$1 == \"uu\" { print $2 }')\"
[ -z \"$unconfigured\" ] || {
    echo \"FAILED: the base rootfs never configured: $unconfigured\" >&2
    exit 1
}

echo \"==> the packages xbps does not put in a base\"
# A repository publishes its packages before the index that names them, so for
# the minutes in between the index a mirror serves still names the version it
# has just replaced while that version's files are already gone, and xbps stops
# on
#
#   ERROR: [trans] failed to download `wireplumber-0.5.18_1' signature from
#   `https://repo-default.voidlinux.org/current': Not Found
#
# which reads like a package that does not exist and is a mirror in the middle
# of a publish.  Nothing in this description is wrong when it happens, and it
# is not a reason to lose an hour of downloads, so the install is asked three
# times, five seconds apart and then ten: an attempt drops the index the chroot
# cached, which makes the next sync fetch the one written after the packages
# were, and the artifacts already downloaded are reused.  A mirror that is
# merely having a bad minute - the same host answered `502' to the Guix
# download on the run that produced this - is what the wait is for.  A real
# failure - a name xbps has never carried - is still a failure, and the message
# below says which of the two it was.
packages=\"$(tr '\\n' ' ' < \"$here/~a\")\"
attempt=1
while :; do
    if chroot \"$work\" xbps-install -Suy --yes $packages; then
        break
    fi
    if [ \"$attempt\" -ge 3 ]; then
        echo \"FAILED: the packages did not install, three times.\" >&2
        echo \"  If the error names a version the repository no longer carries, the\" >&2
        echo \"  mirror is still mid-publish: wait a few minutes and build again.\" >&2
        exit 1
    fi
    echo \"==> the index is dropped: asking the mirror again in $((attempt * 5))s\" >&2
    rm -f \"$work\"/var/db/xbps/*-repodata*
    sleep $((attempt * 5))
    attempt=$((attempt + 1))
done

echo \"==> the packages this collection builds\"
# The collection's programs and maak are Void packages, and `maak xbps-build'
# leaves the .xbps files beside the build rather than in a repository anywhere:
# they are installed here, into the target, so the medium carries the desktop's
# programs and the system it installs keeps them with the distribution's own
# package manager.  A build that did not run that task has nothing to install,
# and this says so rather than packing a machine whose bar, dock and runner are
# absent: `maak: command not found' is what a person met on a system installed
# from a medium built that way.
if [ -d \"$checkout/~a\" ] && [ -n \"$(ls \"$checkout/~a\"/*.xbps 2>/dev/null || true)\" ]; then
    install -d \"$work/tmp/heks-xbps\"
    cp \"$checkout/~a\"/*.xbps \"$work/tmp/heks-xbps/\"
    # xbps-install takes a package name and looks it up in a repository: handed
    # the path of a .xbps file it answers `not found in repository pool' and
    # stops there.  So the files are indexed into a repository of their own -
    # which is what xbps-rindex is for - and installed from it by name, one at a
    # time: a failure names the package rather than the loop, and each one still
    # gets its dependencies from the repositories the target is configured with.
    #
    # One name is asked for once.  `dist/xbps' can hold two versions of the same
    # package - an older build that was never cleared away beside the new one -
    # and a second `xbps-install' for a name the target already has answers
    # `already installed' and does nothing: xbps takes the newest version its
    # index carries, so the name is what to ask for, not the file.
    chroot \"$work\" sh -c 'xbps-rindex -a /tmp/heks-xbps/*.xbps >/dev/null || exit 1
        names=$(for package in /tmp/heks-xbps/*.xbps; do
            # lambdock-2.3.8_1.x86_64.xbps is the package lambdock.
            name=\"${package##*/}\"
            printf \"%s\\n\" \"${name%-[0-9]*}\"
        done | sort -u)
        for name in $names; do
            echo \"installing $name\"
            xbps-install -R /tmp/heks-xbps -y \"$name\" || exit 1
        done'
    rm -rf \"$work/tmp/heks-xbps\"
else
    echo \"==> no collection packages: $checkout/~a is empty, so this image carries\" \\
        \"no maak, no command line tool and no desktop program (balkr, gagn, gna,\" \\
        \"hittir, kveld, loka, skyla, vindauga, lambdock)\" >&2
    echo \"    build them first with: maak xbps-build\" >&2
fi

echo \"==> the payload\"
# The whole overlay, the way mklive.sh is handed it: whatever config.sh reads has
# been delivered here first, so the two cannot drift apart.
cp -a \"$here/root/.\" \"$work/\"
# `cp -a' carries the ownership of the account that rendered the overlay, and sudo
# skips an include directory that is not root's - silently, toke.c: \"A missing or
# insecure include dir is not a fatal error\".  A payload that ships the wheel rule
# in a directory the install's account owns is a rule sudo never opens, and an
# owner told they are not in the sudoers file with the file sitting right there.
# The files the render writes under /etc are 0644 or 0755 and read by root, which
# does not care who owns them; this one directory does.
chown -R root:root \"$work/etc/sudoers.d\"
install -D -m 644 \"$here/~a\" \"$work/usr/local/lib/heks-linux/~a\"

echo \"==> config.sh, inside the target\"
chroot \"$work\" /bin/bash /usr/local/lib/heks-linux/config.sh
umount_pseudofs

echo \"==> packing $out\"
# One filesystem, so that nothing mounted inside the target can be packed into
# the tarball: a rootfs that carries the build machine's /proc is a rootfs that
# boots into a copy of somebody else's running system.
# Compressed by every core, not one: the rootfs is a gigabyte and a half, and a
# single xz thread on it is the difference between a few minutes and a quarter of
# an hour.  `-6' is the ratio this artefact has always had - the medium carries
# this file, so its size is the ISO's size.
tar -C \"$work\" --one-file-system --xattrs -I 'xz -T0 -6' -cpf \"$out\" .
rm -rf --one-file-system \"$work\" \"$rootfs\" \"$tmp\"
checksum \"$out\"
echo \"Heks GNU/Linux: $out\"
"
          (image-host-prelude)
          (xbps-arch)
          image-name (image-version)
          (xbps-repository)
          (image-dracut-conf-filename) (image-dracut-conf-filename)
          (image-packages-filename)
          (image-xbps-dir) (image-xbps-dir) (image-xbps-dir) (image-xbps-dir)
          (image-config-script-filename) (image-config-script-filename)))

(define (image-iso-script)
  "Return build-iso.sh: the live medium, built by mklive.sh.

mklive.sh takes the package list as one argument, the payload as a directory to
copy into the rootfs, and the services to enable at boot.  It runs no
configuration phase, so the medium boots to a session that has been rendered by
heks-render and not before: the medium is how the desktop is looked at, and the
installer on it is what puts it on a disk."
  (format #f "#!/bin/bash
# ====== Heks-Linux: the live medium ======
#
# auto-generated file, DO NOT EDIT!

~a
# void-mklive makes its build directory in the current directory unless it is
# told where, and the current directory is its own checkout: gigabytes that a
# re-clone throws away.  Beside the build, like everything else.
export ROOTDIR=\"$here\"
arch=\"~a\"
out=\"$here/~a-~a-live.$arch.iso\"

[ -x \"$mklive/mklive.sh\" ] || {
    echo \"void-mklive is not here. Clone it first:\" >&2
    echo \"  git clone https://github.com/void-linux/void-mklive $mklive\" >&2
    exit 1
}

# The medium is only worth booting if it can install: heks-install unpacks this
# exact tarball, so a medium built without it is a look, not an installer.
rootfs=\"$here/~a-~a-rootfs.$arch.tar.xz\"
payload=\"$here/payload-iso\"
if [ ! -r \"$rootfs\" ]; then
    echo \"the medium cannot install without the rootfs\" >&2
    echo \"  build it first: $here/~a\" >&2
    exit 1
fi
rm -rf --one-file-system \"$payload\"
cp -a \"$here/root/.\" \"$payload/\"
# The medium's own half: the service that makes tty1 the installer, and the
# quickstart.  build-rootfs.sh copies `root/' and never this, so nothing here
# reaches an installed disk.
cp -a \"$here/~a/.\" \"$payload/\"
# Linked, not copied: the payload and the artefact are two names for one file on
# one filesystem, and a copy here is a couple of gigabytes written twice - once
# into the payload, and again by mklive into the medium's own tree.
install -d \"$payload/usr/local/lib/heks-linux\"
ln \"$rootfs\" \"$payload/usr/local/lib/heks-linux/$(basename \"$rootfs\")\"\n

# mklive.sh writes a hybrid medium: GRUB's BIOS stage in the ISO's own boot
# sector, and an EFI System Partition image beside it, which is what the
# firmware of a modern machine boots.  Nothing here chooses between the two.
# `. ./lib.sh', as above: mklive.sh runs from its own directory.
cd \"$mklive\"
# The cache this build and the rootfs build share, and that `-c' below points
# mklive at: one directory of packages, so the second install of the same
# packages is a copy out of it rather than a second download.
install -d \"$here/xbps-cache/$arch\"

# Low priority: the squashfs takes minutes of every core, and the machine this
# runs on is somebody's desktop.
#
# The medium's own GRUB and ISOLINUX menus take their background from
# void-mklive's SPLASH_IMAGE, and it is the picture the installed system's theme
# draws: the same rain, one file, two boots.
export SPLASH_IMAGE=\"$here/grub-splash.png\"

# The medium asks its question on the console: dracut starts plymouthd whenever
# the module is in the initramfs, whatever the theme, and the command line is
# the switch - `getargbool 1 plymouth.enable'.  A medium is usually booted in a
# virtual machine, which is the machine a splash cannot draw on.
# `-c': the cache this build already filled.  Left to itself mklive caches beside
# the script it runs from - a directory of its own, inside its own checkout - and
# downloads the same packages a second time: on a build here that was 352
# packages and 878 MB, of which 274 were already on disk.
#
# `-s' and `-i' are the two compressions this artefact is made of: the squashfs
# the live system is unpacked from, and the initramfs that opens it.  Both are xz
# unless HEKS_IMAGE_SQUASHFS_COMPRESSION or HEKS_IMAGE_INITRAMFS_COMPRESSION says
# otherwise - xz is the smallest and the slowest, and a build machine that would
# rather have a bigger ISO sooner runs
#
#   HEKS_IMAGE_SQUASHFS_COMPRESSION=gzip HEKS_IMAGE_INITRAMFS_COMPRESSION=lz4 maak image
#
# where each is measured in `docs/void-image.org'.
nice -n 19 ./mklive.sh \\
    -a \"$arch\" \\
    -c \"$here/xbps-cache/$arch\" \\
    -r \"~a\" \\
    -b base-system \\
    -p \"$(tr '\\n' ' ' < \"$here/~a\")\" \\
    -I \"$payload\" \\
    -C \"~a\" \\
    -S \"~a\" \\
    -s \"${HEKS_IMAGE_SQUASHFS_COMPRESSION:-xz}\" \\
    -i \"${HEKS_IMAGE_INITRAMFS_COMPRESSION:-xz}\" \\
    -k ~a \\
    -l ~a.UTF-8 \\
    -T \"Heks GNU/Linux ~a\" \\
    -o \"$out\"

rm -rf --one-file-system \"$payload\" \"$tmp\"
checksum \"$out\"
echo \"Heks GNU/Linux: $out\"
"
          (image-host-prelude)
          (xbps-arch)
          image-name (image-version)
          image-name (image-version)
          (image-rootfs-script-filename) (image-live-payload-dir)
          (xbps-repository)
          (image-packages-filename)
          (image-kernel-arguments)
          (string-join (image-live-services) " ")
          (heks-linux-keyboard-layout)
          (heks-linux-language)
          (image-version)))

(define (image-payload-script)
  "Return heks-render: the desktop's files, rendered on demand.

The live medium has no rendered desktop until this runs; an installed system
whose channel pin moved, whose home was lost or whose palette switch went wrong
uses the same command.  What it does is @code{(heks-linux render)} - eight tasks
in the order they have to happen, as data, with a case of their own in the spec -
and this file is the launcher that puts the payload on Guile's load path.  The
account is the first argument, because @command{heks-install} renames the image's
own account to the name its person chose."
  (payload-launcher "heks-linux render" #:form "(render-main)"))

;; ===========================================
;; Writing it
;; ===========================================

(define (image-live-installer-service)
  "Return the service that owns the medium's console.

runsv starts a service with a PATH and nothing else, and the installer draws
with dialog, which exits on an unknown terminal before it draws the first
screen: TERM is the difference between a wizard and a login prompt.

The service is the medium's own rather than Void's agetty-tty1 rewritten.  That
service is a symlink into the getty every console shares, and mklive copies the
payload with @command{cp -rfpP}, which follows a symlink at the *destination*:
shipping @file{agetty-tty1/run} overwrote the script of all six consoles, so each
of them ran an installer redirected at tty1 and then logged the live account in -
six logins in the first second of stage 2, which is what started logind through
dbus before the supervised one had the name and left elogind restarting every
second on the kernel console.  Void's getty is parked with a @file{down} file
instead, and this service runs the installer and gives the console back - when it
finishes, is cancelled or is refused - to a getty for the live account, which has
passwordless sudo.

The last thing before the wizard draws is the kernel console.  A daemon started
before there is a syslog to write to - elogind, when it finds another instance -
logs to @file{/dev/kmsg}, and the kernel prints that on the console the wizard is
drawing on: one line is enough to leave the first screen half drawn.  The console
loglevel belongs to the kernel and not to a tty, so lowering it once here keeps
both consoles the medium draws on clean, and the messages are kept all the same:
the ring buffer has them, and @code{nanoklogd} has sent them to
@file{/var/log/socklog/kernel}.  The installed system sets the same level from a
@file{/etc/sysctl.d} drop-in, before anything owns a console."
  "#!/bin/sh
TERM=linux
export TERM
exec >/dev/tty1 2>&1 </dev/tty1
# Critical and above still reach the console; everything else stays in dmesg.
dmesg -n 3
if [ -x /usr/local/bin/heks-install ]; then
    # A wizard that stops leaves this console to a shell, and a shell on a
    # console that was just cleared is the failure with its reason erased - the
    # one thing somebody staring at an empty prompt needs to read.  The last
    # lines of the record are printed first, and `--noclear' below keeps them
    # under the prompt instead of wiping the screen.
    /usr/local/bin/heks-install || {
        printf '\\nThe install stopped before it finished.\\n'
        printf 'The whole record is /var/log/heks-install.log:\\n\\n'
        tail -n 20 /var/log/heks-install.log 2>/dev/null || true
        printf '\\nA shell is next on this console.  heks-install runs the wizard again.\\n\\n'
    }
fi
exec agetty --noclear --autologin anon 38400 tty1
")

(define (image-live-consoles)
  "Return the consoles the medium draws on, as @code{(TTY . SERVICE)} pairs.

A console has one owner.  The installer is what tty1 is for, and a machine with
graphics gets the medium's menu on tty2; Void's getty on those two is parked with
a @file{down} file and never replaced, because mklive copies the payload with
@command{cp -rfpP}, which follows a symlink at the destination and would write
over the getty every console shares.  The remaining consoles keep their getty."
  (list (cons "tty1" "heks-installer")
        (cons "tty2" (image-live-gui-filename))))

(define (image-live-gui-filename)
  "Return the name of the medium's menu: a service, and the script it starts."
  "heks-live-gui")

(define (image-live-issue)
  "Return the banner the medium's consoles print above their login prompt.

mklive ships one of its own, and it names `void-installer' and a handbook this
medium does not carry.  This one says what is actually here: the account, the
two commands a person on a console needs, and nothing else.  The installed
system keeps the one-line banner, because `live/' is the half that never reaches
a disk."
  (format #f "~a \\r (\\n) (\\l)

The live user is anon, password voidlinux, with passwordless sudo.
heks-install puts this system on a disk.
heks-help opens the quickstart.
"
          heks-name))

(define (image-live-gui-service)
  "Return the service that owns the medium's second console.

cage is the compositor, kitty is its one window, and the window draws
@file{heks-live-gui} - the menu.  Nothing here is the desktop this medium
installs: that is rendered on the machine that keeps it, after the disk is
written, so a session on the medium would be a black screen with a login box on
it.  A window with the few things a person came here to do is what the medium can
honestly show.

Three details decide whether this is a screen or a respawn loop:

- cage needs a DRM device to start at all, so a machine whose graphics the kernel
  does not drive - a VM with none - gets the console's getty back instead of a
  compositor that restarts every second.
- runsv starts a service with a PATH and nothing else, and a Wayland compositor
  needs somewhere to put its socket: @var{XDG_RUNTIME_DIR} is set here and made
  private, because libwayland refuses to start without it.
- @option{-s} is what keeps Alt+F1 working, and Alt+F1 is the installer on tty1."
  "#!/bin/sh
TERM=linux
HOME=/root
XDG_RUNTIME_DIR=/run/heks-live-gui
export TERM HOME XDG_RUNTIME_DIR
exec >/dev/tty2 2>&1 </dev/tty2
install -d -m 700 \"$XDG_RUNTIME_DIR\"
if ls /dev/dri/card* >/dev/null 2>&1; then
    cage -s -- kitty -e /usr/local/lib/heks-linux/heks-live-gui
fi
exec agetty --autologin anon -- tty2 38400
")

(define (image-payload-path)
  "Return the payload's directory on a running system, as a program sees it.

@code{image-payload-dir} is where the build writes it - under the image's root,
in a checkout - and this is the same place once the medium has booted.  The two
are derived from @code{image-name} rather than written twice, because a launcher
that names one and a file that lives at the other is a program that does not
start.
  "
  (format #f "/usr/local/lib/~a" image-name))

(define (image-live-gui-menu)
  "Return @file{heks-live-gui}: the medium's one window, as a menu.

It is a terminal menu and not a desktop for the reason above: there is no
rendered session on the medium to show.  The menu itself is
@code{(heks-linux live-menu)} - real Scheme, with a case of its own in the spec -
and this file is the launcher that puts it on the medium's load path, so the
program the compositor starts and the program the tests run are the same one.
Every choice that ends returns to the menu, because Cancel is how a person says
\"not that one\" and a closed window would take the rest of the menu with it."
  (payload-launcher "heks-linux live-menu"
                    #:form (format #f "(live-menu-main #:version \"~a\" #:theme \"~a/~a\")"
                                   (image-version)
                                   (image-share-dir)
                                   (image-dialog-theme-filename))))

;; ===========================================
;; The modules a program on the medium loads
;; ===========================================

;; Where the modules are rendered from.  It is a parameter because a case renders
;; a payload into a scratch directory from somewhere other than the checkout.
(define image-module-source-dir
  (make-parameter "src"))

(define (module-file-names source)
  "Return every @file{.scm} file under @var{source}, as a path relative to it.

The shape is the point: Guile resolves @code{(heks-linux image)} against
@file{src/heks-linux/image.scm} and @code{(heks-linux packages xbps)} against
@file{src/heks-linux/packages/xbps.scm}, so a copy that flattened them would load
nothing.
  "
  (if (file-exists? source)
    (append-map (lambda (entry)
                  (let ((path (format #f "~a/~a" source entry)))
                    (cond
                      [(file-is-directory? path)
                       (map (lambda (name) (format #f "~a/~a" entry name))
                            (module-file-names path))]
                      [(string-suffix? ".scm" entry) (list entry)]
                      [else '()])))
                (scandir source
                         (lambda (name) (not (string-prefix? "." name)))))
    '()))

(define (image-module-source)
  "Return the directory this tree's modules are rendered from."
  (format #f "~a/heks-linux" (image-module-source-dir)))

(define* (image-module-files #:key (prefix "/usr/local/lib/heks-linux/src/heks-linux"))
  "Return the project's modules as @code{(@var{path} . @var{contents})} pairs.

@var{prefix} is where they land, as a caller sees it: the Void payload is written
by copying a tree, and the Debian description is a list of files, so the pair
form is what a caller that writes files one by one can take.

@example
(image-module-files #:prefix \"config/includes.chroot/usr/local/lib/heks-linux/src/heks-linux\")
@end example"
  (map (lambda (name)
         (cons (format #f "~a/~a" prefix name)
               (call-with-input-file (format #f "~a/~a" (image-module-source) name)
                                     get-string-all)))
       (module-file-names (image-module-source))))

(define* (install-image-modules! dir)
  "Copy the modules the medium's Guile programs load into @var{dir}'s payload.

A program on the medium that is written in Scheme - @file{heks-live-gui} and
@file{heks-render} today, @file{heks-install} next - is a launcher that puts the
payload on its load path, so the modules have to travel with the payload.  The
medium has no checkout to read them from: the desktop's own tree is cloned into
the account's home after the disk is written, and the network is not up before
it.

The whole tree is copied rather than a list of the modules one program happens to
import, because that list is a second copy of the import graph and it would be
wrong the first time a module gained a dependency.

@example
(install-image-modules! \"/tmp/heks-image\")
@end example"
  (let* ((source (image-module-source))
         (target (format #f "~a/~a/src/heks-linux" dir (image-payload-dir))))
    (for-each (lambda (name)
                (let ((to (format #f "~a/~a" target name)))
                  (ensure-directory-tree! (dirname to))
                  (copy-file (format #f "~a/~a" source name) to)))
              (module-file-names source))
    target))

(define (image-quickstart)
  "Return the quickstart the medium carries for whoever drops to a shell.

It is plain text on purpose: the one document that has to be readable before
anything is configured, on a console with no pager flags, no fonts and no
colours worth trusting."
  (format #f "Heks GNU/Linux ~a - quickstart

This medium installs the desktop on a disk.  It changes nothing until you say
so, and it carries everything the install itself needs - the disk tools, the
system it unpacks, and the wizard.

Guix travels with the medium: the build installs the binary installation the
project publishes, so `guix' answers on the installed machine from its first
boot.  What the medium does not carry is the pin - `guix pull` of the channels
this tree is tested against, a few gigabytes the machine fetches for itself -
and that is the phase that needs the network.  No network is not a failure: the
install finishes, the machine boots with `guix' on it, and heks-setup finishes
the desktop once there is one.  Nix is a package of the machine's own.

Void's non-free repository is enabled before the machine boots: the microcode,
the firmware a wireless card needs and the drivers main does not carry are one
xbps-install away.

  install        sudo heks-install

The wizard asks fourteen things - the layout, the firmware, the disk or the
partitions you made, the network, the disk passphrase, the swap file, the clock,
the language, the keyboard, the host name, the user with its password, whether
that account administers the machine, root's password and what else to leave it
ready with - and one more on a virtual machine: whether to install its
hypervisor's guest tools.  Then it shows you the plan.  It offers three layouts: one disk
encrypted (the default), one disk without the container, and the partitions you
made yourself, which it mounts and never writes.  The main menu's fourth choice
is a fully manual install: it opens a shell and prints the four steps, for a
disk laid out with cfdisk or fdisk by hand.
The network is
only asked about when the machine is not already on one:
pick the wired or the wireless interface, and a wireless network asks for its
name and its password.  That connection is copied to the new system, so the
machine is online the first time it boots.

Your wired and wireless cards work from the medium: it carries the firmware they
load (including the non-free blobs) and the supplicant NetworkManager joins a
WPA network with.

  At boot, the passphrase is typed with a US keyboard.  Use letters and digits
  you can find blind, and write the passphrase down somewhere else.

  Your disk is erased.  Every disk attached is offered; the one this medium is
  running from is refused.

What it builds: UEFI gets a GPT disk with an EFI System Partition and a boot
partition; legacy firmware gets an MBR disk.  The rest is a LUKS2 container with
BTRFS inside it, and the root, the homes and the snapshots as three subvolumes.
The passphrase is asked once, at boot, by the initramfs.

The system snapshots itself once a day: a read-only copy of the root subvolume in
/.snapshots, with the oldest deleted once there are more than 14.  heks-snapshot
list shows them, heks-snapshot create before-update takes one by hand,
heks-snapshot delete NAME removes one, and heks-snapshot cleanup throws the old
ones away.  heks-snapshot restore NAME --top=MOUNT is the way back, and it runs
from this medium rather than from the machine it restores.  The homes are not
part of a snapshot, so rolling back does not cost you today's work.

Once the stores are there, the render assembles the desktop itself - the shell,
the dock, the keyboard reference and every configuration file.  The medium can
then also leave the new system ready with the rest of the projects, the
workstation package sets, the Flatpak applications and Emacs built from master.
Those pull from the network; the first one is on by default.

  live user      anon, with passwordless sudo
  the window     Alt+F2, a menu of the same choices, on a machine with graphics
  the setup      heks-setup, if the install could not finish it
  the logs       /var/log/heks-install.log, /var/log/heks-setup.log
  this text      heks-help, or /usr/local/share/heks-linux/quickstart.txt
  the guide      the installation page of the heks-linux repository

If something goes wrong, the installer stops and names the command that failed
on the screen: the whole record is /var/log/heks-install.log.  Read it, then run
the installer again.  Nothing it does before the confirmation is permanent.
"
          (image-version)))

(define (image-dialog-theme)
  "Return the dialog theme the medium's screens are drawn with.

Every line here is a key @command{dialog --create-rc} writes: the parser refuses
a whole file over one unknown name, so this is that file with its colours
changed rather than a shorthand of it.  What changed is the point - the default
palette is cyan on blue with white bars, and a console that boots into a wizard
should look like the system it is about to install.

@code{GREEN} on @code{BLACK} for everything that is text, the border in green
too, and the title, the position indicator and the active button in @code{YELLOW}
- warm against the green - so the eye lands on the question rather than the
frame.  The buttons invert rather than change hue: dark ink on a green field."
  "# Heks GNU/Linux: green ink on a dark screen, warm where it helps.
#
# Read by dialog when DIALOGRC names it - heks-install and the medium's window
# both do - and ignored by a console that has no file to read.
use_shadow = OFF
use_colors = ON
screen_color = (GREEN,BLACK,OFF)
shadow_color = (BLACK,BLACK,OFF)
dialog_color = (GREEN,BLACK,OFF)
title_color = (YELLOW,BLACK,ON)
border_color = (GREEN,BLACK,ON)
button_active_color = (BLACK,GREEN,ON)
button_inactive_color = (GREEN,BLACK,OFF)
button_key_active_color = (BLACK,GREEN,ON)
button_key_inactive_color = (YELLOW,BLACK,OFF)
button_label_active_color = (BLACK,GREEN,ON)
button_label_inactive_color = (GREEN,BLACK,OFF)
inputbox_color = (GREEN,BLACK,OFF)
inputbox_border_color = (GREEN,BLACK,ON)
inputbox_border2_color = (GREEN,BLACK,OFF)
searchbox_color = (GREEN,BLACK,OFF)
searchbox_title_color = (YELLOW,BLACK,ON)
searchbox_border_color = (GREEN,BLACK,ON)
searchbox_border2_color = (GREEN,BLACK,OFF)
position_indicator_color = (YELLOW,BLACK,ON)
menubox_color = (GREEN,BLACK,OFF)
menubox_border_color = (GREEN,BLACK,ON)
menubox_border2_color = (GREEN,BLACK,OFF)
item_color = (GREEN,BLACK,OFF)
item_selected_color = (BLACK,GREEN,ON)
tag_color = (YELLOW,BLACK,OFF)
tag_selected_color = (BLACK,GREEN,ON)
tag_key_color = (YELLOW,BLACK,OFF)
tag_key_selected_color = (YELLOW,GREEN,ON)
check_color = (GREEN,BLACK,OFF)
check_selected_color = (BLACK,GREEN,ON)
uarrow_color = (GREEN,BLACK,ON)
darrow_color = (GREEN,BLACK,ON)
itemhelp_color = (WHITE,BLACK,OFF)
form_active_text_color = (BLACK,GREEN,ON)
form_text_color = (GREEN,BLACK,OFF)
form_item_readonly_color = (YELLOW,BLACK,OFF)
gauge_color = (YELLOW,BLACK,ON)
border2_color = (GREEN,BLACK,OFF)
")

(define (image-dialog-theme-contrast)
  "Return the same theme in white on black, with no shadow.

What changes is what a reader who cannot separate green from yellow needs: the
ink is pure white and the frame is white too, the selected row is the inverse
(black on white) rather than a second hue, and the shadow is off so the edge of
a box is a line rather than a gradient.  Every key of the green theme is here:
dialog refuses a whole file over one unknown name, and a file missing a key is a
file that draws that part of the screen in dialog's own colours."
  "# Heks GNU/Linux: white ink on black, no colour and no shadow.
#
# Read by dialog when DIALOGRC names it.  The wizard asks which of its two themes
# to draw with before it asks anything else; this is the answer for a reader who
# needs contrast rather than a palette.
use_shadow = OFF
use_colors = ON
screen_color = (WHITE,BLACK,OFF)
shadow_color = (BLACK,BLACK,OFF)
dialog_color = (WHITE,BLACK,OFF)
title_color = (WHITE,BLACK,ON)
border_color = (WHITE,BLACK,ON)
button_active_color = (BLACK,WHITE,ON)
button_inactive_color = (WHITE,BLACK,OFF)
button_key_active_color = (BLACK,WHITE,ON)
button_key_inactive_color = (WHITE,BLACK,OFF)
button_label_active_color = (BLACK,WHITE,ON)
button_label_inactive_color = (WHITE,BLACK,OFF)
inputbox_color = (WHITE,BLACK,OFF)
inputbox_border_color = (WHITE,BLACK,ON)
inputbox_border2_color = (WHITE,BLACK,OFF)
searchbox_color = (WHITE,BLACK,OFF)
searchbox_title_color = (WHITE,BLACK,ON)
searchbox_border_color = (WHITE,BLACK,ON)
searchbox_border2_color = (WHITE,BLACK,OFF)
position_indicator_color = (WHITE,BLACK,ON)
menubox_color = (WHITE,BLACK,OFF)
menubox_border_color = (WHITE,BLACK,ON)
menubox_border2_color = (WHITE,BLACK,OFF)
item_color = (WHITE,BLACK,OFF)
item_selected_color = (BLACK,WHITE,ON)
tag_color = (WHITE,BLACK,OFF)
tag_selected_color = (BLACK,WHITE,ON)
tag_key_color = (WHITE,BLACK,OFF)
tag_key_selected_color = (BLACK,WHITE,ON)
check_color = (WHITE,BLACK,OFF)
check_selected_color = (BLACK,WHITE,ON)
uarrow_color = (WHITE,BLACK,ON)
darrow_color = (WHITE,BLACK,ON)
itemhelp_color = (WHITE,BLACK,OFF)
form_active_text_color = (BLACK,WHITE,ON)
form_text_color = (WHITE,BLACK,OFF)
form_item_readonly_color = (WHITE,BLACK,OFF)
gauge_color = (WHITE,BLACK,ON)
border2_color = (WHITE,BLACK,OFF)
")

(define image-setup-filename
  (make-parameter "heks-setup"))

;; The stage 1 script that finishes an install which could not build the desktop
;; (it had no network) at the machine's first boot.  It is a *core service* and
;; not a runit service on purpose: runit restarts what exits, and a setup that
;; takes an hour or fails is not something to restart in a loop.  Stage 1 sources
;; every core service once per boot, so a failure is retried at the next boot and
;; a success removes the file.
(define image-firstboot-service-filename
  (make-parameter "50-heks-firstboot.sh"))

(define (image-firstboot-service-path)
  "Return the path the first-boot core service is installed at."
  (format #f "/etc/runit/core-services/~a" (image-firstboot-service-filename)))

(define (image-store-enable-lines)
  "Return the shell that makes both stores start at boot, on this init system.

The stores are services, not session programs: a store that only answered while
somebody was logged in would be gone at the next boot, and every task that
installs a package would fail with a socket nobody reads.

Under runit nothing ships the service.  Guix's own installer does not know
runit, so its daemon is written here; Nix's service arrives with the package
with nothing pointing at it, so it is linked like any other.  Under systemd both
units are already on the machine - Guix's installer writes and enables its own,
and Debian's `nix-bin' package ships nix-daemon's - so this only makes sure they
are enabled, and the readiness check at the end is what says whether that
worked."
  (case (init-system)
    [(runit)
     "install -d -m 755 /etc/sv/guix-daemon
cat > /etc/sv/guix-daemon/run <<'HEKS_GUIX'
#!/bin/sh
exec /var/guix/profiles/per-user/root/current-guix/bin/guix-daemon \\
    --build-users-group=guixbuild \\
    --substitute-urls=\"https://ci.guix.gnu.org https://bordeaux.guix.gnu.org\"
HEKS_GUIX
chmod +x /etc/sv/guix-daemon/run
# Guix is what renders the desktop, so its daemon is not optional here.  Nix is
# the development tooling - the language servers and the debuggers - and a
# machine without it is a desktop all the same, so its daemon is enabled only
# when the package that carries it is installed.
for service in guix-daemon nix-daemon; do
    if [ \"$service\" = nix-daemon ] \\
       && ! command -v nix-daemon >/dev/null 2>&1 \\
       && [ ! -x /usr/bin/nix-daemon ]; then
        log 'no nix-daemon on this machine: nothing to enable'
        continue
    fi
    [ -x \"/etc/sv/$service/run\" ] \\
        || die \"no /etc/sv/$service/run: $service cannot start at boot\"
    ln -sfn \"/etc/sv/$service\" /etc/runit/runsvdir/default/
    log \"$service starts at boot\"
done"]
    [(systemd)
     "for service in guix-daemon nix-daemon; do
    if [ \"$service\" = nix-daemon ] \\
       && ! command -v nix-daemon >/dev/null 2>&1 \\
       && [ ! -x /usr/bin/nix-daemon ]; then
        log 'no nix-daemon on this machine: nothing to enable'
        continue
    fi
    systemctl enable \"$service\" >/dev/null 2>&1 \\
        || log \"could not enable $service: its unit may be missing, and the check\" \\
               \"at the end will say so\"
    log \"$service is enabled at boot\"
done"]
    [else
      (error "image-store-enable-lines: unknown init system:" (init-system))]))

(define (image-guix-install-lines)
  "Return the shell that installs Guix, from the project's own installer.

Guix has no package on either of the two distributions this tree installs onto,
so it arrives the way the project publishes it: one script that fetches the
signed binary tarball, unpacks it into @file{/gnu/store}, creates the build
users, authorises the build farms' keys, and writes
@file{/usr/local/bin/guix} and @file{/etc/profile.d/guix.sh} - the two files
that make the command answer for every account.  What it does not write on this
init is the service: it knows systemd, sysv, upstart and OpenRC, says
@code{unsupported init system} on runit, and installs all the same.
@code{image-store-enable-lines} is what gives runit the daemon.

The medium runs this while it is built, so a machine installed from it has the
store on its first boot rather than an hour of downloads after it;
@code{heks-setup} runs the same text on a machine that does not have it yet, so
a hand install, an older medium and the Debian payload arrive at one store.  It
is the installer alone: the two callers guard it with the same test, and a
machine whose store is already there answers in one line."
  "# The installer is one shell script, and the host that publishes it is not the
# host to fetch it from: git.savannah.gnu.org answered nothing at all on a
# machine whose network worked, and a run died on it after a minute of waiting.
# The mirror comes first and Savannah second - it is where the script is
# published, so it is the fallback when the mirror is behind.
#
# Both of them also fail the way a network does rather than the way a file
# server does: one run met `curl: (92) HTTP/2 stream 1 reset by server' from
# Codeberg and a `502' from Savannah a second apart, and a build an hour into
# its downloads ended there with a message that read like a broken tree.  So
# each host is asked three times before the next one is tried, two seconds
# apart and then four; curl retries the failures it knows are transient
# itself, `--retry-all-errors' covers the ones it does not, and the loop is
# what keeps one host's bad minute from ending the build.
guix_installer=/tmp/guix-install.sh
guix_installer_urls=\"
https://codeberg.org/guix/guix/raw/branch/master/etc/guix-install.sh
https://git.savannah.gnu.org/cgit/guix.git/plain/etc/guix-install.sh
\"
fetch_guix_installer() {
    local attempt url
    for url in $guix_installer_urls; do
        for attempt in 1 2 3; do
            rm -f \"$guix_installer\"
            log \"fetching the guix installer from $url, attempt $attempt of 3\"
            # `bash -n' is what says the download is a whole program: the last
            # line of an installer is where the install happens, so half a file
            # is not an error this run would report - it is an install that did
            # nothing.
            if curl -fsSL --connect-timeout 10 --max-time 120 \\
                    --retry 2 --retry-delay 2 --retry-connrefused \\
                    --retry-all-errors \"$url\" -o \"$guix_installer\" \\
               && bash -n \"$guix_installer\"; then
                log \"the guix installer came from $url\"
                return 0
            fi
            log \"$url did not answer with a shell script\"
            if [ \"$attempt\" -lt 3 ]; then
                sleep $((attempt * 2))
            fi
        done
        log \"$url is not serving it: trying the next host\"
    done
    return 1
}
fetch_guix_installer \\
    || die 'no guix installer could be fetched: connect this machine, then run heks-setup again'
# The installer reads one answer per question: return to continue, one per signing
# key it cannot find, the build farms, and whether to write a Guix prompt into
# every .bashrc.  An empty line is the yes it documents (`yes '' |
# guix-install.sh'); the prompt question is always the last, and this desktop's
# shell is heks-bash's, so that one is the no.  Its init detection answers
# `unsupported init system' on Void and carries on: nothing here reads that line.
#
# shortcut: the answers are positional, so an installer that gains or loses a
# question shifts every answer; read its questions again when it changes.
printf '\\ny\\ny\\ny\\ny\\nn\\n' | bash \"$guix_installer\" \\
    || log 'the guix installer stopped: the service below and the store check are what' \\
           'say whether it worked'
log 'the guix installer is done'
/var/guix/profiles/per-user/root/current-guix/bin/guix --version >/dev/null 2>&1 \\
    || die 'the store did not install: the guix installer ran and left no guix to run'")

(define (image-store-start-condition)
  "Return the shell condition that says this script has to start the stores itself.

A booted machine has a supervisor to ask.  A chroot - the installer's case - has
the medium's supervisor under /run, which would serve a rootfs about to be
unmounted, and a rootfs has none at all: there the script starts the daemons and
they live as long as it does."
  (case (init-system)
    [(runit) "in_chroot || ! command -v sv >/dev/null 2>&1"]
    [(systemd) "in_chroot || [ ! -d /run/systemd/system ]"]
    [else
      (error "image-store-start-condition: unknown init system:"
             (init-system))]))

(define (image-store-start-lines)
  "Return the shell that asks the supervisor to start both stores.

A supervisor is asked again rather than once, because neither of the two ways
this script runs has one ready when it arrives: the first boot runs it from
stage 1, which is before runsvdir exists, and a service linked a second earlier
is one runsvdir has not picked up yet.  Asked once, `sv start' answered nothing
on a machine whose guix had already installed, and an hour of setup was thrown
away at the store - so the question is repeated until the supervisor can answer
it.

Nix is started only when it is installed: it is the development tooling, and a
machine that never installed it has nothing to start."
  (case (init-system)
    [(runit)
     "        start_service() {
            for _ in $(seq 1 30); do
                sv start \"$1\" >/dev/null 2>&1 && return 0
                sleep 1
            done
            log \"runit did not start $1\"
        }
        if [ \"$nix_available\" = 1 ]; then
            start_service nix-daemon
        fi
        start_service guix-daemon"]
    [(systemd)
     "        if [ \"$nix_available\" = 1 ]; then
            systemctl start nix-daemon >/dev/null 2>&1 || log 'systemd did not start nix-daemon'
        fi
        systemctl start guix-daemon >/dev/null 2>&1 || log 'systemd did not start guix-daemon'"]
    [else
      (error "image-store-start-lines: unknown init system:" (init-system))]))

(define (image-service-enabled-test)
  "Return the shell test that asks whether a service is enabled at boot."
  (case (init-system)
    [(runit) "    if [ -L \"/etc/runit/runsvdir/default/$1\" ]; then"]
    [(systemd) "    if systemctl is-enabled \"$1\" >/dev/null 2>&1; then"]
    [else
      (error "image-service-enabled-test: unknown init system:"
             (init-system))]))

(define (image-package-sets-manager)
  "Return the shell function that names this machine's package-sets task.

The answer is the machine's, not the medium's.  It used to be the render's: a
Void medium wrote `install-xbps' into the script and a Debian one wrote
`install-apt', which is the right answer only while the script runs on the system
its own medium installed - and `heks-setup' also runs on a machine whose disk
another distribution's installer wrote, and on one whose medium predates this
question.  So the manager is asked where it is, in the order this tree's backends
are tried, and a machine with neither prints nothing.

The task is `maak' either way, so what the sets *are* stays in one place:
@code{(heks-linux packages xbps)} and @code{(heks-linux packages apt)}."
  "package_sets_task() {
    if command -v xbps-install >/dev/null 2>&1; then printf 'install-xbps\\n'
    elif command -v apt-get >/dev/null 2>&1; then printf 'install-apt\\n'
    fi
}")

(define (image-package-sets-lines)
  "Return the shell a package set is installed with.

Run time, not render time: see @code{image-package-sets-manager}.  The job names
the store's own bin directory on its PATH first, because `maak' reaches for
`guix' by name - the pull below names its binary for the same reason - and
because this job runs as root, whose PATH at a first boot is the one the
supervisor started this script with.

The index comes first when apt is the manager, because the one a fresh install
carries is the day it was installed: an install over it is a package that is not
found, which is the failure `apt-get update' is run by hand for.  xbps syncs its
own.  A machine with neither is a line in the record: nothing after this phase is
a distribution package, so it is not a reason to stop."
  "PATH=\"${guix_root%/*}:$PATH\"
    task=\"$(package_sets_task)\"
    if [ -z \"$task\" ]; then
        echo 'no xbps or apt on this machine: the package sets are skipped'
        exit 1
    fi
    echo \"installing the package sets with $task\"
    if [ \"$task\" = install-apt ]; then apt-get update >/dev/null 2>&1 || true; fi
    cd \"$home/Hacking/heks-linux\" && maak \"$task\"")

(define (image-package-sets-report)
  "Return the line the setup writes when the package sets did not install.

It names the task this machine's manager answers to, asked the way the job asked
it, so the command a person is told to run is one the machine has - and a machine
with no manager at all is told that, rather than sent to a task it cannot run.
The line is a subshell because the template puts it after `||': a second statement
there would report whether or not anything failed."
  (string-append
   "( task=\"$(package_sets_task)\"; if [ -n \"$task\" ]; then"
   " log \"the package sets did not install: run maak $task\";"
   " else log 'the package sets did not install: this machine has no manager'; fi )"))

(define (image-checkout-clone-lines)
  "Return the shell that keeps the three checkouts current in the account's home.

A machine installed from this tree's own medium has them: the rootfs carries the
repositories, and `heks-render' runs `maak' inside them.  A machine installed by
another distribution's installer - Debian's, with this tree's payload dropped on
top - has nothing, and a person who runs `heks-setup' there should not have to
know which of the two machines they are on.  So a checkout that is not there is
cloned, into the same three directories the medium uses, from the upstream this
module names.

One that is there is fast-forwarded, because the tasks this script runs are the
checkout's own: a checkout the medium carried has the task list of the day the
medium was built, and the machine that needs a task added since - heks-bash's
`install-ble-sh', say - is exactly the one that has never heard of it.  A pull
that cannot happen is a line rather than a failure: no network, or a tree
somebody edited, still leaves the copy the rest of the script runs."
  (string-join
   (map (lambda (checkout)
          (format #f "if [ ! -d \"$home/Hacking/~a/.git\" ]; then
    log \"cloning ~a into $home/Hacking/~a\"
    runuser -u \"$user\" -- bash -lc \"install -d \\\"\\$HOME/Hacking\\\" \\
        && git clone ~a/~a.git \\\"\\$HOME/Hacking/~a\\\"\"
else
    log \"updating ~a in $home/Hacking/~a\"
    runuser -u \"$user\" -- bash -lc \"git -C \\\"\\$HOME/Hacking/~a\\\" pull --ff-only\" \\
        || log \"~a could not be updated: this runs the copy that is there\"
fi"
                  (car checkout)
                  (car checkout)
                  (car checkout)
                  (image-upstream)
                  (car checkout)
                  (car checkout)
                  (car checkout)
                  (car checkout)
                  (car checkout)
                  (car checkout)))
        (image-checkouts))
   "\n"))

(define (image-network-ready-shell)
  "Return the shell that answers whether this machine is online, as a function.

Three probes, and the order is the answer.  NetworkManager first, because the
manager that made the connection knows it has one even on a network that drops
ICMP.  Then an HTTPS request to a resolver's own address, which no DNS failure
and no captive portal's redirect can turn into a false yes, and which is the test
a filtered-ICMP network passes.  `ping' last, for the connection something else
brought up.

Ping alone was the bug this replaces: `heks-setup' asked it at its first phase
and stopped there on a network that filters ICMP - a hotel, a campus, an ISP -
so the two stores, the tooling and the render were skipped and the machine kept
the home the medium carried.  What is left behind looks installed and has
nothing in it, which is a harder thing to read than a failed install.

A machine with none of the three programs is given the benefit of the doubt:
skipping the stores is not a thing to do to a machine that could have fetched
them."
  "online() {
    # NetworkManager knows whether the connection it made is up.
    command -v nmcli >/dev/null 2>&1 \\
        && [ \"$(nmcli -t -f STATE general 2>/dev/null)\" = connected ] \\
        && return 0
    # An address rather than a name: this asks whether the network carries
    # packets, not whether DNS answers, and a resolver keeps its own HTTPS door.
    command -v curl >/dev/null 2>&1 \\
        && curl -fsS --max-time 5 -o /dev/null https://1.1.1.1 >/dev/null 2>&1 \\
        && return 0
    # And the oldest question last, which is the one a filtered network lies to.
    command -v ping >/dev/null 2>&1 || return 0
    ping -c1 -W2 1.1.1.1 >/dev/null 2>&1
}")

(define (image-setup-script)
  "Return heks-setup: the stores, and the desktop, on the machine that will use them.

Guix travels with the medium - the build installs it - so this is the half of
the build that the *pin* needs and the disk does not: `guix pull' of the channels
this tree is tested against, and the render that reads them.  Nix is a package of
the machine's own.  A machine installed from an older medium, or from a payload
that never got a store, installs Guix here from the project's own installer - the
same text the image build runs - and nothing else changes.

The home the medium carries is handed to the account before any of that, and
without clobbering a file the account already has: a machine whose medium carried
it has a session before the network is asked for, and a machine whose home was
already rendered keeps the render.

It is safe to run again: every step asks for what it needs and does nothing when
it is already there.  On a booted system runit has the two daemons running
already; in a chroot - the installer's case - the only thing that can start them
is this script."
  (let ((user (image-user)))
    (format #f "#!/bin/bash
# ====== Heks-Linux first setup ======
#
# auto-generated file, DO NOT EDIT!

set -euo pipefail

LOG=/var/log/heks-setup.log
install -d -m 755 \"$(dirname \"$LOG\")\"
touch \"$LOG\"

log() { printf '[heks-setup] %s\\n' \"$*\" | tee -a \"$LOG\"; }
phase() { log ''; log \"========== $* ==========\"; }
die() { log \"FAILED: $*\"; log \"the whole record is $LOG\"; exit 1; }
trap 'die \"line $LINENO: $BASH_COMMAND\"' ERR

~a

if [ \"$(id -un)\" != root ]; then
    echo 'heks-setup installs stores and renders a home: run it as root' >&2
    exit 1
fi

# `su' without `-' is a root shell carrying the account's PATH, and a Debian
# account's PATH has no /usr/sbin in it: the four commands Guix's installer
# checks before it installs anything - groupadd, groupdel, useradd and userdel -
# live there, so it stopped at `Missing commands' on a machine that had all four.
# Root's own directories come first, and the calling shell's stay behind them.
PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin:$PATH
export PATH

user=\"${1:-~a}\"
id -u \"$user\" >/dev/null 2>&1 || die \"no such account: $user\"
home=\"$(getent passwd \"$user\" | cut -d: -f6)\"
[ -n \"$home\" ] || die \"$user has no home directory\"

# The store's own bin directory, named rather than looked for: an account that has
# never pulled has no .config/guix/current/bin yet, and a PATH that depends on
# /etc/profile.d having been read is a step that fails for a reason nobody sees.
guix_root=/var/guix/profiles/per-user/root/current-guix/bin/guix
# A task that changes the machine rather than the account is root's, and it is
# run with that directory on PATH because `maak' reaches for `guix' by name - the
# pull below names its binary for the same reason.  This is also what keeps the
# setup askable-without-a-terminal: a task run as the account would raise a sudo
# password prompt, and at a first boot there is nobody at the console to answer
# one.
task_as_root() {
    (
        PATH=\"${guix_root%/*}:$PATH\"
        cd \"$home/Hacking/heks-linux\" || exit 1
        maak \"$@\"
    )
}

phase \"the desktop's files\"
# The medium carries a home rendered at build time - the compositor's, the
# shell's, the bar's, the second session's, the notifications', the toolkit's
# and the dock's - and this is where an installed machine gets it.  Before the
# network phase, because that phase is where a machine with no network stops,
# and a desktop that needs no download is the point of carrying the files.  They
# are copied without clobbering anything: a file the account already has is the
# newer one, and the render below writes every one of them again for the machine
# this turns out to be.  The group is left empty, which is the login group of
# the account on both of the distributions this runs on.
#
# tar says that and `cp -n' does not: coreutils has a release where `-n' means
# `--update=none-fail' - it diagnoses every file it skips and returns failure for
# it - and `set -e' turns the end of a successful copy into a stopped setup,
# after the files.  The machine then keeps a home that was handed over and loses
# the render, the applications and the shell that come after it, which is how an
# install finished with a desktop that had almost nothing on it.
# --skip-old-files skips with status 0, which is what \"the account's file wins\"
# has to mean to a script that stops on failure.
if [ -d /usr/local/lib/heks-linux/~a ]; then
    tar -C /usr/local/lib/heks-linux/~a -cf - . | tar -C \"$home\" -xf - --skip-old-files
    chown -R \"$user\": \"$home\"
    log \"the desktop's files are in the account: the session starts before any store does\"
else
    log 'this medium carries no home: the desktop arrives with the render'
fi

phase 'the network'
# Both stores arrive over it, and this machine may well have been installed
# without one: the installer runs this phase when the network is there and says
# so when it is not, and a person runs it by hand later.  Asking first is what
# turns ten minutes of failing downloads into one sentence - and asking it the
# way the wizard asks it is what keeps this phase off a working network that
# filters ICMP.
online || die 'no network: guix and nix arrive over it - connect this machine, then' \\
    'run heks-setup again'

phase 'what the stores need'
# Guix's installer builds as an unprivileged user through newuidmap and
# newgidmap.  Void's shadow package ships both; Debian puts them in a package of
# its own, so a Debian installed by Debian's installer - which is the machine
# this second-class medium makes - has neither, and the installer stops at
# 'Missing commands: newgidmap' before it installs anything.  The package
# manager is asked once, and a machine that already has the two is not touched.
if ! command -v newgidmap >/dev/null 2>&1; then
    if command -v apt-get >/dev/null 2>&1; then
        log 'installing uidmap, which the guix installer builds through'
        apt-get install -y --no-install-recommends uidmap
    else
        die 'newgidmap is missing: install the package that provides it (uidmap on' \\
            'Debian), then run heks-setup again'
    fi
fi

phase 'the stores'
# Guix is not a Void package.  It arrives from its own installer, which does not
# know runit, so the daemon's service is written here rather than expected.
if [ -x /var/guix/profiles/per-user/root/current-guix/bin/guix ]; then
    log 'guix is already installed'
else
~a
fi
# Void's nix package ships the store's settings with the build users group in
# them and the two commands this desktop installs with switched off.  A machine
# installed before the image carried the file gets the line here, so `nix
# profile add' works on either: the file is appended to, never rewritten, so
# whatever else it says stays.
nix_conf=/etc/nix/nix.conf
install -d -m 755 /etc/nix
[ -s \"$nix_conf\" ] \\
    || printf 'build-users-group = nixbld\\nsandbox = false\\n' > \"$nix_conf\"
grep -q '^experimental-features' \"$nix_conf\" \\
    || printf 'experimental-features = nix-command flakes\\n' >> \"$nix_conf\"
# Nothing below asks anything.  A command that tries reads end-of-file and
# stops where it stands instead of waiting for a keyboard on the console the
# wizard is drawing on: an install waiting for input is an install that never
# ends.
exec </dev/null

~a

# A store's binaries are the package's: Void's `nix' puts them in /usr/bin and
# leaves /nix/var/nix/profiles as the empty directory Nix's own installer would
# have filled; Debian's `nix-bin' does the same.  Named once: the start below and
# the check at the end both ask for them.
#
# Nix itself is optional, and this is where that is decided: the desktop renders
# from Guix, and Nix is where the development tooling comes from - the language
# servers, the debuggers, the database shells.  A machine that never installed it
# is a machine with a bar, a dock and a session, so the script says so once and
# carries on instead of stopping at a prompt with nothing on it.
nix_available=1
nix_daemon=\"$(command -v nix-daemon || echo /usr/bin/nix-daemon)\"
nix_bin=\"$(command -v nix || echo /usr/bin/nix)\"
[ -x \"$nix_daemon\" ] || nix_available=0
[ \"$nix_available\" = 1 ] \\
    || log 'nix is not installed: the desktop does not need it, and this script does not either'

# A store is a daemon, and the question asked about one is whether it answers: a
# socket file that exists is a daemon that once started.  Each store is asked
# through its own client.  Guix's socket is the one its daemon binds before it
# serves anything, and its path is the one its own installer makes; Nix's path
# follows settings a machine may have changed, so it is not named here at all -
# `--store daemon' makes the client ask the daemon that serves the account, and
# `ping' is the smallest question a store answers.
guix_answers() { [ -S /var/guix/daemon-socket/socket ]; }
nix_answers() {
    \"$nix_bin\" --extra-experimental-features 'nix-command' \\
        --store daemon store ping >/dev/null 2>&1
}
# Guix answers for the desktop; Nix answers only when it is installed at all.
stores_answer() { guix_answers && { [ \"$nix_available\" = 0 ] || nix_answers; }; }

if stores_answer; then
    log 'both stores already answer'
else
    # Who starts a daemon is a question about this script's surroundings.  The
    # supervisor owns both on the machine itself, and a second one started from
    # here would take the socket the service then cannot have.  In the
    # installer's chroot the supervisor under /run belongs to the medium - which
    # is why a daemon started there would serve a rootfs that is about to be
    # unmounted - so this script starts them, and the chroot is what the two
    # inodes say.
    in_chroot() { [ \"$(stat -c %d:%i /)\" != \"$(stat -c %d:%i /proc/1/root/.)\" ]; }
    if ~a; then
        /var/guix/profiles/per-user/root/current-guix/bin/guix-daemon \\
            --build-users-group=guixbuild > /var/log/guix-daemon.log 2>&1 &
        # The Nix environment is removed, and that is the whole point of this
        # line.  A login shell on this machine reads /etc/profile.d/nix-daemon.sh,
        # which exports NIX_REMOTE=daemon for clients - and a daemon that inherits
        # it resolves its own store to the socket it is about to bind, warns
        # \"daemon socket path ... is the same as the store's socket path; this
        # will fail\", and answers nothing afterwards.  The state and store
        # directories go with it: the daemon and the clients have to agree on one
        # store, and it is the one the package was built with, not one inherited
        # from whoever ran this.
        if [ \"$nix_available\" = 1 ]; then
            env -u NIX_REMOTE -u NIX_STATE_DIR -u NIX_STORE_DIR \\
                -u NIX_DAEMON_SOCKET_PATH \\
                \"$nix_daemon\" > /var/log/nix-daemon.log 2>&1 &
        fi
    else
~a
    fi
    for _ in $(seq 1 60); do
        stores_answer && break
        sleep 1
    done
    stores_answer \\
        || die 'a store did not come up: see the service status for guix-daemon and, if it' \\
               'is installed, nix-daemon, and the logs in /var/log'
    log 'both stores answer: guix and nix can install here'
fi

# The session's own programs are packages now - the medium carries them, and
# `maak install-collection' installs them anywhere else - but a machine that had
# them from a Nix profile still has that copy, and a Nix copy in front of the
# distribution's is the one the session starts: an older one, upgraded by a store
# instead of by the machine's own package manager.  So the profile copies go, and
# nothing else in the profile is touched.
for program in balkr gagn gna hittir kveld loka skyla vindauga lambdock; do
    if \"$nix_bin\" --extra-experimental-features 'nix-command flakes' \\
           profile list 2>/dev/null | grep -Eq \"^Name: +$program$\"; then
        log \"removing the Nix copy of $program: its package is the one that upgrades\"
        \"$nix_bin\" --extra-experimental-features 'nix-command flakes' \\
            profile remove \"$program\" >/dev/null 2>&1 \\
            || log \"could not remove the Nix copy of $program\"
    fi
done

phase 'the checkouts'
# The three checkouts the rest of this script runs inside.  Before anything that
# runs a task: `maak' is one, and the channel file the pull trusts is in the
# first of them.
~a
# The channel list this machine trusts, written before the pull that needs it.
# Guix asks whether a channel with an introduction is one of the account's
# trusted channels - those in this file, or the channels the running guix
# already has - and the installer's guix has the official one only: without the
# file, the first pull after a disk is written says the collection is not
# trusted.  /etc/guix/channels.scm is the same list as the machine's default
# channel file, which is what a bare `guix pull' reads when the account has
# none, so the pins apply instead of Guix's master alone.
install -D -m 644 \"$home/Hacking/heks-linux/channels.scm\" /etc/guix/channels.scm
runuser -u \"$user\" -- install -D -m 644 \\
    \"$home/Hacking/heks-linux/channels.scm\" \\
    \"$home/.config/guix/trusted-channels.scm\"
log 'the channels this machine pulls are the pinned ones, and trusted'
# The task runner is the medium's own package - built from packaging/void/maak
# or dist/deb at the version this checkout pins - so it is not installed from
# Guix as well: a second maak in the account's profile is the one a login shell
# finds first, at whatever version the pinned channel happens to carry.  It is
# checked here rather than at the render because both jobs below are tasks too.
command -v maak >/dev/null 2>&1 \\
    || die 'maak is not installed: this medium carries it as a package (Void: it is in the' \\
           'image; Debian: apt-get install -y /var/lib/heks/debs/*.deb), and the packages' \\
           'and the render need it'

phase 'the packages and the store'
# Two jobs that share nothing but the network: the distribution's package sets
# through its own manager and its own database, and the pinned channels through
# the store.  Run one after the other they cost their sum; started together they
# cost the longer of the two, which on the run that has both to do is minutes
# rather than an hour.  The sets are started first because they are what a
# machine whose install never had a network is most missing - the session's own
# programs come with the medium, and the applications the desktop's keys open
# are installed from these.
#
~a
# Both jobs avoid looking for `guix' on a PATH: the pull names its binary, and
# the sets put that binary's own directory at the front of theirs - an account
# that has never pulled has no .config/guix/current/bin yet, and a PATH that
# depends on /etc/profile.d having been read is a step that fails for a reason
# nobody can see.  Each job writes through `sed', so one record read by two
# writers still says which of them said what, and both are reaped below before
# anything is rendered: a render that reads a program while the packages are
# being written is a render built out of halves.
(
    ~a
) 2>&1 | sed -u 's/^/[packages] /' >>\"$LOG\" &
packages_job=$!
(
    echo 'pulling the pinned channels'
    runuser -u \"$user\" -- bash -lc \"cd \\\"\\$HOME/Hacking/heks-linux\\\" \\
        && $guix_root pull --channels=channels.scm\" &&
        echo 'installing guile into the account' &&
        runuser -u \"$user\" -- bash -lc \"\\$HOME/.config/guix/current/bin/guix install guile\"
) 2>&1 | sed -u 's/^/[store] /' >>\"$LOG\" &
store_job=$!
packages_status=0
wait \"$packages_job\" || packages_status=1
store_status=0
wait \"$store_job\" || store_status=1
# The store is what the render reads: a pull that did not happen leaves nothing
# to render, so this one is fatal where the package sets are not.
#
# The reason is in the job's own lines - a channel git will not answer for, a
# substitute that will not come down, a disk with no room for the store - and the
# person reading this is at a console with no pager: the last of them go on the
# screen above the failure, rather than into a file the message sends them to.
# They carry the `[store]' tag already, because two jobs share the record.
if [ \"$store_status\" != 0 ]; then
    grep -F '[store]' \"$LOG\" | tail -n 8 || true
    log 'the pinned channels were not pulled: the lines above say why'
    die 'fix what they name, then run heks-setup again'
fi
[ \"$packages_status\" = 0 ] \\
    || ~a

phase 'the desktop'
# As the account, because that is whose profile and whose home these are: a home
# rendered by root is a home the desktop cannot write to.  And after both jobs,
# because the render reads the programs they write.
log 'rendering the desktop'
/usr/local/bin/~a \"$user\"

# The applications the desktop's keys open - the browser, the file manager, the
# editor, the recorder, and the Flatpak ones the vendors and Flathub carry.
# The wizard offers them on its checklist, which a machine finished here never
# saw: an install that had no network when it ran left the extras unasked, so
# the same default arrives here.
#
# Two owners, because the halves are two privileges.  The distribution's packages
# are the machine's and root installs them; the Flatpak ones are the account's and
# land in its home, so those run as the account.  As one task run as the account,
# the machine's half went through sudo - which is a password prompt, and at a
# first boot there is no terminal to answer one: the setup lost the browser and
# the file manager silently.
#
# A failure is one line rather than a died setup: the desktop is rendered either
# way, and `maak install-apps' is the command that finishes it.
log 'installing the applications the desktop opens'
task_as_root install-apps -- packages \\
    || log 'the applications did not install: run maak install-apps -- packages'
runuser -u \"$user\" -- bash -lc \\
    \"cd \\\"\\$HOME/Hacking/heks-linux\\\" && maak install-apps -- flatpak\" \\
    || log 'the Flatpak applications did not install: run maak install-apps -- flatpak'

# The shell and the editor are two checkouts of their own, and this is the same
# default the wizard's checklist offers: a machine that finished its setup here
# never saw that list.  Emacs itself when the machine has no editor, then
# heks-bash's install and heks-emacs' configuration, as the account - they are
# files in its home.
log 'installing the shell and the editor'
runuser -u \"$user\" -- bash -lc \\
    \"cd \\\"\\$HOME/Hacking/heks-linux\\\" && maak install-shell-emacs\" \\
    || log 'the shell or the editor did not install: run maak install-shell-emacs'

# A machine that asked for its hypervisor's guest tools while the disk was being
# written and had no network to fetch them with gets them here: the installer
# leaves the answer in a file rather than in a sentence, and the file goes when
# the tools are on the machine.  As root, because they are the machine's packages
# and nothing about them is the account's - which is the same reason this line
# used not to ask a password it had no way of answering.
if [ -e /etc/heks-linux/vm-guest-tools ]; then
    log 'installing the guest tools this machine asked for during the install'
    if task_as_root install-vm-guest; then
        rm -f /etc/heks-linux/vm-guest-tools
    else
        log 'the guest tools did not install: run maak install-vm-guest'
    fi
fi

phase 'is it ready?'
missing=0
check_path() {
    if [ -e \"$1\" ]; then log \"ok      $1 ($2)\"; else \\
        log \"MISSING $1 ($2)\"; missing=$((missing + 1)); fi
}
check_command() {
    if runuser -u \"$user\" -- bash -lc \"command -v $1 >/dev/null 2>&1\"; then
        log \"ok      $1 on the user's PATH\"
    else
        log \"MISSING $1 on the user's PATH\"; missing=$((missing + 1))
    fi
}
# A daemon that answers now and a service that makes it start again are two
# different promises, and the second is the one a reboot tests: a store enabled
# by hand is a store the desktop loses the first time the machine restarts.
check_service() {
~a
        log \"ok      $1 is enabled at boot\"
    else
        log \"MISSING $1 is not enabled at boot\"; missing=$((missing + 1))
    fi
}
# Each store answers its own question, asked the way the stores phase asked it.
# `binary --version' is a program that runs, not a store that answers: a report
# that says \"ok\" while the daemon is down is what a person finds out after the
# reboot, and it is how a machine was handed over with no Nix in it at all.
check_store() {
    local answers=no
    case \"$1\" in
        guix) guix_answers && answers=yes ;;
        nix) nix_answers && answers=yes ;;
    esac
    if [ \"$answers\" = yes ]; then
        log \"ok      $1 answers\"
    else
        log \"MISSING $1 does not answer\"; missing=$((missing + 1))
    fi
}
check_service guix-daemon
check_store guix
if [ \"$nix_available\" = 1 ]; then
    check_service nix-daemon
    check_store nix
else
    log 'nix is not installed: its daemon and its store are not checked, and nothing' \\
        'here needs them'
fi
~a
[ \"$missing\" -eq 0 ] || die \"$missing thing(s) missing: the desktop is not finished\"
# The desktop is built, so the first boot has nothing left to finish: the core
# service the installer leaves on a machine it could not finish is removed here -
# by the install's own run, or by a later one somebody ran by hand.  A machine
# that never had it loses nothing.
rm -f \"~a\"
log \"ready: the stores are built and $user's desktop is rendered\"
log 'reboot to start the session the login prompt offers'
"
            (image-network-ready-shell)
            user
            (image-home-dir)
            (image-home-dir)
            (image-guix-install-lines)
            (image-store-enable-lines)
            (image-store-start-condition)
            (image-store-start-lines)
            (image-checkout-clone-lines)
            (image-package-sets-manager)
            (image-package-sets-lines)
            (image-package-sets-report)
            (image-payload-script-filename)
            (image-service-enabled-test)
            (image-rendered-verify-lines)
            (image-firstboot-service-path))))

(define (image-installer-facts)
  "Return the facts @file{heks-install}'s launcher carries to the installer.

The installer runs on a medium that may not carry @code{guile-scriba}, so the
modules that own these facts - this one, the settings and the hypervisor tables -
render them here, at build time, and the launcher hands them over as data.  The
two answers cannot drift, because there is one reader of each."
  (list (cons 'version (image-version))
        (cons 'arch (xbps-arch))
        (cons 'name image-name)
        (cons 'payload (format #f "~a/~a-~a-rootfs.~a.tar.xz"
                               (image-payload-path) image-name (image-version)
                               (xbps-arch)))
        (cons 'share-dir (image-share-dir))
        (cons 'theme (format #f "~a/~a" (image-share-dir)
                             (image-dialog-theme-filename)))
        (cons 'theme-contrast (format #f "~a/~a" (image-share-dir)
                                      (image-dialog-theme-contrast-filename)))
        (cons 'timezone (heks-linux-timezone))
        (cons 'language (heks-linux-language))
        (cons 'keymap (heks-linux-keyboard-layout))
        (cons 'placeholder (image-user))
        (cons 'firstboot (image-firstboot-service-filename))
        (cons 'upstream (image-upstream))
        (cons 'checkouts (image-checkouts))
        (cons 'projects '("balkr" "gagn" "gna" "hittir" "kveld" "loka" "skyla"
                          "vindauga" "lambdock"))
        (cons 'hypervisors virtual-machine-signatures)
        (cons 'labels virtual-machine-labels)
        (cons 'guest-packages (assq-ref (virtual-machine-guest-packages) 'xbps))
        (cons 'grub-defaults (grub-defaults #:cmdline "@CMDLINE@"))
        (cons 'grub-theme-path (grub-theme-path))))

(define (image-installer-script)
  "Return @file{heks-install}: the wizard the medium puts this system on a disk with.

It is a launcher, not a script: the program is @code{(heks-linux installer)},
and the facts the medium cannot read for itself travel in the launcher."
  (payload-launcher "heks-linux installer"
                    #:form (format #f "(main (command-line) '~s)"
                                   (image-installer-facts))))

(define (image-description)
  "Return the build as @code{(filename . contents)} pairs.

A description is a directory, not a file: the package list, the script that runs
inside the target, and the two scripts that drive void-mklive.  Returning it as
data keeps the renderer and the spec reading the same thing."
  (list (cons (image-packages-filename)
              (string-join (image-packages) "\n"))
        (cons (image-config-script-filename) (image-config-script))
        (cons (image-rootfs-script-filename) (image-rootfs-script))
        (cons (image-iso-script-filename) (image-iso-script))))

(define* (install-config-link! #:key name dir target)
  "Point @var{name} inside @var{dir} at @var{target}, and write nothing else.

A symlink is what runit follows: the runlevel directory names services, and the
path in the link is the one the image will have, not the one this machine
rendering it has.  Re-rendering replaces the link, so a rename does not leave two."
  (unless (dry-run?)
    (ensure-directory-tree! dir)
    (let ((link (format #f "~a/~a" dir name)))
      (catch 'system-error
             (lambda () (delete-file link))
             (lambda (key . args) #f))
      (symlink target link))))

(define* (install-image-config #:key (dir (image-description-dir)))
  "Write the build into @var{dir} and return the directory.

It refuses a target this tree cannot build before it writes anything, so a musl
build fails at the render and not an hour into mkrootfs.sh."
  (ensure-supported-libc!)
  ;; The overlay is a tree this render owns whole, and the image build copies it
  ;; onto the medium as it stands: a file that stopped being rendered - the
  ;; settings of a program that has left the collection - would otherwise be
  ;; carried by every medium built from here, because nothing on the way to the
  ;; medium knows it is stale.  `root/' is the overlay and nothing else in
  ;; `dist/image' is: the checkout beside it, the cache and the temporary trees
  ;; belong to void-mklive and to the build.
  (remove-directory-tree! (format #f "~a/root" dir))
  (ensure-directory-tree! dir)
  (for-each (lambda (entry)
              (install-config-file!
               #:name (car entry)
               #:dir dir
               #:contents (cdr entry)
               #:perms (if (string=? (car entry) (image-packages-filename))
                         420
                         493)))
            (image-description))
  (install-config-file! #:name "config.toml"
                        #:dir (format #f "~a/root/etc/greetd" dir)
                        #:contents (greetd-config)
                        #:perms 420)
  (install-config-file! #:name (image-greeter-config-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (greetd-config)
                        #:perms 420)
  (install-config-file! #:name (image-greeter-ui-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (greeter-config)
                        #:perms 420)
  ;; What the system says it is, beside what the prompt says it is.
  (install-config-file! #:name "os-release"
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (os-release (image-version))
                        #:perms 420)
  (install-config-file! #:name "issue"
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (issue)
                        #:perms 420)
  ;; mklive writes its own /etc/issue into the rootfs before it installs
  ;; packages and before it copies this payload - a Void banner that names
  ;; `void-installer', which this medium does not have.  This copy lands last,
  ;; so it is the one a console the installer does not own prints.
  (install-config-file! #:name "issue"
                        #:dir (format #f "~a/root/etc" dir)
                        #:contents (issue)
                        #:perms 420)
  ;; The medium's consoles say what the medium is for; the installed system
  ;; keeps the one line, and only `live/' is copied here.
  (install-config-file! #:name "issue"
                        #:dir (format #f "~a/~a/etc" dir (image-live-payload-dir))
                        #:contents (image-live-issue)
                        #:perms 420)
  (install-config-file! #:name (image-payload-script-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (image-payload-script)
                        #:perms 493)
  (install-config-file! #:name (image-installer-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (image-installer-script)
                        #:perms 493)
  ;; The modules the payload's Scheme programs load.  A launcher is worth a file
  ;; of its own only if the program behind it travels too.
  (install-image-modules! dir)
  (install-config-file! #:name (image-setup-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (as-void-target image-setup-script)
                        #:perms 493)
  (install-config-file! #:name (snapshot-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (snapshot-script)
                        #:perms 493)
  ;; The editor's recipe, carried so that the medium and the system installed
  ;; from it rebuild Emacs master with the command the build itself ran.  The
  ;; source tree is throwaway here: a checkout of Emacs is bigger than the
  ;; editor, and nothing on a medium rebuilds from it.
  (install-config-file! #:name (emacs-build-script-filename)
                        #:dir (format #f "~a/~a" dir (image-payload-dir))
                        #:contents (emacs-build-script #:keep-source? #f
                                                       #:target 'void
                                                       ;; The editor is built
                                                       ;; before the checkouts
                                                       ;; are cloned, so the
                                                       ;; clean may not take a
                                                       ;; package this image
                                                       ;; declares - git among
                                                       ;; them.
                                                       #:keep (image-packages))
                        #:perms 493)
  ;; The service that takes them once a day.  A service is a directory with a
  ;; `run' in it, and the configuration phase enables it like every other one -
  ;; so the file has to be in the payload the rootfs carries.
  (install-config-file! #:name "run"
                        #:dir (format #f "~a/root/etc/sv/~a"
                                      dir (snapshot-filename))
                        #:contents (snapshot-runit-service)
                        #:perms 493)
  ;; The getty on the prompt's console is parked with a `down' file, and that is
  ;; the half that survives the installer: `xbps-reconfigure -fa' re-runs
  ;; runit-void's post-install, and that script re-links a getty whose `down'
  ;; file is absent.  A file inside tty1's own directory is safe to ship where a
  ;; `run' script is not - Void's `run' is a symlink into the script all six
  ;; consoles share, and the payload copy would write through it.
  (install-config-file! #:name "down"
                        #:dir (format #f "~a/root/etc/sv/~a"
                                      dir (image-greetd-getty))
                        #:contents ""
                        #:perms 420)
  ;; elogind's dbus activation, taken away before the supervisor starts.  A core
  ;; service runs in stage 1, so this is the one place an elogind upgrade cannot
  ;; put the second starter back.
  (install-config-file! #:name (image-elogind-core-service-filename)
                        #:dir (format #f "~a/root/etc/runit/core-services" dir)
                        #:contents (image-elogind-core-service)
                        #:perms 493)
  ;; shadow's own file for chpasswd, so the command a person reaches for when a
  ;; password has to be set writes one.  Void's package gives it the `chage'
  ;; stack, which permits a password change without performing it.
  (install-config-file! #:name (image-chpasswd-pam-filename)
                        #:dir (format #f "~a/root/etc/pam.d" dir)
                        #:contents (image-chpasswd-pam)
                        #:perms 420)
  ;; The account's administration right, as the file sudo reads rather than as an
  ;; edit of the file sudo ships.  0440 is the mode sudo accepts for a sudoers
  ;; file, and the reason this is a rendered file and not a `printf' in a phase is
  ;; that the mode has to be right before anything reads it.
  (install-config-file! #:name (image-wheel-sudoers-filename)
                        #:dir (format #f "~a/root/etc/sudoers.d" dir)
                        #:contents (image-wheel-sudoers)
                        #:perms 288)
  ;; The other half of the same right, and the half a desktop asks for: polkit
  ;; answers the power menu and the network applet, and its default answer to
  ;; an account in wheel is a password dialog for every suspend.  One file, both
  ;; distributions' group names, written where polkitd reads it.
  (install-config-file! #:name (polkit-rules-filename)
                        #:dir (format #f "~a/root~a" dir (polkit-rules-dir))
                        #:contents (polkit-wheel-rules)
                        #:perms 420)
  ;; And the first login's own files, at the path the configuration phase copies
  ;; them from: see install-image-home!.
  ;;
  ;; They are rendered for Void's init system rather than the building machine's:
  ;; what the session's own file carries is the init system's business - the
  ;; agent's socket and the PATH that makes the account's programs reachable are
  ;; there because runit has no user manager to read the environment file - and a
  ;; medium installed with no network keeps this render until it has one.
  (as-void-target
   (lambda ()
     (install-image-home! #:dir (format #f "~a/~a/~a"
                                        dir (image-payload-dir) (image-home-dir)))))
  ;; The wizard's own prose, in every language the catalogue carries.  `$"..."`
  ;; is what its screens are written with: bash looks the string up in
  ;; `heks-linux.mo' under the locale the person answered, and answers the
  ;; English when the catalogue is not there - so a medium without these files is
  ;; a medium in English, and one with them speaks what was picked.
  (install-image-locales! #:dir (format #f "~a/root/usr/share/locale" dir))
  ;; The store's own settings, beside the package's: Void ships the build users
  ;; group and nothing else, and the two features every task that installs the
  ;; desktop's packages needs are off until a file names them.  Written here
  ;; rather than by a script, so an installed machine has it before its first
  ;; reboot.
  (install-config-file! #:name (image-nix-conf-filename)
                        #:dir (format #f "~a/root/etc/nix" dir)
                        #:contents (image-nix-conf)
                        #:perms 420)
  ;; The kernel's console loglevel.  greetd draws the prompt on the console the
  ;; kernel prints to, so a driver's message is a line through the middle of it;
  ;; this drop-in is what Void's stage 1 applies before anything owns a console,
  ;; and the messages it keeps off the screen are still in the ring buffer and
  ;; in /var/log/socklog/kernel.
  (install-config-file! #:name (console-sysctl-filename)
                        #:dir (format #f "~a/root/etc/sysctl.d" dir)
                        #:contents (console-sysctl)
                        #:perms 420)
  ;; What the initramfs is, for the kernel this build installs and for every
  ;; kernel upgrade after it: dracut reads this drop-in when the kernel's own
  ;; post-install hook runs it, and without it the answer is whatever dracut can
  ;; work out about the machine it happens to be running on.
  (install-config-file! #:name (image-dracut-conf-filename)
                        #:dir (format #f "~a/root/etc/dracut.conf.d" dir)
                        #:contents (image-dracut-conf)
                        #:perms 420)
  ;; The machine's posture: kernel addresses and the kernel log are root's, no
  ;; routing advice from the wire, privacy addresses, and the two link guards.
  ;; Next to the console's drop-in, because both are applied by the same stage 1
  ;; before anything owns a tty.
  (install-config-file! #:name (image-hardening-filename)
                        #:dir (format #f "~a/root/etc/sysctl.d" dir)
                        #:contents (image-hardening-conf)
                        #:perms 420)
  ;; The host firewall, beside the posture the same stage applies: a desktop
  ;; that accepts an inbound connection to whatever it happens to be listening
  ;; on is the machine next to it on the network, not this one.
  (install-config-file! #:name (image-firewall-filename)
                        #:dir (format #f "~a/root/etc" dir)
                        #:contents (image-firewall-conf)
                        ;; 0644: the ruleset is not a secret and `nft -f' reads
                        ;; it as root either way, but a person debugging why a
                        ;; port is closed should find it where nftables puts it.
                        #:perms 420)
  ;; heks-snapshot is the one service of this tree's that talks: its daily run
  ;; says so on failure, and without a log/run of its own it says so on the
  ;; login prompt.  The path is a log service like Void's own, and what it
  ;; writes lands in /var/log/socklog/daemon with everything else.
  (install-config-file! #:name "run"
                        #:dir (format #f "~a/root/etc/sv/~a/log"
                                      dir (snapshot-filename))
                        #:contents (log-service (snapshot-filename))
                        #:perms 493)
  ;; The sessions the prompt lists.  F3 reads /usr/share/wayland-sessions as the
  ;; greeter's own account, so each entry has to be a system file, and each
  ;; command has to be the one that starts that session on runit.
  (for-each (lambda (entry)
              (install-config-file! #:name (car entry)
                                    #:dir (format #f "~a/root~a" dir greeter-session-dir)
                                    #:contents (cdr entry)
                                    #:perms 420))
            (greeter-session-entries))
  ;; The packages' own entries, taken away before the prompt reads the
  ;; directory; see image-sessions-core-service.
  (install-config-file! #:name (image-sessions-core-service-filename)
                        #:dir (format #f "~a/root/etc/runit/core-services" dir)
                        #:contents (image-sessions-core-service)
                        #:perms 493)
  ;; The boot splash, which is four files: the theme plymouth reads, the script
  ;; that draws it, the daemon's own settings, and the service that takes the
  ;; splash away once the machine has booted.
  (install-config-file! #:name (string-append plymouth-theme-name ".plymouth")
                        #:dir (format #f "~a/root/usr/share/plymouth/themes/~a"
                                      dir plymouth-theme-name)
                        #:contents (plymouth-theme)
                        #:perms 420)
  (install-config-file! #:name (string-append plymouth-theme-name ".script")
                        #:dir (format #f "~a/root/usr/share/plymouth/themes/~a"
                                      dir plymouth-theme-name)
                        #:contents (plymouth-script)
                        #:perms 420)
  (install-config-file! #:name "plymouthd.conf"
                        #:dir (format #f "~a/root/etc/plymouth" dir)
                        #:contents (plymouth-config)
                        #:perms 420)
  (install-config-file! #:name "run"
                        #:dir (format #f "~a/root/etc/sv/plymouth-quit" dir)
                        #:contents (plymouth-quit-service)
                        #:perms 493)
  ;; The medium's own half.  build-rootfs.sh never copies this directory, so a
  ;; live-only service or document cannot end up on an installed disk.
  (install-config-file! #:name "run"
                        #:dir (format #f "~a/~a/etc/sv/heks-installer"
                                      dir (image-live-payload-dir))
                        #:contents (image-live-installer-service)
                        #:perms 493)
  (install-config-file! #:name "run"
                        #:dir (format #f "~a/~a/etc/sv/~a"
                                      dir (image-live-payload-dir)
                                      (image-live-gui-filename))
                        #:contents (image-live-gui-service)
                        #:perms 493)
  (install-config-file! #:name (image-live-gui-filename)
                        #:dir (format #f "~a/~a/usr/local/lib/heks-linux"
                                      dir (image-live-payload-dir))
                        #:contents (image-live-gui-menu)
                        #:perms 493)
  ;; Each console's service is linked into the runlevel here rather than with
  ;; `-S', because mklive enables the services it is handed *before* it copies
  ;; the payload: a name it has not seen yet is a name it refuses.  The getty on
  ;; the same console is parked with a `down' file, not replaced: one console
  ;; cannot be both a login prompt and a wizard, or a login prompt and a window.
  (for-each (lambda (console)
              (install-config-file! #:name "down"
                                    #:dir (format #f "~a/~a/etc/sv/agetty-~a"
                                                  dir (image-live-payload-dir)
                                                  (car console))
                                    #:contents ""
                                    #:perms 420)
              (install-config-link! #:name (cdr console)
                                    #:dir (format #f "~a/~a/etc/runit/runsvdir/default"
                                                  dir (image-live-payload-dir))
                                    #:target (format #f "/etc/sv/~a" (cdr console))))
            (image-live-consoles))
  ;; The splash is quit by a service of this tree's, which mklive cannot enable -
  ;; it acts on the names it was given before it copies the payload.  The medium
  ;; gets the runlevel link here, beside the console services for the same
  ;; reason, and the installed system gets its own from config.sh.
  (install-config-link! #:name "plymouth-quit"
                        #:dir (format #f "~a/~a/etc/runit/runsvdir/default"
                                      dir (image-live-payload-dir))
                        #:target "/etc/sv/plymouth-quit")
  ;; `heks-install` is where the installer is on the installed system, so the
  ;; medium gets the same name pointing into the payload it carries.
  (install-config-file! #:name (image-installer-filename)
                        #:dir (format #f "~a/~a/usr/local/bin"
                                      dir (image-live-payload-dir))
                        #:contents (format #f "#!/bin/sh
exec /usr/local/lib/heks-linux/~a \"$@\"
"
                                           (image-installer-filename))
                        #:perms 493)
  ;; The quickstart and the one command that shows it belong to both systems:
  ;; the medium, where a person is most likely to be lost, and the installed
  ;; machine, where they are a file's width away from being lost again.
  (install-config-file! #:name "quickstart.txt"
                        #:dir (format #f "~a/root~a" dir (image-share-dir))
                        #:contents (image-quickstart)
                        #:perms 420)
  ;; The wizard's palette, beside the quickstart and for the same reason: the
  ;; first screen a person sees is drawn with it.
  (install-config-file! #:name (image-dialog-theme-filename)
                        #:dir (format #f "~a/root~a" dir (image-share-dir))
                        #:contents (image-dialog-theme)
                        #:perms 420)
  ;; The same theme in white on black: the wizard's first question offers it, so
  ;; it has to travel beside the one it is an alternative to.
  (install-config-file! #:name (image-dialog-theme-contrast-filename)
                        #:dir (format #f "~a/root~a" dir (image-share-dir))
                        #:contents (image-dialog-theme-contrast)
                        #:perms 420)
  (install-config-file! #:name (image-help-filename)
                        #:dir (format #f "~a/root/usr/local/bin" dir)
                        #:contents (format #f "#!/bin/sh
exec less ~a/quickstart.txt
"
                                           (image-share-dir))
                        #:perms 493)
  ;; The program the prompt starts a session through.  It is placed by its
  ;; absolute path, so a session entry works whatever PATH greetd was given, and
  ;; it is what puts the account's own programs on the session's PATH without
  ;; replacing the one the session inherited - see (heks-linux session)'s
  ;; session-wrapper-script.
  (install-config-file! #:name (session-wrapper-filename)
                        #:dir (format #f "~a/root/usr/local/bin" dir)
                        #:contents (session-wrapper-script)
                        #:perms 493)
  ;; The boot menu: the theme, the picture behind it, the defaults, and the
  ;; entries grub-mkconfig does not generate.  They live in the payload's
  ;; root/, so they reach the installed machine and the medium: a machine
  ;; installed by hand from the tarball gets the same menu, and the installer
  ;; only has to write /etc/default/grub with the command line it worked out.
  (install-config-file! #:name (grub-theme-filename)
                        #:dir (format #f "~a/root~a" dir (grub-theme-dir))
                        #:contents (grub-theme)
                        #:perms 420)
  (install-config-file! #:name "40_custom"
                        #:dir (format #f "~a/root/etc/grub.d" dir)
                        #:contents (grub-entries)
                        #:perms 493)
  (install-config-file! #:name "grub"
                        #:dir (format #f "~a/root/etc/default" dir)
                        #:contents (grub-defaults)
                        #:perms 420)
  ;; One picture, two boots.  It is the theme's background on the installed
  ;; machine, and void-mklive's own splash - the medium's GRUB menu and its
  ;; ISOLINUX menu both - through SPLASH_IMAGE, set by build-iso.sh.
  (let ((source (grub-background-source)))
    (when (file-exists? source)
      (let ((theme (format #f "~a/root~a" dir (grub-background-path)))
            (splash (format #f "~a/grub-splash.png" dir)))
        (ensure-directory-tree! (dirname theme))
        (ensure-directory-tree! (dirname splash))
        (copy-file source theme)
        (copy-file source splash))))
  dir)
