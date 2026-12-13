;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Debian medium: a Debian live system, built by Debian's own live-build,
;; carrying this desktop's packages and the payload that renders it.
;;
;; It is second class to the Void image on purpose, and the difference is worth
;; writing down where somebody changing it will read it.  The Void build is this
;; project's own: void-mklive for the rootfs and the ISO, a wizard of this tree's
;; that partitions a disk, opens it and unpacks the system, and a payload of runit
;; services that draw the desktop.  None of that is portable, and re-implementing
;; it for Debian would be a second installer to keep correct.  So this module
;; renders a live-build description instead: Debian's own tooling, Debian's own
;; installer, Debian's own init, and one command of this tree's - `heks-setup' -
;; to install the two stores and render the desktop once Debian is on the disk.
;;
;; What it is, then, is a Debian installer that already has everything a Heks
;; session is used with on it, and knows the one command that finishes the job.
;; What it is not is an image that boots into the finished desktop: the stores
;; and the render are a person's, run once, with the download in front of them.
;; `docs/debian-image.org' says the same thing to a reader.
;;
;; The description is data - a list of paths and their contents - for the reason
;; the Void one is: a build that costs an hour is reviewed as files, and a spec
;; can read what the build will read.
;;
;;; Code:

(define-module (heks-linux image debian)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (heks-linux image)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux platform)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux services)
  #:use-module (heks-linux session)
  #:export (debian-suite
            debian-mirror
            debian-archive-areas
            debian-architecture
            debian-description-dir
            debian-config-filename
            debian-build-filename
            debian-container-build-filename
            debian-container-image
            debian-package-list-filename
            debian-setup-filename
            debian-share-dir
            debian-deb-dir
            debian-deb-source
            debian-image-name
            debian-medium-packages
            debian-quickstart
            debian-issue
            debian-greeter-user
            debian-greetd-config
            debian-greeter-ui
            debian-session-entries
            debian-config-script
            debian-build-script
            debian-description
            install-debian-image-config))

;; ===========================================
;; What it builds, and where
;; ===========================================

;; The suite this tree builds for.  Debian 13 is the current stable and the one
;; whose archives carry niri and greetd; a suite that moves (testing, sid) is a
;; medium that changes under the person who built it, so this is a name and not a
;; URL's last segment to be updated whenever something else is.
(define debian-suite
  (make-parameter "trixie"))

(define debian-mirror
  (make-parameter "https://deb.debian.org/debian"))

;; main is Debian; contrib is where a few of the desktop's programs live;
;; non-free-firmware is the firmware a wireless card needs to reach the network
;; the stores arrive over.  Firmware is not an aesthetic choice on a machine
;; whose first task is a download.
(define debian-archive-areas
  (make-parameter "main contrib non-free-firmware"))

;; The build, under `dist/', which git ignores: it is a description and then an
;; artefact, never a source file.
(define debian-description-dir
  (make-parameter "dist/image-debian"))

(define debian-config-filename
  (make-parameter "auto/config"))

(define debian-build-filename
  (make-parameter "build-iso.sh"))

;; The same build for a machine that is not Debian: live-build is Debian's own
;; tool, and a container is the whole of the answer.
(define debian-container-build-filename
  (make-parameter "build-iso-container.sh"))

;; live-build reads one package name per line from this file.
(define debian-package-list-filename
  (make-parameter "config/package-lists/heks.list.chroot"))

(define debian-setup-filename
  (make-parameter (image-setup-filename)))

(define (debian-share-dir)
  "Return the directory the medium's documents live in."
  "/usr/local/share/heks-linux")

;; Where a medium carries the desktop's own packages, when they were built
;; before it was: `maak deb-build' leaves them in `dist/deb', and
;; `install-debian-image-config' copies them here.  A machine installed from a
;; medium that has them does not need a network to get its bar.
(define (debian-deb-dir)
  "Return the directory on the medium the collection's .deb files are copied to."
  "/var/lib/heks/debs")

;; Where the renderer looks for the packages `maak deb-build' built.  A parameter
;; and not a constant because it is read while the description is written: what it
;; copies in has to be a question a test can answer without writing into a
;; checkout.
(define debian-deb-source
  (make-parameter "dist/deb"))

(define (debian-architecture)
  "Return the Debian architecture name for the platform's target.

Debian spells the two architectures this tree builds for differently from
Void: `amd64' and `arm64', not `x86_64' and `aarch64'."
  (case (target-arch)
    [(x86_64) "amd64"]
    [(aarch64) "arm64"]
    [else
      (error "debian-architecture: no Debian name for the target:"
             (target-arch))]))

(define (debian-image-name)
  "Return the name the ISO is handed over as.

The version is the tag the checkout is at, read the way the Void artefacts are
read, so a file's name says which release it is."
  (format #f "~a-~a-debian-~a.iso"
          image-name (image-version) (debian-architecture)))

;; ===========================================
;; The packages
;; ===========================================

;; The Debian backend's whole list, plus what only a medium needs.  `sudo` is
;; not on the desktop list because a desktop is logged into and sudo arrives with
;; a Debian user's groups; a live medium has a user with no password and no
;; account to have been created with, and `sudo heks-setup' is the one command
;; this medium is for.
(define (debian-medium-packages)
  "Return the packages the medium carries, sorted and deduplicated, as names.

The list is names and not package values because it is written to a file: a
symbol is a way of spelling a name in Scheme, and live-build reads text."
  (map apt-package-name
       (package-sorted-set (append (heks-linux-apt) '("sudo"))
                           apt-package-name)))

;; ===========================================
;; What the medium says about itself
;; ===========================================

(define (debian-issue)
  "Return @file{/etc/issue}, the line a console prints before a login."
  (format #f "
~a ~a (Debian ~a, live)
Type 'heks-help' for what this medium is and what to do with it.

"
          image-name (image-version) (debian-suite)))

(define debian-greeter-user
  (make-parameter "_greetd"))

(define (debian-greetd-config)
  "Return @file{/etc/greetd/config.toml} as the Debian medium carries it.

Two things differ from the Void medium's file, and both are the distribution's.
Debian's greetd package creates @code{_greetd} where Void's creates
@code{_greeter}, and greetd refuses to start a prompt as an account that does not
exist.  And the session behind the prompt is LabWC, because niri is not a Debian
13 package: this medium cannot carry one, so a default session of niri would be a
login that fails.  Niri is in the prompt's list all the same, greyed out until a
machine builds it from its own repository - which
@file{docs/install-debian.org} is where a person does.

Without this file the medium would log in through the @command{agreety} prompt
Debian's package ships, which is a shell and not the session this medium is
carrying a desktop for."
  (greetd-config #:user (debian-greeter-user) #:session "labwc"))

(define (debian-greeter-ui)
  "Return @file{/etc/tuigreet/config.toml}: how the prompt looks, not what it runs.

Debian 13 carries tuigreet 0.9.1, which reads no configuration file at all: the
file is written for the version that does, and a prompt that ignores it is the
prompt's default look rather than a login that does not work."
  (greeter-config))

(define (debian-session-entries)
  "Return the prompt's session list, as @code{(filename . contents)} pairs.

The list is @code{(heks-linux greeter)}'s, so the medium offers what the rest of
this tree offers, and each entry is a system file because tuigreet reads
@file{/usr/share/wayland-sessions} as the greeter's own account."
  (map (lambda (session)
         (cons (format #f "config/includes.chroot~a/~a"
                       greeter-session-dir
                       (greeter-session-filename session))
               (greeter-session-entry session)))
       greeter-sessions))

(define (debian-quickstart)
  "Return the quickstart the medium prints, as text.

It is written for the console a person lands on with no desktop: what the medium
is, the three commands that put Heks on a machine, and where the long version is.
"
  (format #f "~a ~a - a Debian live medium carrying the Heks desktop
=====================================================================

What this is
------------

A Debian ~a live system with the packages a Heks session is used with - the
two compositors, the login prompt, the terminal, the capture stack, the
command line - and a command of Heks' own that installs the two package
stores and renders the desktop on the machine that will keep it.

It is the second-class medium.  The Void ISO in the same project is built by
this tree's own tooling and installs itself with its own wizard; this one is
Debian's tooling, Debian's installer and Debian's init system, and the wizard
is Debian's.

Install Debian
--------------

Start the installer from this medium's boot menu and install Debian as you
would any Debian.  When it finishes and the machine boots, log in and:

  # the desktop's own three programs, if this medium carries them
  sudo apt-get install -y /var/lib/heks/debs/*.deb

  sudo heks-setup <your-account>

heks-setup clones this project's pinned checkout into the account, installs the
one package Debian does not put in a base for Guix's installer (uidmap), GNU
Guix, and renders every file the desktop reads.  It is minutes of download
and one long render, and it says which phase it is in as it goes.  It is safe to
run again.

Niri is not a Debian 13 package and this medium does not carry it: build it from
its own repository and write the session entry, as docs/install-debian.org says,
before you log in at the prompt.

If this medium has no /var/lib/heks/debs, the three packages were not built
before it was: build them on the Debian machine that will use them, which is
where a .deb comes from anyway:

  git clone https://github.com/jjba23/heks-linux.git
  cd heks-linux
  sudo apt-get install --no-install-recommends git build-essential
  maak deb-build                 # needs maak, from the checkout's own docs
  sudo apt-get install -y dist/deb/*.deb

If you would rather do it by hand, or you are installing onto a Debian you
already run, the steps are the same ones in the project's own pages:

  https://github.com/jjba23/heks-linux/blob/trunk/docs/install-debian.org

Nix is not needed for any of this: it is where the development tooling comes
from, and the desktop's programs are packages.

Before you install
------------------

  heks-help      this text, in a pager
  ip a           the network, which the stores arrive over
  lsblk          the disks, so the installer's question is an easy one

After the first boot, in three commands
---------------------------------------

  1. sudo apt-get update                     # the medium carries no index
  2. sudo apt-get install -y /var/lib/heks/debs/*.deb    # if it is not done
  3. sudo heks-setup <your-account>          # the stores, then the desktop

If the first of them answers 'not in the sudoers file', Debian's installer made
the account without the sudo group - it leaves it out when a root password is
given.  Log in as root at the same console, where `usermod -aG sudo <you>'
takes one command, and log back in: every command on this page needs it.

heks-setup names each phase as it goes and writes the whole record to
/var/log/heks-setup.log; Ctrl+Alt+F4 is a plain console while it runs.  When it
says ready, log out and the prompt offers the two sessions.

Then the applications the desktop's keys open - the browser, the file manager,
GIMP, OBS and the vendor Flatpaks - are one command, and safe to run again:

  maak install-apps

The shell and the editor are two checkouts of this project's (heks-bash and
heks-emacs), and one command installs what each carries.  This medium already
builds its Emacs from master, so nothing here replaces it:

  maak install-shell-emacs

Nothing here needs a second medium: heks-setup is already on the machine, and
`ls /usr/local/bin/heks-*' names what it installed.

"
          image-name (image-version) (debian-suite)))

;; ===========================================
;; The build
;; ===========================================

(define (debian-config-script)
  "Return @file{auto/config}, the live-build configuration.

live-build runs this file itself before it assembles anything, which is why the
arguments live here rather than in a script of ours: `lb config noauto' is how a
project states its own configuration, and every key below is one Debian's
live-manual documents.

@option{--debian-installer live} carries Debian's installer on the medium;
@option{--apt-recommends false} keeps the package list this tree wrote the
package list the medium gets; @option{--firmware-chroot true} puts the firmware
in the image, so a machine can reach the network it needs before it has a
desktop; and @option{--bootappend-live} turns plymouth off, for the reason the
Void medium does: a splash that cannot draw on a machine's graphics is a black
screen where the console would have said something.

The two apt options are the build's own work it does not need to do.
@option{--apt-source-archives false} keeps live-build from fetching the
archive's source indices, which nothing on a medium that installs binary
packages reads; @option{--apt-indices false} keeps it from copying the binary
ones into the image, which is a download, a few dozen megabytes in the squashfs
and a slower binary stage for a list no machine installed from this medium uses -
it runs @command{apt-get update} itself, and the quickstart's first line says
so.  What live-build caches - the bootstrap stage, the downloaded .deb files and
the indices it fetched - stays in the description's own @file{cache/} beside the
chroot, so the second build of the same suite is packages out of a directory
rather than off the mirror."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the Debian medium ======
#
# auto-generated file, DO NOT EDIT!
#
# live-build runs this before it assembles the image.  Re-run it by hand with
# `lb config' in this directory after a change, or let `lb build' do it.

set -eu

lb config noauto \\
    --mode debian \\
    --distribution ~a \\
    --architectures ~a \\
    --parent-mirror-bootstrap ~a \\
    --mirror-bootstrap ~a \\
    --archive-areas \"~a\" \\
    --binary-images iso-hybrid \\
    --bootappend-live \"boot=live components quiet plymouth.enable=0\" \\
    --debian-installer live \\
    --debian-installer-gui false \\
    --firmware-chroot true \\
    --memtest none \\
    --apt-recommends false \\
    --apt-source-archives false \\
    --apt-indices false \\
    --initsystem systemd \\
    --iso-application \"~a\" \\
    --iso-volume \"HEKS_LINUX\"
"
          (debian-suite)
          (debian-architecture)
          (debian-mirror)
          (debian-mirror)
          (debian-archive-areas)
          image-name))

(define (debian-build-script)
  "Return @file{build-iso.sh}: one build, one artefact, one checksum.

live-build works in the directory it is run in and leaves its stages there, so
the script builds beside the description and copies the artefact out under this
tree's own name - a file called @file{live-image-amd64.hybrid.iso} says nothing
about which release it is.  The checksum is written beside it, the way the Void
artefacts are, so what is handed over is what can be checked.

live-build remembers a finished stage with a file in @file{.build/}, and this
script is what takes the ISO out of the directory that stamp is about: a second
build would find @code{binary_iso} done, skip @command{xorriso} and finish with
nothing to name.  So a stamp with no ISO beside it is dropped before the build,
and the stage runs again from the binary tree that is still there - minutes,
rather than the hour the chroot costs."
  (format #f "#!/bin/sh
# ====== Heks-Linux: build the Debian medium ======
#
# auto-generated file, DO NOT EDIT!
#
# live-build writes its stages into this directory (chroot/, binary/, cache/),
# which is why the whole of `dist/' is ignored by git.  The build needs root:
# it debootstraps a chroot and mounts filesystems inside it.

set -eu

here=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd -P)
cd \"$here\"

command -v lb >/dev/null 2>&1 || {
    echo 'live-build is not installed: sudo apt-get install live-build' >&2
    exit 1
}

# The artefact left this directory last time and live-build's stamp for the
# stage that wrote it did not: a build that trusts the stamp skips xorriso and
# finishes with no ISO to name.  Dropping it builds the ISO again from the
# binary tree that is still here.
[ -e \"$here\"/live-image-*.hybrid.iso ] || rm -f \"$here/.build/binary_iso\"

lb build 2>&1 | tee \"$here/build.log\"

built=$(ls \"$here\"/live-image-*.hybrid.iso 2>/dev/null | head -1)
[ -n \"$built\" ] || {
    echo \"the build finished without an ISO: the log is $here/build.log\" >&2
    exit 1
}

artefact=\"$here/~a\"
mv \"$built\" \"$artefact\"
( cd \"$here\" && sha256sum \"$(basename \"$artefact\")\" \\
    > \"$(basename \"$artefact\").sha256\" )
echo \"the medium is $artefact\"
echo \"its checksum is beside it: sha256sum -c $(basename \"$artefact\").sha256\"

# live-build runs as root and writes root's files into the description, and the
# next `maak image-debian-render' runs as the person, not as root: the two trees
# the renderer replaces are handed back, so a second build is a render away
# rather than an rm that is refused.  The build's own stages stay root's.
if [ -n \"${SUDO_UID:-}\" ]; then
    chown -R \"$SUDO_UID:${SUDO_GID:-$SUDO_UID}\" \"$here/auto\" \"$here/config\"
fi
"
          (debian-image-name)))

(define (debian-container-image)
  "Return the image the medium is built in on a machine that is not Debian.

Debian's own, at the suite this tree builds for: the container is not a
packaging trick around live-build, it is the Debian live-build needs, and the
medium that comes out of it is the one a Debian host builds from the same
description."
  (format #f "docker.io/library/debian:~a" (debian-suite)))

(define (debian-container-build-script)
  "Return @file{build-iso-container.sh}: the same build, on a machine that is not Debian.

live-build is Debian's own build tool and a machine that is not Debian carries
no @command{lb}, which made this medium the one artefact in this tree that could
only be built from one distribution.  A container is the whole of the answer and
nothing else changes: Debian at the suite the medium is for, live-build
installed in it, and @file{build-iso.sh} itself run inside it, so there is one
build with two ways to reach it.

The container is privileged because live-build is what it is: it debootstraps a
chroot, mounts filesystems inside it and writes a disk image.  The description is
mounted at the absolute path it has on this machine, so the artefact lands in
@file{dist/image-debian} rather than in a container that is deleted afterwards,
and @option{--security-opt label=disable} is what lets an SELinux machine mount a
checkout it labels itself.

@command{lb} is installed in the container on every run rather than kept in a
built image: it is a couple of megabytes against an hour of build, and an image
somebody has to remember to refresh is a second live-build to keep in step."
  (format #f "#!/bin/sh
# ====== Heks-Linux: build the Debian medium in a container ======
#
# auto-generated file, DO NOT EDIT!
#
# The same build, in a Debian container: for a machine that is not Debian and so
# carries no live-build.  It needs root, the way build-iso.sh does - live-build
# mounts filesystems and writes a disk image - so it runs through sudo.

set -eu

here=$(CDPATH= cd -- \"$(dirname -- \"$0\")\" && pwd -P)
cd \"$here\"

engine=
for candidate in podman docker; do
    if command -v \"$candidate\" >/dev/null 2>&1; then
        engine=$candidate
        break
    fi
done
[ -n \"$engine\" ] || {
    echo 'neither podman nor docker is installed: this build runs live-build in one' >&2
    echo 'of them.  On Debian, install live-build itself and run it here:' >&2
    echo '    sudo apt-get install live-build' >&2
    exit 1
}

# The build inside the container runs as root and leaves root's files in the
# description; build-iso.sh hands the renderer's two trees back to whoever
# started the build, and inside a container the only thing that knows who that is
# is the SUDO_UID sudo set outside it.
exec \"$engine\" run --rm --privileged --security-opt label=disable \\
    -e SUDO_UID=\"${SUDO_UID:-}\" -e SUDO_GID=\"${SUDO_GID:-}\" \\
    -v \"$here:$here\" -w \"$here\" \\
    ~a \\
    sh -c 'set -eu
export DEBIAN_FRONTEND=noninteractive
apt-get update
apt-get install -y live-build ca-certificates
sh ~a'
"
          (debian-container-image)
          (debian-build-filename)))

;; ===========================================
;; The payload the medium carries
;; ===========================================

(define (debian-payload-setup)
  "Return @file{heks-setup} as this medium carries it.

It is the script the Void medium carries, rendered for the init system this one
runs: what differs is how the two stores are made to start at boot, and it is
one function of `(heks-linux image)'s where that difference lives.  The desktop
half - the channels, the pull, the render and the check at the end - is the same
file on both, which is the point of rendering it from one place.
"
  (parameterize ((init-system 'systemd))
    (image-setup-script)))

(define (debian-payload-render)
  "Return @file{heks-render}, the command that renders this account's home.

It is the Void payload's: it re-renders every surface for a user who is already
set up, which is the command a person reaches for after changing a setting.
"
  (image-payload-script))

(define (debian-help-wrapper)
  "Return @file{heks-help}, the one command a lost person can remember."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the quickstart ======
#
# auto-generated file, DO NOT EDIT!
#
exec less ~a/quickstart.txt
"
          (debian-share-dir)))

(define (debian-setup-wrapper)
  "Return @file{/usr/local/bin/heks-setup}, the name a person types.

`heks-setup' installs the stores and renders a home, so it takes root: the
wrapper is what makes the documented command the short one.
"
  (format #f "#!/bin/sh
# ====== Heks-Linux: the setup command ======
#
# auto-generated file, DO NOT EDIT!
#
exec /usr/local/lib/heks-linux/~a \"$@\"
"
          (debian-setup-filename)))

(define (debian-render-wrapper)
  "Return @file{/usr/local/bin/heks-render}, the name a person types."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the render command ======
#
# auto-generated file, DO NOT EDIT!
#
exec /usr/local/lib/heks-linux/~a \"$@\"
"
          (image-payload-script-filename)))

;; ===========================================
;; The description
;; ===========================================

;; The daemons a package installs but does not start.
;;
;; Debian's `bluez' carries `bluetooth.service' and a preset of its own, and a
;; medium whose enable never ran has the package, the hardware and no daemon -
;; which does not look like a stopped service from the desktop.  `bluetoothctl'
;; blocks waiting for `org.bluez' instead of failing, so a bar that asks it for a
;; reading gets a command that has to be killed and a Bluetooth it reports as
;; absent.  Enabling it is one line and the failure is silent, which is the whole
;; reason it is written down here rather than assumed.
(define debian-enabled-services
  '("bluetooth.service"
    ;; The bar's power-profile reading is `powerprofilesctl', which is the
    ;; daemon's client: a medium with the package and no enabled unit renders a
    ;; power tile that can never appear, and nothing on screen says why.
    "power-profiles-daemon.service"
    ;; The virtual machines.  Debian enables `libvirtd.socket' from the
    ;; package's own preset and leaves the service to socket activation, which
    ;; starts a daemon on the first connection; naming the unit here is what
    ;; makes the medium's answer the same as the Void one's - the daemon is
    ;; running before anything asks, and `virt-manager' has something to
    ;; connect to.  `Also=' in the unit brings the sockets with it.
    "libvirtd.service"))

(define (debian-services-hook)
  "Return the live-build hook that enables @code{debian-enabled-services}.

live-build runs a file in @file{config/hooks/normal} inside the chroot once the
packages it names are installed, which is the first moment a unit exists to be
enabled - and a live-build rootfs is the installed system, so a unit enabled
here is a unit that starts on the medium.

A name in that list and a missing unit is a build that stops here.  The
alternative is a medium that boots with the package installed and the daemon
absent, which is the state this hook exists to end: the failure is invisible
until somebody wonders why the bar's Bluetooth tile is wrong."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the Debian medium's services ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux image debian) instead.
#
# A package installs a unit; starting it is a second step.  `systemctl enable'
# is the second step, and it works offline in a chroot because it writes a
# symlink rather than talking to a manager.

set -eu

for unit in ~a; do
    systemctl enable \"$unit\"
    systemctl is-enabled \"$unit\"
done
"
          (string-join debian-enabled-services " ")))

(define (debian-emacs-hook)
  "Return the live-build hook that builds the editor this medium carries.

GNU Emacs from master, by the same launcher the Void medium runs and the same one
an installed system keeps: the recipe is `(heks-linux emacs-build)', so the two
mediums cannot disagree about which flags an editor is built with.  live-build
runs a hook in @file{config/hooks/normal} inside the chroot, after the packages it
names are installed, which is exactly the moment the build dependencies are there.

The clean step is part of the hook and not a second one: a medium that carries a
compiler it used once is a medium with a gigabyte it does not need, and the
dependencies a build brought are the ones a build can take away - the editor is
installed into @file{/usr/local} and the package manager in the chroot never knew
it existed."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the Debian medium's editor ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux image debian) instead.

set -eu

/usr/local/lib/heks-linux/~a build
/usr/local/lib/heks-linux/~a clean
# The binary the recipe installed, by path: the chroot's PATH is live-build's,
# and an editor found by name is an editor found on whichever machine ran it.
~a/bin/emacs --version >/dev/null 2>&1 || {
    echo 'the editor did not install' >&2
    exit 1
}
~a/bin/emacs --version | head -n 1
"
          (emacs-build-script-filename)
          (emacs-build-script-filename)
          (emacs-prefix)
          (emacs-prefix)))

(define (debian-description)
  "Return the build as @code{(filename . contents)} pairs.

A description is a directory: live-build's configuration, its package list, the
payload under @file{config/includes.chroot} - which live-build copies onto the
live root - and the script that builds it.
"
  (append
   (list (cons (debian-config-filename) (debian-config-script))
         (cons (debian-package-list-filename)
               (format #f "~a\n" (string-join (debian-medium-packages) "\n")))
         (cons (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                       (debian-setup-filename))
               (debian-payload-setup))
         (cons (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                       (image-payload-script-filename))
               (debian-payload-render))
         (cons "config/includes.chroot/usr/local/bin/heks-setup"
               (debian-setup-wrapper))
         (cons "config/includes.chroot/usr/local/bin/heks-render"
               (debian-render-wrapper))
         (cons "config/includes.chroot/usr/local/bin/heks-help"
               (debian-help-wrapper))
         ;; The program the prompt starts a session through: the account's own
         ;; programs on the PATH, and the PATH it inherited kept.
         (cons (format #f "config/includes.chroot/usr/local/bin/~a"
                       (session-wrapper-filename))
               (session-wrapper-script))
         (cons (format #f "config/includes.chroot~a/quickstart.txt"
                       (debian-share-dir))
               (debian-quickstart))
         (cons "config/includes.chroot/etc/issue" (debian-issue))
         ;; The administrator at the desk: polkit's default answer to the power
         ;; menu and the network applet is a password dialog for every suspend,
         ;; and the group Debian puts an administrator in is `sudo'.  The rule
         ;; names both distributions' groups, so it is the same file on both
         ;; mediums - and, unlike sudoers, no package ships one by this name.
         (cons (format #f "config/includes.chroot~a" (polkit-rules-path))
               (polkit-wheel-rules))
         ;; The login prompt, and the sessions it offers.  Debian's greetd package
         ;; ships an agreety file, which is a shell and not this medium's desktop,
         ;; so the two files are rendered here - and every session entry is a
         ;; system file because the prompt reads that directory as the greeter's
         ;; own account.  A machine that builds Niri has one entry to add and one
         ;; already there.
         (cons (format #f "config/includes.chroot~a" greetd-config-path)
               (debian-greetd-config))
         (cons (format #f "config/includes.chroot~a" greeter-config-path)
               (debian-greeter-ui))
         ;; The editor's recipe, carried on the medium so that the system
         ;; installed from it rebuilds Emacs master with the command the build
         ;; itself ran, and the hook that runs it at build time.  The clean keeps
         ;; the packages the medium itself declares: a live-build rootfs is the
         ;; installed system, so a name this list carries must survive its own
         ;; build.
         (cons (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                       (emacs-build-script-filename))
               (emacs-build-script #:keep-source? #f #:target 'debian
                                   #:keep (debian-medium-packages)))
         (cons "config/hooks/normal/0100-heks-services.hook.chroot"
               (debian-services-hook))
         (cons "config/hooks/normal/0500-heks-emacs.hook.chroot"
               (debian-emacs-hook))
         (cons (debian-build-filename) (debian-build-script))
         (cons (debian-container-build-filename) (debian-container-build-script)))
   ;; The sessions the prompt lists, one system file each: the list is
   ;; (heks-linux greeter)'s, so the medium offers what the rest of the tree
   ;; offers, and a machine that builds Niri finds its entry already there.
   (debian-session-entries)
   ;; The modules the payload's Scheme programs load.  `heks-render' is one of
   ;; them, and this medium's copy of it is the Void payload's file: a launcher
   ;; with nothing behind it renders nothing, so the tree travels too - at the
   ;; same path, so the two media resolve the same module the same way.
   (image-module-files
    #:prefix (format #f "config/includes.chroot~a/src/heks-linux"
                     (image-payload-path)))))

(define (debian-program? contents)
  "Return whether @var{contents}, a file in the description, is a program.

live-build copies @file{config/includes.chroot} onto the medium as it stands, so
the mode a file is written with is the mode it has on the live system.  A file a
shell starts begins with its @code{#!} line, and everything else the description
holds is data a program reads.

The mode used to come from a list of names, and the list missed the four
wrappers and the two payload scripts: the medium shipped
@file{/usr/local/bin/heks-session} at 0644, so the login prompt's own @code{Exec}
line answered \"Permission denied\", and @command{sudo heks-setup} - the command
the quickstart exists for - did the same.  A mode read off the file itself cannot
go out of step with a file somebody added."
  (string-prefix? "#!" contents))

(define* (install-debian-image-config #:key (dir (debian-description-dir)))
  "Write the description into @var{dir} and return the directory.

The programs are written executable and everything else 0644: live-build copies
@file{config/includes.chroot} onto the medium as it stands, so a mode in the
description is the mode on the live system, and nothing between the two puts one
back.  @code{debian-program?} is what decides which is which.

A @file{dist/deb} directory is copied in as well: `maak deb-build' leaves the
collection's .deb files there, and a medium built after it carries them, so a
machine installed from this medium has its bar without fetching three packages.
A tree that never ran that task ships the medium it shipped before: the same
system, one download more.

The home the Void payload carries is rendered here too, at the same path and by
the same modules: this medium has no configuration phase of this tree's, so
`heks-setup' copies it into the account before it reaches for the network.  A
Debian installed from a medium without it is a compositor with no keybindings
until Guix answers, which is the gap the Void medium closed at its own build."
  ;; live-build copies `config/includes.chroot' onto the medium as it stands, so
  ;; the description is emptied before it is written: a file that stopped being
  ;; rendered - the settings of a program that has left the collection - is a
  ;; file the next medium would otherwise carry.  The top-level scripts are files
  ;; rather than a tree, and each is overwritten in place.
  (for-each (lambda (subtree)
              (remove-directory-tree! (format #f "~a/~a" dir subtree)))
            '("config" "auto"))
  (ensure-directory-tree! dir)
  (for-each (lambda (entry)
              (let ((path (car entry)))
                (install-config-file!
                 #:name (basename path)
                 #:dir (format #f "~a/~a" dir (dirname path))
                 #:contents (cdr entry)
                 #:perms (if (debian-program? (cdr entry)) 493 420))))
            (debian-description))
  ;; The first login's own files, at the path the Void payload carries them and
  ;; the same modules render them: this medium has no configuration phase to
  ;; copy them into the account, so `heks-setup' does it, and this is what makes
  ;; a Debian installed from here a desktop before a store has answered.  The
  ;; init system is this medium's, not the building machine's: it is what decides
  ;; whether the session's environment file or the session itself names the
  ;; account's PATH.
  (parameterize ((init-system 'systemd))
    (install-image-home!
     #:dir (format #f "~a/config/includes.chroot/usr/local/lib/heks-linux/~a"
                   dir (image-home-dir))))
  (copy-built-debs! dir)
  dir)

(define (copy-built-debs! dir)
  "Copy `dist/deb''s packages into the medium rooted at @var{dir}, if there are any.

The copy is a plain file copy, not a render, so it lives outside the description:
what the description holds is text this tree writes, and a .deb is a build of
somebody else's release."
  (let* ((source (debian-deb-source))
         (target (format #f "~a/config/includes.chroot~a" dir (debian-deb-dir)))
         (debs (if (file-exists? source)
                 (filter (lambda (name)
                           (string-suffix? ".deb" name))
                         (scandir source
                                  (lambda (name)
                                    (not (member name '("." ".."))))))
                 '())))
    (unless (null? debs)
      (ensure-directory-tree! target)
      (for-each (lambda (name)
                  (copy-file (format #f "~a/~a" source name)
                             (format #f "~a/~a" target name)))
                debs))))
