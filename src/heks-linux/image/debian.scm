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
  #:use-module (heks-linux image)
  #:use-module (heks-linux image debian-build)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux identity)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux platform)
  #:use-module (heks-linux containers)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux services)
  #:use-module (heks-linux session)
  #:use-module (heks-linux system)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux upgrade)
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
            debian-os-release
            debian-quickstart
            debian-issue
            debian-live-user
            debian-live-password
            debian-live-config-filename
            debian-live-config
            debian-live-component-filename
            debian-live-component-path
            debian-live-component
            debian-live-issue
            debian-live-issue-path
            debian-live-greetd-config-filename
            debian-live-greetd-config-path
            debian-live-greetd-config
            debian-greetd-getty
            debian-masked-units
            debian-firstboot-program-filename
            debian-firstboot-unit-name
            debian-firstboot-unit-path
            debian-firstboot-program-path
            debian-firstboot-program-on-medium
            debian-firstboot-script
            debian-firstboot-unit
            debian-enabled-services
            debian-niri-build-packages
            debian-niri-runtime-packages
            debian-niri-clean-packages
            debian-niri-hook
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
  (make-parameter debian-build-script-filename))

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
;; Niri, which Debian 13 does not package
;; ===========================================

;; Debian 13 carries no Niri and no xwayland-satellite, and the tiling session
;; is this tree's default session: a medium that could not run it would boot to
;; the prompt with its own default greyed out.  Both are built in the chroot
;; from tagged releases - v26.04 and v0.8.3 both declare Rust 1.85, which is
;; what trixie's own rustc ships, so the compiler the medium already carries is
;; the one that builds them.  The tags are pinned because a release is a version
;; a build can be compared against, not a branch that moved yesterday.
(define debian-niri-tag
  (make-parameter "v26.04"))

(define debian-xwayland-satellite-tag
  (make-parameter "v0.8.3"))

;; What the build needs that the medium's list does not already name: the
;; headers the two Rust workspaces link against, and the tools Debian's dev set
;; already carries (named anyway, so the hook states its own requirements).
(define debian-niri-build-packages
  (make-parameter
   '("pkg-config" "clang" "cargo" "rustc" "git"
     "libudev-dev" "libgbm-dev" "libxkbcommon-dev" "libegl1-mesa-dev"
     "libwayland-dev" "wayland-protocols" "libinput-dev" "libdbus-1-dev"
     "libsystemd-dev" "libseat-dev" "libpipewire-0.3-dev" "libpango1.0-dev"
     "libcairo2-dev" "libglib2.0-dev" "libdisplay-info-dev" "libxcb1-dev"
     "libxcb-cursor-dev")))

;; What the built binaries link at run time.  No package depends on them - the
;; compositor is not a .deb - so the medium's own list names them, and that is
;; what keeps an installed machine's `apt autoremove' from taking a library
;; nothing declares.
(define debian-niri-runtime-packages
  (make-parameter
   '("libudev1" "libgbm1" "libxkbcommon0" "libegl1" "libwayland-client0"
     "libwayland-server0" "libwayland-egl1" "libinput10" "libdbus-1-3"
     "libsystemd0" "libseat1" "libpipewire-0.3-0t64" "libpango-1.0-0"
     "libpangocairo-1.0-0" "libcairo2" "libglib2.0-0t64" "libdisplay-info2"
     "libxcb1" "libxcb-cursor0")))

;; ===========================================
;; The packages
;; ===========================================

;; The Debian backend's whole list, plus what only a medium needs.  `sudo` is
;; not on the desktop list because a desktop is logged into and sudo arrives with
;; a Debian user's groups; a live medium has a user with no password and no
;; account to have been created with, and `sudo heks-setup' is the one command
;; this medium is for.
;;
;; `user-setup` is the package live-config creates that account with:
;; @file{/usr/lib/live/config/0030-user-setup} exits at its first question when
;; the package is not there, and the getty generator logs the account in anyway.
;; A medium without it is the one that answered `user (automatic login)' and then
;; `Authentication failure' on its first console, because `--apt-recommends
;; false' keeps live-config's Recommends out.
(define (debian-medium-packages)
  "Return the packages the medium carries, sorted and deduplicated, as names.

The list is names and not package values because it is written to a file: a
symbol is a way of spelling a name in Scheme, and live-build reads text.

@code{debian-niri-runtime-packages} are on it beside the backend's own: the
compositor is built in the chroot and no package declares the libraries it
links, so the list is what keeps an installed machine's @command{apt autoremove}
from taking them for orphans."
  (map apt-package-name
       (package-sorted-set (append (heks-linux-apt)
                                   (debian-niri-runtime-packages)
                                   '("sudo" "user-setup"))
                           apt-package-name)))

(define (debian-niri-clean-packages)
  "Return the build packages the hook removes once the compositors are built.

What the medium's own list declares is not the hook's to remove - a clean that
took @command{cargo} or @command{clang} would break the development set a machine
installed from the medium is supposed to have - so the answer is the difference,
the same way the Emacs recipe's clean leaves its caller's packages alone."
  (lset-difference string=? (debian-niri-build-packages)
                   (debian-medium-packages)))

;; ===========================================
;; The live session, and what the medium says about itself
;; ===========================================

;; The account the medium logs in as.  live-config's own defaults
;; (@file{/usr/lib/live/init-config.sh} names the account and
;; @file{/usr/lib/live/config/0030-user-setup} the password) are what a live
;; session here is logged in as, and this tree writes the name into
;; @file{/etc/live/config.conf} so the two cannot be different names.
(define debian-live-user
  (make-parameter "user"))

(define debian-live-password
  (make-parameter "live"))

(define (debian-issue)
  "Return @file{/etc/issue}, the line a console prints before a login.

It is the machine's banner and not the medium's: the live medium has one of its
own (@code{debian-live-issue}), written over this file at boot in the copy the
medium runs from, so a disk that keeps this one is not a disk that says it is
live for ever."
  (format #f "
~a ~a (Debian ~a)
Type 'heks-help' for what this system is and what to do with it.

"
          image-name (image-version) (debian-suite)))

(define (debian-os-release)
  "Return @file{/etc/os-release} as the medium carries it.

The same file the Void image writes, from the same module: a system summary, a
login box and every tool that asks what it is running on read it, and a medium
that answers \"Debian GNU/Linux\" is a second system to whoever holds both.  What
differs is the one field that says what it is built on - @code{ID_LIKE=debian} -
because the packages come from Debian's archive and a tool that knows neither
name is better off on the path Debian's code takes."
  (os-release (image-version) #:like "debian"))

(define debian-live-config-filename
  (make-parameter "config/includes.chroot/etc/live/config.conf"))

(define (debian-live-config)
  "Return @file{/etc/live/config.conf} as the medium carries it.

live-config sources this before any of its components run, and every component
that names the live account reads @env{LIVE_USERNAME} from it: the getty
generator logs it in, user-setup creates it, sudo's component grants it, and this
medium's own component hands it the desktop's files.  One name, written here, so
a banner that says which account the medium logs in as cannot name another.

@env{LIVE_HOSTNAME} is the machine's name for as long as it runs from the medium,
and it is the hostname the Void image's @file{/etc/hostname} carries: the prompt
on the console and the shell's own prompt say the same thing on both media.  A
disk installed from the medium keeps the name Debian's installer asked for."
  (format #f "LIVE_USERNAME=~s\nLIVE_HOSTNAME=~s\n"
          (debian-live-user)
          (heks-linux-hostname)))

(define (debian-greetd-getty)
  "Return the getty for the console greetd takes, as Debian's systemd names it.

The same console @code{(heks-linux system)} parks Void's agetty for: one name,
built from the prompt's own virtual terminal, so the console greetd declares and
the getty that has to keep off it cannot disagree."
  (format #f "getty@tty~a.service" (greeter-vt)))

(define (debian-masked-units)
  "Return the systemd units the medium masks, as names.

A mask is a link to @file{/dev/null} in @file{/etc/systemd/system}, and the one
here is the getty on the console greetd declares.  Debian's systemd enables a
getty on every console and Debian's greetd opens tty1, so the two wrote to one
screen - a person saw @samp{user (automatic login)} where the prompt was meant to
be.  Void's medium stops its own getty for the console greetd takes, for the same
reason.  The mask is in the rootfs a machine is installed from as well, where the
prompt is the login."
  (list (debian-greetd-getty)))

(define debian-live-component-filename
  (make-parameter "0035-heks-live"))

(define debian-live-issue-path
  (make-parameter (format #f "config/includes.chroot~a/issue-live"
                          (debian-share-dir))))

(define debian-live-greetd-config-filename
  (make-parameter "greetd-live.toml"))

(define (debian-live-greetd-config-path)
  "Return the path, in the description, of the live medium's own prompt.

Beside the banner, and in the same copy of the medium the disk is not built
from: a machine installed from this medium keeps @file{/etc/greetd/config.toml}
as it is, and that one asks."
  (format #f "config/includes.chroot~a/~a" (debian-share-dir)
          (debian-live-greetd-config-filename)))

(define (debian-live-greetd-config)
  "Return the live medium's @file{/etc/greetd/config.toml}, as text.

@code{debian-greetd-config} with one table more: the live account starts its
session before the prompt, so booting the medium is booting the desktop it
carries.  The account's password is printed on the console banner anyway, so
asking for it is a keystroke that keeps nobody out."
  (parameterize ((greeter-autologin-user (debian-live-user)))
    (greetd-config #:user (debian-greeter-user))))

(define (debian-live-component-path)
  "Return the path the live-config component is rendered to."
  (format #f "config/includes.chroot/usr/lib/live/config/~a"
          (debian-live-component-filename)))

(define (debian-live-issue)
  "Return the banner the live medium's consoles print above their login prompt.

What it adds to the machine's own banner is what somebody at a console cannot
guess: the account the medium logs in as, its password, and that sudo takes none.
Void's medium says the same three things on its consoles.  It is written where
@file{/etc/issue} is read, in the copy the medium runs from, so a disk installed
from the medium keeps the plain one."
  (format #f "~a ~a (Debian ~a, live)
Type 'heks-help' for what this medium is and what to do with it.

The live user is ~a, password ~a, with passwordless sudo.
The boot menu's first entry, and its default, is Install Heks GNU/Linux:
Debian's installer.  Reboot to put a system on a disk; this is the live session.
"
          image-name (image-version) (debian-suite)
          (debian-live-user) (debian-live-password)))

(define (debian-live-component)
  "Return the live-config component that gives the live account its session.

live-config runs every program under @file{/usr/lib/live/config} at boot, in name
order, and the number puts this one after the component that creates the account
and before the ones that start a display manager.  A machine installed from the
medium does not boot with @code{boot=live}, so it never runs it: there,
@code{heks-setup} hands the same files to the account.

Three things, and all of them are the live session's.  The desktop's files - the
compositor's configuration, the bar's, the launcher's, the session's - travel on
the medium for the machine that keeps it, and the live account is a machine that
can start a session before any store answers: without them, the prompt would log
in to a compositor with no keybindings and no way to open a terminal.  The
banner, in the copy the medium runs from.  And the login: the live account's
session starts at boot with nobody to ask, from the file of its own that
@code{debian-live-greetd-config} renders, so the disk keeps the prompt."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the live medium's own session ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux image debian) instead.
#
# live-config runs this at boot on the medium, after the component that creates
# the account.  A machine installed from the medium never runs it.

. /usr/lib/live/config.sh

Init ()
{
    if component_was_executed \"heks-live\"
    then
        exit 0
    fi

    echo -n \" heks-live\"
}

Config ()
{
    # The banner a console prints: the machine's own file is the plain one.
    if [ -f ~a/issue-live ]
    then
        cp ~a/issue-live /etc/issue
    fi

    # The prompt this medium boots to: the live account's session starts before
    # it, and the prompt is what greetd starts when that session ends.  The
    # installed system's copy of this file is the prompt with no session before
    # it, which is why the live one is written here and not on the disk.
    if [ -f ~a/~a ]
    then
        cp ~a/~a /etc/greetd/config.toml
        echo \": the live account's session starts at boot\"
    fi

    # The desktop's files, without clobbering a file the account already has:
    # --skip-old-files is what makes \"the account's file wins\" exit zero, which
    # cp -n does not on coreutils' newer spelling.
    home=\"$(getent passwd \"${LIVE_USERNAME}\" | cut -d: -f6)\"
    if [ -n \"${home}\" ] && [ -d \"${home}\" ] && [ -d ~a ]
    then
        tar -C ~a -cf - . | tar -C \"${home}\" -xf - --skip-old-files
        chown -R \"${LIVE_USERNAME}:\" \"${home}\"
        echo \": the desktop's files are in ${home}\"
    fi

    touch /var/lib/live/config/heks-live
}

Init
Config
"
          (debian-share-dir) (debian-share-dir)
          (debian-share-dir) (debian-live-greetd-config-filename)
          (debian-share-dir) (debian-live-greetd-config-filename)
          (format #f "~a/~a" (image-payload-path) (image-home-dir))
          (format #f "~a/~a" (image-payload-path) (image-home-dir))))

;; ===========================================
;; What the medium says about itself
;; ===========================================

(define debian-greeter-user
  (make-parameter "_greetd"))

(define (debian-greetd-config)
  "Return @file{/etc/greetd/config.toml} as the Debian medium carries it.

One thing differs from the Void medium's file, and it is the distribution's:
Debian's greetd package creates @code{_greetd} where Void's creates
@code{_greeter}, and greetd refuses to start a prompt as an account that does
not exist.  The session behind the prompt is the tree's own default -
@code{greeter-session}, Niri - because the medium builds it in the chroot now;
LabWC, which Debian packages, is the second row of the prompt's list.

Without this file the medium would log in through the @command{agreety} prompt
Debian's package ships, which is a shell and not the session this medium is
carrying a desktop for."
  (greetd-config #:user (debian-greeter-user)))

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

The boot menu's first entry, and its default, is Install Heks GNU/Linux:
Debian's installer.  Boot the medium and press Enter (or pick the entry), and
install Debian as you would any Debian.  The live entries below it boot the
session this page is read in.

When it finishes and the machine boots, log in and:

  # the desktop's own three programs, if this medium carries them
  sudo apt-get install -y /var/lib/heks/debs/*.deb

  sudo heks-setup <your-account>

heks-setup clones this project's pinned checkout into the account, installs the
one package Debian does not put in a base for Guix's installer (uidmap), GNU
Guix, and renders every file the desktop reads.  It is minutes of download
and one long render, and it says which phase it is in as it goes.  It is safe to
run again.

Both sessions the prompt offers are on this medium: Niri, the tiling one and the
default, which the medium builds from its own repository into /usr/local, and
LabWC, which Debian packages.  Niri's X11 satellite, which the launcher needs, is
built with it.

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

At the login prompt the live user is ~a, password ~a, with passwordless sudo;
Ctrl+Alt+F2 is a console of its own, logged in as that account already.  The
session behind the prompt carries the desktop's own files - the compositor's
settings, the bar's, the launcher's - and Super+Return opens a terminal in it.

After the first boot
--------------------

The installed machine runs this itself: heks-firstboot.service is a unit that
starts on the first boot off the medium, finds the account Debian's installer
created, installs the collection's packages if it has to, and runs heks-setup
for that account.  It says which phase it is in as it goes and writes the whole
record to /var/log/heks-setup.log (journalctl -u heks-firstboot for the unit's
own).  When it is done, log out and the prompt offers the two sessions; a boot
after the one it succeeded on does not run it again.

If it did not run - a machine installed with no network, or a medium built
without the collection's packages - the three commands are:

  1. sudo apt-get update                     # the medium carries no index
  2. sudo apt-get install -y /var/lib/heks/debs/*.deb    # if it is not done
  3. sudo heks-setup <your-account>          # the stores, then the desktop

If the first of them answers 'not in the sudoers file', Debian's installer made
the account without the sudo group - it leaves it out when a root password is
given.  Log in as root at the same console, where `usermod -aG sudo <you>'
takes one command, and log back in: every command on this page needs it.

A heks-setup somebody ran by hand is the same answer as the unit's own: it
leaves /var/lib/heks/firstboot-done beside it, so the next boot does not run it
again.  Ctrl+Alt+F4 is a plain console while it runs.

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
          image-name (image-version) (debian-suite)
          (debian-live-user) (debian-live-password)))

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
  "Return @file{build-iso.sh}: the launcher of the medium's build.

What the build does is @code{(heks-linux image debian-build)}'s - one live-build
run, the ISO it leaves named after this tree, and a checksum beside it - and this
file is what finds an interpreter for that program.  It has to, and it is shell
for that reason: it is what a person runs, and a task starts it as root, so it may
not assume the @env{PATH} the renderer had.  See @code{image-build-launcher} for
the four places it looks.

The description is the directory the file is in, so the build works from a
checkout, from @file{dist/image-debian}, or from a copy somebody was handed."
  (image-build-launcher
   #:name (debian-build-filename)
   #:src "config/includes.chroot/usr/local/lib/heks-linux/src"
   #:form (format #f "((@ (heks-linux image debian-build) debian-build-main) \
(cdr (command-line)) #:iso-name ~s)"
                  (debian-image-name))))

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
nothing else changes: Debian at the suite the medium is for, live-build installed
in it, and @file{build-iso.sh} itself run inside it, so there is one build with
two ways to reach it.

The launcher, because what the container runs is a program of this tree: the
engine, the flags each container needs and the one shell line that installs
live-build are @code{(heks-linux image debian-build)}'s, and this file finds an
interpreter for them the way @file{build-iso.sh} does."
  (image-build-launcher
   #:name (debian-container-build-filename)
   #:src "config/includes.chroot/usr/local/lib/heks-linux/src"
   #:form (format #f "((@ (heks-linux image debian-build) \
debian-container-build-main) (cdr (command-line)) #:image ~s)"
                  (debian-container-image))))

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
;; The installed machine's first boot
;; ===========================================

;; Debian's installer writes a disk and asks the account its name; it runs
;; nothing of this tree's.  So the machine finishes itself on its first boot -
;; the half the Void medium's installer does before it reboots, or leaves as a
;; core service when it could not.
;;
;; One oneshot unit, and two conditions that are the whole of what makes it safe:
;; the marker it leaves, so it runs once, and `boot=live', so it never runs on
;; the medium - the live system *is* this rootfs, and the medium boots it.
(define (debian-firstboot-marker)
  "Return the file the unit asks about, which is the one the setup writes."
  (image-firstboot-done-path))

(define debian-firstboot-program-filename
  (make-parameter "heks-firstboot"))

(define debian-firstboot-unit-name
  (make-parameter "heks-firstboot.service"))

(define (debian-firstboot-unit-path)
  "Return the path, in the description, of the unit."
  (format #f "config/includes.chroot/etc/systemd/system/~a"
          (debian-firstboot-unit-name)))

(define (debian-firstboot-program-path)
  "Return the path, in the description, of the program the unit runs."
  (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
          (debian-firstboot-program-filename)))

(define (debian-firstboot-program-on-medium)
  "Return the path that program has on the machine, which is what the unit names."
  (format #f "/usr/local/lib/heks-linux/~a" (debian-firstboot-program-filename)))

(define (debian-firstboot-script)
  "Return @file{heks-firstboot}: the setup an installed machine runs for itself.

Three answers before the setup starts, and each one is a way an install of this
medium goes wrong:

- Whose desktop?  Debian's installer asks for one account's name and gives it a
  uid above 1000; that is the account the desktop is rendered for, found by the
  same test the installer's own answer satisfies - a login shell and a uid a
  person was given.  A Nix build user has a nologin shell and is passed over.
- Is @command{maak} there?  It is this tree's task runner and the setup runs it,
  and on Debian it arrives as one of the collection's packages, which a medium
  built where Debian's packaging tools are not carries none of.  The .deb files
  the medium does carry are installed first, because a person on the machine
  would have to, and the message when there are none says what the medium is
  missing rather than leaving a task name that does not exist.
- Did it finish?  The marker is written only after the setup returns, so a run
  that failed - a machine installed with no network, a download that did not
  arrive - is tried again at the next boot rather than lost."
  (format #f "#!/bin/sh
# ====== Heks-Linux first boot ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux image debian) instead.
#
# Runs once on a machine installed from the medium, for the account the installer
# created.  The unit that starts it is conditioned on the marker below, so a run
# that fails is tried again at the next boot and one that succeeds is never run
# twice - and on the medium itself it does not run at all.

set -eu

marker=~a

account=
while IFS=: read -r name _pw uid _gid _gecos _home shell; do
    case \"$shell\" in
        */nologin|*/false|*/sync) continue ;;
    esac
    if [ \"$uid\" -ge 1000 ] && [ \"$uid\" -lt 65534 ]; then
        account=$name
        break
    fi
done <<EOF
$(getent passwd)
EOF
if [ -z \"$account\" ]; then
    echo 'heks-firstboot: no account above uid 1000 to render a desktop for' >&2
    exit 0
fi

# The ids a rootless container maps: podman and distrobox run the account's
# containers as a range of ids the account does not own, and these two files
# say which range is whose.  Debian's installer chose the account's name, so
# the line is written here rather than at build time - and only when the
# account has none, because a machine that came with one keeps it.
for ids in subuid subgid; do
    [ -f \"/etc/$ids\" ] || install -m 644 /dev/null \"/etc/$ids\"
    grep -q \"^$account:\" \"/etc/$ids\" || echo ~a >> \"/etc/$ids\"
done

# The collection's packages, when the medium carried them: maak is one of them
# and the setup is a task runner.
if ! command -v maak >/dev/null 2>&1; then
    if ls ~a/*.deb >/dev/null 2>&1; then
        DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends ~a/*.deb
    fi
fi
command -v maak >/dev/null 2>&1 || {
    echo 'heks-firstboot: maak is not installed' >&2
    echo '  this medium carried no collection packages: build it on a Debian machine,' >&2
    echo '  or install ~a/*.deb and run heks-setup by hand' >&2
    exit 1
}

echo \"heks-firstboot: finishing the desktop for $account\"
/usr/local/bin/heks-setup \"$account\"

install -d -m 755 \"$(dirname \"$marker\")\"
touch \"$marker\"
"
          (debian-firstboot-marker)
          (string-trim-right (containers-subordinate-ids "$account") #\newline)
          (debian-deb-dir) (debian-deb-dir) (debian-deb-dir)))

(define (debian-firstboot-unit)
  "Return @file{heks-firstboot.service}: what starts that program, once.

@option{After=network-online.target} with a @option{Wants=} on the same target
is what makes the first boot of an offline machine not count: the unit waits for
the network, and the network is what the stores arrive over.  The setup is an
hour of downloads and builds, so the unit is a oneshot with no timeout and no
restart - what it leaves behind on failure is the absent marker, which is the
retry at the next boot."
  (format #f "[Unit]
Description=~a: finish the desktop on this machine's first boot
Documentation=https://github.com/jjba23/heks-linux
After=network-online.target
Wants=network-online.target
# Once.  The marker is what says this machine has finished itself, and it is
# written by the setup this runs.
ConditionPathExists=!~a
# Never on the medium: the live system is this rootfs, and `boot=live' is the
# one thing that tells them apart.
ConditionKernelCommandLine=!boot=live

[Service]
Type=oneshot
ExecStart=~a
TimeoutStartSec=infinity

[Install]
WantedBy=multi-user.target
"
          image-name
          (debian-firstboot-marker)
          (debian-firstboot-program-on-medium)))

;; ===========================================
;; The description
;; ===========================================

;; The daemons a package installs but does not start.
;;
;; Debian's `bluez' carries `bluetooth.service' and a preset of its own, and a
;; medium whose enable never ran has the package, the hardware and no daemon -
;; which does not look like a stopped service from the desktop.  The list, and
;; why each unit is on it, is `system-systemd-units` in (heks-linux system): a
;; machine catching up with the tree - `maak system-reconfigure` - reads the same
;; list the build reads, without loading a build.
(define debian-enabled-services
  system-systemd-units)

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
it existed.

The first question is whether the chroot already carries the editor, and it is
asked because the build drops the stages of a description that changed and keeps
the chroot they were built in: the hooks run again over a chroot whose
@file{/usr/local/bin/emacs} the last build installed, and the recipe is an hour of
compiling what is already there.  The binary is asked by path for the reason
below, and an editor that is already installed is the one this medium means to
carry until a build says otherwise."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the Debian medium's editor ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux image debian) instead.

set -eu

# The binary the recipe installed, by path: the chroot's PATH is live-build's,
# and an editor found by name is an editor found on whichever machine ran it.
if ~a/bin/emacs --version >/dev/null 2>&1; then
    echo 'the editor is already in this chroot: nothing to build'
else
    /usr/local/lib/heks-linux/~a build
    /usr/local/lib/heks-linux/~a clean
fi
~a/bin/emacs --version >/dev/null 2>&1 || {
    echo 'the editor did not install' >&2
    exit 1
}
~a/bin/emacs --version | head -n 1
"
          (emacs-prefix)
          (emacs-build-script-filename)
          (emacs-build-script-filename)
          (emacs-prefix)
          (emacs-prefix)))

(define (debian-niri-hook)
  "Return the live-build hook that builds the compositors this medium carries.

Debian 13 carries neither Niri nor xwayland-satellite: Niri is the tiling
session behind the prompt and the satellite is how the X11 launcher reaches it
under Niri, so a medium without both boots to a prompt whose default session is
not installed.  The hook builds them at the tagged releases @code{debian-niri-tag}
and @code{debian-xwayland-satellite-tag} name, with the Cargo the medium carries
- both releases declare Rust 1.85, and trixie's rustc is 1.85.1, so the
distribution's toolchain is the one that builds them.

The binaries land in @file{/usr/local/bin}, which the installed machine inherits
because a live-build rootfs is what its installer copies; the build's own headers
and its cargo cache go afterwards, one @command{apt-get remove} per package,
because a package manager refuses a transaction whole and a name it will not
remove must not take the rest with it.  Nothing the medium's own package list
declares is on that list: @code{debian-niri-clean-packages} subtracts it.

The first question is whether the chroot already carries the two binaries, for
the reason the Emacs hook asks it: live-build re-runs the hooks over a kept
chroot, and a second compile is minutes for programs that are already there."
  (format #f "#!/bin/sh
# ====== Heks-Linux: the Debian medium's compositors ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux image debian) instead.

set -eu

# The binaries by path: the chroot's PATH is live-build's, and a compositor
# found by name is one found on whichever machine ran the build.
if /usr/local/bin/niri --version >/dev/null 2>&1 \\
   && /usr/local/bin/xwayland-satellite -version >/dev/null 2>&1; then
    echo 'niri is already in this chroot: nothing to build'
else
    apt-get update -qq
    apt-get install -y --no-install-recommends ~a
    cargo install --locked --git https://github.com/YaLTeR/niri \\
        --tag ~a niri --root /usr/local
    cargo install --locked --git https://github.com/Supreeeme/xwayland-satellite \\
        --tag ~a xwayland-satellite --root /usr/local
    for package in ~a; do
        apt-get remove -y \"$package\" || true
    done
    rm -rf /root/.cargo
fi
/usr/local/bin/niri --version
/usr/local/bin/xwayland-satellite -version
"
          (string-join (debian-niri-build-packages) " ")
          (debian-niri-tag)
          (debian-xwayland-satellite-tag)
          (string-join (debian-niri-clean-packages) " ")))

;; ===========================================
;; The boot menu
;; ===========================================

;; live-build generates both of the medium's boot menus from the templates under
;; `config/bootloaders', and its own default is the first live entry.  The
;; medium exists to install, so these overrides put Debian's installer first
;; and mark it as the default in both menus: ISOLINUX gets the installer's
;; include before the live entries, and GRUB - whose default is its first entry
;; - gets the installer sourced first.

(define (debian-bootmenu-syslinux-menu)
  "Return @code{config/bootloaders/syslinux_common/menu.cfg}.

live-build substitutes @code{@OPTIONAL_INSTALLER_INCLUDE@} with
@code{include install.cfg} when the medium carries an installer; moving the
placeholder ahead of @code{include live.cfg} is what puts the installer first in
the ISOLINUX menu."
  "menu hshift 0
menu width 82

menu title Boot menu
include stdmenu.cfg
@OPTIONAL_INSTALLER_INCLUDE@
include live.cfg
menu begin utilities
\tmenu label ^Utilities
\tmenu title Utilities
\tinclude stdmenu.cfg
\tlabel mainmenu
\t\tmenu label ^Back..
\t\tmenu exit
\tinclude utilities.cfg
menu end

menu clear
")

(define (debian-bootmenu-syslinux-live)
  "Return @code{config/bootloaders/syslinux_common/live.cfg.in}.

The live entries stay, with the same labels and kernel arguments live-build
generates; the @code{menu default} line is the one change, because the default
is the installer now."
  "label live-@FLAVOUR@
\tmenu label ^Live system (@FLAVOUR@)
\tlinux @LINUX@
\tinitrd @INITRD@
\tappend @APPEND_LIVE@

label live-@FLAVOUR@-failsafe
\tmenu label Live system (@FLAVOUR@ fail-safe mode)
\tlinux @LINUX@
\tinitrd @INITRD@
\tappend @APPEND_LIVE_FAILSAFE@
")

(define (debian-bootmenu-syslinux-install)
  "Return @code{config/bootloaders/syslinux_common/install_text.cfg}.

The installer entry says what it installs and is the one the menu preselects;
the advanced installer submenus live-build writes stay as they were."
  "label installstart
\tmenu label ^Install Heks GNU/Linux
\tmenu default
\tlinux @KERNEL_DI@
\tinitrd @INITRD_DI@
\tappend vga=788 @APPEND_INSTALL@ --- quiet

menu begin install
\tmenu label ^Advanced install options
\tmenu title Advanced install options
\tinclude stdmenu.cfg
\tlabel mainmenu
\t\tmenu label ^Back..
\t\tmenu exit

\tmenu begin textinstall
\t\tmenu label ^Text installer
\t\tmenu title Text installer
\t\tinclude stdmenu.cfg
\t\tlabel mainmenu
\t\t\tmenu label ^Back..
\t\t\tmenu exit

\t\tlabel install
\t\t\tmenu label ^Install
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend vga=788 @APPEND_INSTALL@ --- quiet

\t\tlabel expert
\t\t\tmenu label E^xpert install
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend priority=low vga=788 @APPEND_INSTALL@

\t\tlabel auto
\t\t\tmenu label ^Automated install
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend auto=true priority=critical vga=788 @APPEND_INSTALL@ --- quiet

\t\tlabel rescue
\t\t\tmenu label ^Rescue mode
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend rescue/enable=true vga=788 @APPEND_INSTALL@ --- quiet
\tmenu end

\tmenu begin textinstalldark
\t\tmenu label Text installer with dar^k theme
\t\tmenu title Text installer with dark theme
\t\tinclude stdmenu.cfg
\t\tlabel mainmenu
\t\t\tmenu label ^Back..
\t\t\tmenu exit

\t\tlabel darkinstall
\t\t\tmenu label ^Install
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend vga=788 theme=dark @APPEND_INSTALL@ --- quiet

\t\tlabel darkexpert
\t\t\tmenu label E^xpert install
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend priority=low vga=788 theme=dark @APPEND_INSTALL@

\t\tlabel darkauto
\t\t\tmenu label ^Automated install
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend auto=true priority=critical vga=788 theme=dark @APPEND_INSTALL@ --- quiet

\t\tlabel darkrescue
\t\t\tmenu label ^Rescue mode
\t\t\tlinux @KERNEL_DI@
\t\t\tinitrd @INITRD_DI@
\t\t\tappend rescue/enable=true vga=788 theme=dark @APPEND_INSTALL@ --- quiet
\tmenu end
menu end
")

(define (debian-bootmenu-grub)
  "Return @code{config/bootloaders/grub-pc/grub.cfg}.

GRUB boots its first entry when the menu times out, so the installer is sourced
before the live entries; the rest of live-build's template, including its
placeholders, is kept."
  "source /boot/grub/config.cfg

# Installer (if any) - first, and the default
if @ENABLE_INSTALL_MENU@; then

source\t/boot/grub/install_start.cfg

submenu 'Advanced install options ...' --hotkey=a {

\tsource /boot/grub/theme.cfg

\tsource\t/boot/grub/install.cfg

}
fi

# Live boot
@LINUX_LIVE@

# You can add more entries like this
# menuentry \"Alternate live boot\" {
# linux @KERNEL_LIVE@ @APPEND_LIVE@ custom options here
# initrd @INITRD_LIVE@
# }
# menuentry \"Alternate graphical installer\" {
# linux @KERNEL_GI@ @APPEND_GI@ custom options here
# initrd @INITRD_GI@
# }
# menuentry \"Alternate textual installer\" {
# linux @KERNEL_DI@ @APPEND_DI@ custom options here
# initrd @INITRD_DI@
# }

submenu 'Utilities...' --hotkey=u {

\tsource /boot/grub/theme.cfg

\t# Memtest (if any)
\tif @ENABLE_MEMTEST@; then
\t\tsource /boot/grub/memtest.cfg
\tfi

\t# Firmware setup (UEFI)
\tif [ \"${grub_platform}\" = \"efi\" ]; then
\t\tmenuentry \"UEFI Firmware Settings\" --hotkey=f {
\t\t\tfwsetup
\t\t}
\tfi

\t# Verify the checksums
\tif @ENABLE_VERIFY_CHECKSUMS@; then
\t\tmenuentry \"Verify integrity of the boot medium\" --hotkey=v {
\t\t\tlinux\t@KERNEL_LIVE@ @APPEND_VERIFY_CHECKSUMS@
\t\t\tinitrd\t@INITRD_LIVE@
\t\t}
\tfi
}
")

(define (debian-bootmenu-grub-install-start)
  "Return @code{config/bootloaders/grub-pc/install_start_text.cfg}.

The entry says what it installs; live-build copies it to
@file{install_start.cfg} because this medium builds the text installer."
  "menuentry 'Install Heks GNU/Linux' --hotkey=i {
\tlinux\t@KERNEL_DI@ vga=788 @APPEND_INSTALL@ --- quiet
\tinitrd\t@INITRD_DI@
}
")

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
         (cons "config/includes.chroot/etc/os-release" (debian-os-release))
         ;; The live session's own files: the banner its consoles print, naming
         ;; the account the medium logs in as, the component that writes it and
         ;; gives that account the desktop's files, the prompt that starts that
         ;; account's session by itself, and the account's name.
         (cons (debian-live-issue-path) (debian-live-issue))
         (cons (debian-live-greetd-config-path) (debian-live-greetd-config))
         (cons (debian-live-component-path) (debian-live-component))
         (cons (debian-live-config-filename) (debian-live-config))
         ;; The installed machine's first boot: the unit that starts the setup
         ;; once, for the account Debian's installer created, and the program it
         ;; runs.  Both are on the medium because the medium is what the machine
         ;; is installed from, and the unit never runs there: `boot=live' is the
         ;; condition it is turned off by.
         (cons (debian-firstboot-unit-path) (debian-firstboot-unit))
         (cons (debian-firstboot-program-path) (debian-firstboot-script))
         ;; The administrator at the desk: polkit's default answer to the power
         ;; menu and the network applet is a password dialog for every suspend,
         ;; and the group Debian puts an administrator in is `sudo'.  The rule
         ;; names both distributions' groups, so it is the same file on both
         ;; mediums - and, unlike sudoers, no package ships one by this name.
         (cons (format #f "config/includes.chroot~a" (polkit-rules-path))
               (polkit-wheel-rules))
         ;; The host firewall: the same rules every other backend installs and
         ;; `heks-system' writes on a machine that predates a rule.  Debian's
         ;; package ships the unit disabled and an empty /etc/nftables.conf, so
         ;; the medium carries the ruleset and the services hook enables the
         ;; unit that loads it at boot.
         (cons (format #f "config/includes.chroot~a" (system-firewall-path))
               (system-firewall-conf))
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
         ;; The unattended upgrade, carried the way the Void medium carries it:
         ;; the program in the chroot's own bin - a system service runs before
         ;; anybody logs in, so the account's `~/.local/bin' is not where this
         ;; belongs - and the oneshot unit and timer next to it.  The hook below
         ;; enables the timer, which is what `systemctl enable' writes: a link in
         ;; `timers.target.wants'.
         (cons (format #f "config/includes.chroot~a/~a"
                       (upgrade-program-dir) (upgrade-filename))
               (upgrade-program))
         (cons (format #f "config/includes.chroot/etc/systemd/system/~a.service"
                       (upgrade-filename))
               (upgrade-systemd-service))
         (cons (format #f "config/includes.chroot/etc/systemd/system/~a.timer"
                       (upgrade-filename))
               (upgrade-systemd-timer))
         (cons "config/hooks/normal/0100-heks-services.hook.chroot"
               (debian-services-hook))
         ;; Niri and xwayland-satellite, the two compositor-side programs no
         ;; Debian 13 package carries: built from tagged releases in the chroot,
         ;; into /usr/local, which the installed machine inherits.
         (cons "config/hooks/normal/0400-heks-niri.hook.chroot"
               (debian-niri-hook))
         (cons "config/hooks/normal/0500-heks-emacs.hook.chroot"
               (debian-emacs-hook))
         ;; The boot menus, both of them: the installer is the first entry and
         ;; the default, and the live entries stay under it.
         (cons "config/bootloaders/syslinux_common/menu.cfg"
               (debian-bootmenu-syslinux-menu))
         (cons "config/bootloaders/syslinux_common/live.cfg.in"
               (debian-bootmenu-syslinux-live))
         (cons "config/bootloaders/syslinux_common/install_text.cfg"
               (debian-bootmenu-syslinux-install))
         (cons "config/bootloaders/grub-pc/grub.cfg"
               (debian-bootmenu-grub))
         (cons "config/bootloaders/grub-pc/install_start_text.cfg"
               (debian-bootmenu-grub-install-start))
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

(define (install-debian-mask! path)
  "Point @var{path} at @file{/dev/null}, which is how systemd masks a unit.

The render owns its half of the description, so a link already there is replaced:
a re-render after a unit stopped being masked must not leave the old one."
  (ensure-directory-tree! (dirname path))
  (catch 'system-error
         (lambda () (delete-file path))
         (lambda (key . args) #f))
  (symlink "/dev/null" path))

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
  ;; rather than a tree, and each is overwritten in place.  What is not ours is
  ;; left alone: live-build writes config/common, bootstrap, chroot, binary and
  ;; source from `auto/config' and symlinks its own hooks into config/hooks/live,
  ;; and a render that removed those made `lb build' skip `lb config' and fall
  ;; back to live-build's defaults while the stage stamps still spoke for the old
  ;; tree.
  (for-each (lambda (subtree)
              (remove-directory-tree! (format #f "~a/~a" dir subtree)))
            '("config/includes.chroot" "config/package-lists"
              "config/hooks/normal" "auto"
              "config/bootloaders/syslinux_common"
              "config/bootloaders/grub-pc"))
  (ensure-directory-tree! dir)
  (for-each (lambda (entry)
              (let ((path (car entry)))
                (install-config-file!
                 #:name (basename path)
                 #:dir (format #f "~a/~a" dir (dirname path))
                 #:contents (cdr entry)
                 #:perms (if (debian-program? (cdr entry)) 493 420))))
            (debian-description))
  ;; The units this medium masks, which systemd spells as a link to /dev/null.
  ;; `debian-masked-units' says which and why; a mask is a link and not a file
  ;; with contents, so it is made here rather than in the description.
  (for-each (lambda (unit)
              (install-debian-mask!
               (format #f "~a/config/includes.chroot/etc/systemd/system/~a"
                       dir unit)))
            (debian-masked-units))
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
