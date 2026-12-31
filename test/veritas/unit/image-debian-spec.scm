;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux image debian): the live-build description, and the
;; two things it promises.
;;
;; The Debian medium is the second-class one and says so: it is a Debian live
;; system built by Debian's own live-build, carrying this tree's payload and its
;; packages, with Debian's installer rather than a wizard of this tree's.  What
;; the suite can prove is the shape of that: the configuration names the
;; distribution it builds and the installer it carries, the package list is the
;; Debian backend's plus the medium's own, the payload is where a person's shell
;; looks for it, and nothing from the Void build leaks in.
;;
;;; Code:

(define-module (veritas unit image-debian-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux image)
  #:use-module (heks-linux containers)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux image debian)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux system)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux model)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (write-text-file! path contents)
  "Write @var{contents} to @var{path}, making the directory above it."
  (system* "mkdir" "-p" (dirname path))
  (call-with-output-file path (lambda (port) (display contents port))))

(define (tree-files root)
  "Return every file below @var{root}, named relative to it."
  (let walk ((relative "") (base root))
    (append-map
     (lambda (name)
       (let ((rel (if (string-null? relative)
                    name
                    (format #f "~a/~a" relative name)))
             (full (format #f "~a/~a" base name)))
         (if (eq? 'directory (stat:type (lstat full)))
           (walk rel full)
           (list rel))))
     (scandir base
              (lambda (name) (not (member name '("." ".."))))))))

(define (model-artefact? path)
  "Return @code{#t} when @var{path} is a file only a machine with the model has."
  (any (lambda (needle) (contains? path needle))
       '(".gguf" "llama-server" "heks-model" "model.sock" "runner.version"
         ".local/share/heks-linux/model" ".local/state/heks-linux/model")))

(define (write-model-fixture! root)
  "Write a fake installed model under @var{root} and return its three paths."
  (let* ((tier (model-tier-named 'default))
         (weights (format #f "~a/weights" root))
         (runner (format #f "~a/runner" root))
         (stamp (format #f "~a/runner.version" root)))
    (write-text-file! (format #f "~a/llama-b~a/llama-server"
                              runner (model-runner-version))
                      "#!/bin/sh\n")
    (write-text-file! stamp (model-runner-version))
    (write-text-file! (format #f "~a/~a" weights (model-tier-weights tier)) "")
    (write-text-file! (format #f "~a/~a.version" weights
                              (model-tier-weights tier))
                      (model-tier-digest tier))
    (list weights runner stamp)))

(define (described path)
  "Return the contents the description writes at @var{path}."
  (let ((entry (assoc path (debian-description))))
    (if entry
      (cdr entry)
      (error "the description does not hold" path))))

(define (rendered-paths)
  "Return the paths the description writes, as a list."
  (map car (debian-description)))

(define (config-cases)
  (suite "The live-build configuration"
    (test "It Builds Debian, And Says Which Debian"
      (let ((config (described (debian-config-filename))))
        (assert-true (contains? config "lb config")
          #:name "The configuration is live-build's own")
        (assert-true (contains? config (format #f "--distribution ~a"
                                               (debian-suite)))
          #:name "The suite is the one this tree names")
        (assert-true (contains? config (format #f "--architectures ~a"
                                               (debian-architecture)))
          #:name "And the architecture the platform module targets")
        (assert-true (contains? config "--binary-images iso-hybrid")
          #:name "A hybrid ISO boots from a stick and from a disk")
        (assert-true (contains? config "non-free-firmware")
          #:name "The firmware a wireless card needs is in the archive areas")))
    (test "It Carries Debian's Own Installer"
      ;; The Debian medium is second class on purpose: the Void one installs
      ;; itself with a wizard of this tree's, and this one hands the disk to
      ;; Debian's installer and stops pretending.
      (let ((config (described (debian-config-filename))))
        (assert-true (contains? config "--debian-installer live")
          #:name "The medium boots into the installer it carries")
        (assert-true (contains? config "--initsystem systemd")
          #:name "Debian's init system is the one live-build configures for")))
    (test "The Boot Menu Installs By Default"
      ;; The medium is for putting Heks on a disk; the live session is the
      ;; second thing it can do.  live-build writes its own menus from the
      ;; templates under config/bootloaders, and these override the two facts
      ;; in them: which entry comes first and which one is the default.
      (let ((menu (described "config/bootloaders/syslinux_common/menu.cfg"))
            (live (described "config/bootloaders/syslinux_common/live.cfg.in"))
            (install (described
                      "config/bootloaders/syslinux_common/install_text.cfg"))
            (grub (described "config/bootloaders/grub-pc/grub.cfg"))
            (grub-install
             (described "config/bootloaders/grub-pc/install_start_text.cfg")))
        (assert-true (contains? menu "@OPTIONAL_INSTALLER_INCLUDE@")
          #:name "The installer's include is still live-build's placeholder")
        (assert-true (contains? (substring menu 0 (string-contains menu
                                                                   "include live.cfg"))
                                "@OPTIONAL_INSTALLER_INCLUDE@")
          #:name "And it is before the live entries")
        (assert-true (not (contains? live "menu default"))
          #:name "The live entry no longer claims the default")
        (assert-true (contains? install "menu default")
          #:name "The installer entry does instead")
        (assert-true (contains? install "Install Heks GNU/Linux")
          #:name "And says what it installs, not just that it installs")
        (assert-true (contains? grub "/boot/grub/install_start.cfg")
          #:name "GRUB sources the installer")
        (assert-true (contains? (substring grub 0
                                           (string-contains grub "@LINUX_LIVE@"))
                                "/boot/grub/install_start.cfg")
          #:name "Before the live entries")
        (assert-true (contains? grub-install "Install Heks GNU/Linux")
          #:name "And its menu entry says what it installs too")))
    (test "It Does Not Download What The Medium Does Not Use"
      ;; live-build fetches the archive's source indices and copies the binary
      ;; ones into the image by default.  Neither is what this medium is for:
      ;; the .debs it carries are installed by path, and the installed machine
      ;; runs `apt-get update' itself - which is the first line of the
      ;; quickstart - so the indices are a download and a few dozen megabytes in
      ;; an image that never reads them.
      (let ((config (described (debian-config-filename))))
        (assert-true (contains? config "--apt-source-archives false")
          #:name "The archive's source indices are not fetched")
        (assert-true (contains? config "--apt-indices false")
          #:name "And the binary ones are not copied into the medium")))))

(define (package-cases)
  (suite "The package list"
    (test "The Medium Carries What The Backend Installs"
      (let ((names (debian-medium-packages)))
        (for-each (lambda (name)
                    (assert-true (if (member name names) #t #f)
                      #:name (string-append name " is on the medium")))
                  '("labwc" "greetd" "tuigreet" "kitty" "sudo"
                    "wl-clipboard" "cliphist" "clipman" "wtype" "xdotool"
                    "mate-polkit" "pipewire" "wireplumber"
                    ;; The loader the tree's own `.envrc' needs, and the sender
                    ;; its menus, the palette picker and the agent menu call.
                    "direnv" "fyi"
                    ;; Debian splits the elevation command out of polkit, and
                    ;; mate-polkit above is only the dialog it asks through.
                    "pkexec"))
        ;; Debian 13 carries no Niri, so live-build cannot put one on the
        ;; medium: the tiling session is built by the hook below, and the
        ;; libraries the built binaries link are on this list because no package
        ;; depends on them - the list is what keeps `apt autoremove' on an
        ;; installed machine from taking a library nothing declares.
        (assert-true (not (member "niri" names))
          #:name "Niri is not on it: there is no Debian package to carry")
        (for-each (lambda (name)
                    (assert-true (if (member name names) #t #f)
                      #:name (string-append name " is on the medium")))
                  '("libdisplay-info2" "libseat1" "libxcb-cursor0"
                    "libpipewire-0.3-0t64"))))
    (test "And Is Sorted, And Names Each Package Once"
      (let ((names (debian-medium-packages)))
        (assert-equal #:expect (length names)
          #:got (length (delete-duplicates names))
          #:name "A package named twice is a package once")
        (assert-equal #:expect names
          #:got (sort names string<?)
          #:name "The list is written sorted, so a diff reads")))
    (test "The Rendered List Is The Same List"
      (assert-equal #:expect (format #f "~a\n" (string-join (debian-medium-packages) "\n"))
        #:got (described (debian-package-list-filename))
        #:name "One list, written as live-build reads it"))))

(define (payload-cases)
  (suite "The payload"
    (test "The Editor Is Built By A Hook On The Medium"
      ;; Emacs here is master, built in the chroot by the same recipe the Void
      ;; medium and an installed system run: the script travels, the hook runs it
      ;; and cleans up after it, and the two cannot drift apart because there is
      ;; one renderer for both.
      (let ((script (described (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                                       (emacs-build-script-filename))))
            (hook (described "config/hooks/normal/0500-heks-emacs.hook.chroot")))
        (assert-true (contains? script (emacs-source-url))
          #:name "The recipe on the medium fetches Emacs from the mirror on GitHub")
        (assert-true (contains? hook (emacs-build-script-filename))
          #:name "The hook runs that recipe rather than a copy of it")
        (assert-true (contains? hook " build")
          #:name "The cold path, which installs the dependencies")
        (assert-true (contains? hook " clean")
          #:name "And the clean path, so the medium carries no compiler")
        (assert-true (contains? hook "emacs --version")
          #:name "The build is not over until the editor answers")
        ;; The same two corrections the Void medium got: the hook asks the binary
        ;; by path, because a chroot's PATH is the calling shell's, and the recipe
        ;; it carries cleans nothing the medium itself declares.
        (assert-true (contains? hook (format #f "~a/bin/emacs" (emacs-prefix)))
          #:name "Asked of the binary the recipe installed, not of a PATH")
        (assert-true (not (contains? hook "command -v emacs"))
          #:name "Which is what a chroot's PATH could not answer")))
    (test "Niri And Its Satellite Are Built By A Hook On The Medium"
      ;; Debian 13 carries neither Niri nor xwayland-satellite, and the tiling
      ;; session is this tree's default: the medium builds both in the chroot
      ;; with the distribution's own Cargo, from tagged releases - v26.04 and
      ;; v0.8.3 both declare Rust 1.85, which is what trixie ships - installs
      ;; them into /usr/local, and asks the binaries by path because a chroot's
      ;; PATH is live-build's.  What the hook removes afterwards is its own
      ;; build dependencies: a medium that carried the headers it used once is a
      ;; medium with a gigabyte nobody asked for.
      (let ((hook (described "config/hooks/normal/0400-heks-niri.hook.chroot")))
        (assert-true (string-prefix? "#!" hook)
          #:name "Written as a program, which is what live-build runs")
        (assert-true (contains? hook "/usr/local/bin/niri --version")
          #:name "The build is not over until the compositor answers, by path")
        (assert-true (contains? hook "cargo install")
          #:name "Both are built from their own repositories")
        (assert-true (contains? hook "YaLTeR/niri")
          #:name "The compositor from its own repository")
        (assert-true (contains? hook "v26.04")
          #:name "At a tagged release, not whatever the branch says today")
        (assert-true (contains? hook "--locked")
          #:name "Built from the lock file the release shipped")
        (assert-true (contains? hook "xwayland-satellite")
          #:name "And the satellite its X11 clients need")
        (assert-true (not (contains? hook "rustup"))
          #:name "With the distribution's own Rust, which the pins are new enough for")
        (assert-true (contains? hook "apt-get remove")
          #:name "And the headers go, so the medium carries the programs")
        (assert-equal #:expect '()
          #:got (filter-map (lambda (name)
                              (and (member name (debian-medium-packages)) name))
                            (debian-niri-clean-packages))
          #:name "Nothing the medium itself declares is removed with them")))
    (test "The Daemon A Package Ships Is Enabled, Not Only Installed"
      ;; bluez carries bluetooth.service, and a live-build rootfs is the
      ;; installed system: a unit no hook enabled is a machine with the package,
      ;; the hardware and no `org.bluez' behind the name.  That reads as a bar
      ;; that says the machine has no Bluetooth, not as a service that is
      ;; stopped, which is why it is a case and not a footnote.
      (let ((hook (described "config/hooks/normal/0100-heks-services.hook.chroot")))
        (assert-true (contains? hook "bluetooth.service")
          #:name "The hook enables the Bluetooth daemon")
        (assert-true (contains? hook "power-profiles-daemon.service")
          #:name "And the power-profiles daemon the bar's power tile reads")
        (assert-true (contains? hook "libvirtd.service")
          #:name "And the daemon virt-manager connects to")
        ;; `libvirtd.service`'s own `Also=` brings `virtlogd.socket` with it, and
        ;; the medium names it anyway: a listener nothing enabled is the Void
        ;; bug in another init system, and a unit named here is one the hook's
        ;; `is-enabled' asks about instead of trusting an `Also=` to be there.
        (assert-true (contains? hook "virtlogd.socket")
          #:name "And the log socket libvirtd writes a guest's console to")
        ;; The unattended upgrade is a program and a unit the medium carries and
        ;; a timer the hook enables: a timer enabled over a unit that is not
        ;; there is a build that stops, which is why the two live in the same
        ;; description.
        (assert-true (contains? hook "heks-upgrade.timer")
          #:name "And the timer that upgrades the machine on its own")
        (assert-true (contains? hook "systemctl enable")
          #:name "Through systemd's own enable, so aliases and wants are its business")
        (assert-true (contains? hook "is-enabled")
          #:name "And asks whether it took, rather than assuming")
        (assert-true (contains? (described (debian-package-list-filename))
                                "bluez")
          #:name "With the package that ships the unit on the medium")
        (assert-true (string-prefix? "#!" hook)
          #:name "Written as a program, which is what live-build runs")))
    (test "The Setup Command Is On The Medium"
      ;; heks-setup is how a machine that came from this medium gets its desktop:
      ;; the stores are not in the image, and this script installs them.
      (let ((setup (described (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                                      (debian-setup-filename)))))
        (assert-true (contains? setup "guix")
          #:name "The setup script installs Guix, and renders the desktop")
        (assert-true (contains? setup "systemctl")
          #:name "And it starts the two stores the way Debian starts a service")))
    (test "The Command A Person Types Is On Their PATH"
      (let ((wrapper (described "config/includes.chroot/usr/local/bin/heks-setup")))
        (assert-true (contains? wrapper "exec ")
          #:name "The wrapper hands over to the payload")
        (assert-true (contains? wrapper (debian-setup-filename))
          #:name "And names the file it hands to")))
    (test "The Login Prompt Is The One This Tree Draws"
      ;; Debian's greetd package ships an agreety file: a text prompt that starts
      ;; a shell.  This medium carries a desktop, so it carries the prompt and the
      ;; session list too - and one fact in that file is Debian's rather than
      ;; Void's: the account greetd runs the prompt as.  The session behind it is
      ;; the tree's default now that the medium builds Niri; LabWC, which Debian
      ;; packages, stays the second row.
      (let ((config (described (format #f "config/includes.chroot~a"
                                       greetd-config-path))))
        (assert-true (contains? config (debian-greeter-user))
          #:name "The prompt runs as the account Debian's package creates")
        (assert-true (and (contains? config "tuigreet --cmd")
                       (contains? config (greeter-session)))
          #:name "And starts the tiling session the medium builds")
        (assert-true (not (contains? config "labwc"))
          #:name "Which is the tree's default, not the session Debian ships")
        (assert-true (not (contains? config "_greeter"))
          #:name "Not as Void's account, which Debian does not create"))
      (let* ((dir (format #f "config/includes.chroot~a" greeter-session-dir))
             (labwc (format #f "~a/heks-labwc.desktop" dir))
             (niri (format #f "~a/heks-niri.desktop" dir)))
        ;; Both commands go through the session wrapper, which puts the
        ;; account's own programs on the PATH and keeps the PATH it was handed;
        ;; see (heks-linux session)'s session-wrapper-script.
        (assert-true (contains? (described labwc)
                                (format #f "Exec=~a labwc"
                                        greeter-session-wrapper))
          #:name "The session list is the tree's, on a system path")
        (assert-true (contains? (described niri)
                                (format #f "Exec=~a niri"
                                        greeter-session-wrapper))
          #:name "Niri is offered, and the medium builds the binary it names")))
    (test "The Quickstart Says What To Do Next"
      (let ((quickstart (described (format #f "config/includes.chroot~a/quickstart.txt"
                                           (debian-share-dir)))))
        (assert-true (contains? quickstart "heks-setup")
          #:name "The one command that finishes the job is in it")
        (assert-true (contains? quickstart "apt")
          #:name "And the package manager of the machine it is printed on")
        ;; The medium is Debian's installer, so the page cannot walk anybody
        ;; through it - but what comes after it can be three numbered lines, and
        ;; a person who booted into a console with no desktop is exactly who
        ;; needs them.
        (assert-true (contains? quickstart "After the first boot")
          #:name "What to do after Debian's installer, in one place")
        (assert-true (contains? quickstart "heks-firstboot.service")
          #:name "And that the machine runs the setup itself on that boot")
        (assert-true (contains? quickstart "sudo heks-setup")
          #:name "The command that builds the desktop is spelled out")
        (assert-true (contains? quickstart "maak install-apps")
          #:name "And the one that installs the applications its keys open")
        (assert-true (contains? quickstart "maak install-shell-emacs")
          #:name "And the one that installs the shell and the editor")))
    (test "Nothing From The Void Medium Leaks In"
      ;; The Void payload carries a wizard that partitions a disk with xbps and a
      ;; runit service that draws it on a console.  The Debian medium has
      ;; Debian's installer and systemd, and a command that names either of the
      ;; Void ones is a command a person will try to run.
      ;;
      ;; The one script both media carry is `heks-setup', and it asks the machine
      ;; for its manager - `xbps-install' or `apt-get' - rather than
      ;; carrying the medium's answer.  So the check is that no task is *run*
      ;; against a manager this medium's machine does not have, not that the word
      ;; never appears: a script that names the manager it will find is a script
      ;; that finishes the job on whichever machine it runs.
      ;; The modules the payload's Scheme programs load are the project's own
      ;; source: every module is there, so a scan of the whole description reads
      ;; the texts of programs this medium does not run.  What the medium
      ;; *carries* is what is not a module.
      (let ((everything (string-join
                         (map cdr
                              (remove (lambda (entry)
                                        (not (eq? #f (string-contains (car entry)
                                                                      "/src/heks-linux/"))))
                                      (debian-description)))
                         "\n")))
        (assert-true (not (contains? everything "/usr/local/bin/heks-install"))
          #:name "There is no wizard of this tree's on it")
        (assert-true (not (contains? everything "maak install-xbps"))
          #:name "And nothing runs Void's package task")
        (assert-true (contains? everything "if [ \"$task\" = install-apt ]")
          #:name "Debian's index is refreshed by the half that installs its sets")
        (assert-true (not (contains? everything "/etc/sv/"))
          #:name "And nothing writes a runit service")
        ;; The one thing that does travel from the Void payload is the modules:
        ;; `heks-render' on this medium is the same launcher, and a launcher with
        ;; nothing behind it renders nothing.
        (assert-true (any (lambda (entry)
                            (string-suffix? "/src/heks-linux/render.scm"
                                            (car entry)))
                          (debian-description))
          #:name "The modules the payload's programs load are carried too")
        ;; Void's administration right is `%wheel' in a drop-in under sudoers.d,
        ;; and it is there because Void's own sudo ships that rule commented out.
        ;; Debian's file grants `%sudo' and is not commented out, and its
        ;; installer is what puts a user in that group: a copy of the Void rule
        ;; here would be a file sudo reads and finds no such group for, which is
        ;; the failure this tree's Void medium just spent a fix on.
        (assert-true (not (any (lambda (path) (contains? path "sudoers"))
                               (rendered-paths)))
          #:name "And no sudoers file of this tree's: Debian's own grants the sudo group")
        ;; What the medium does carry is the polkit rule: `sudo' is the group a
        ;; Debian administrator is in, and the rule names both distributions'
        ;; groups, so one file is right on both mediums.
        (assert-true (contains? (described
                                 (format #f "config/includes.chroot~a"
                                         (polkit-rules-path)))
                                "polkit.addRule")
          #:name "And the administrator's polkit rule, which names the sudo group")
        (assert-true (contains? (described
                                 (format #f "config/includes.chroot~a"
                                         (polkit-rules-path)))
                                "\"sudo\"")
          #:name "So a Debian administrator is not asked for the power menu")
        ;; The host firewall is the same ruleset every backend carries, and
        ;; Debian's package ships the unit that loads it disabled: the medium
        ;; holds the file and the services hook enables the unit.
        (assert-true (contains? (described
                                 (format #f "config/includes.chroot~a"
                                         (system-firewall-path)))
                                "iifname \"virbr*\"")
          #:name "And the host firewall, with the rule a guest's DHCP needs")
        (assert-true (contains?
                      (described
                       "config/hooks/normal/0100-heks-services.hook.chroot")
                      "nftables.service")
          #:name "And the unit that loads it is one the medium enables")))))

(define (live-cases)
  (suite "The live session"
    (test "The Live Account Is One The Medium Creates"
      ;; The medium's live session is a person's first look at it, and this one
      ;; answered `user (automatic login)' and `Authentication failure':
      ;; live-config's getty generator logs the default account in, and its
      ;; user-setup component is what creates that account - when the
      ;; `user-setup' package is installed.  `--apt-recommends false' is why it
      ;; was not, so the package is named on the medium itself.
      (assert-true (if (member "user-setup" (debian-medium-packages)) #t #f)
        #:name "The package live-config creates the account with is on the medium")
      (let ((config (described (debian-live-config-filename))))
        (assert-true (contains? config (format #f "LIVE_USERNAME=~s"
                                               (debian-live-user)))
          #:name "And the account's name is this tree's, not live-config's default")
        (assert-true (contains? config (format #f "LIVE_HOSTNAME=~s"
                                               (heks-linux-hostname)))
          #:name "As is the name the machine answers to while it runs from the medium"))
      (assert-true (contains? (debian-live-issue)
                              (format #f "password ~a" (debian-live-password)))
        #:name "The password live-config gives it is one the banner names"))
    (test "The Live Account Gets The Home The Medium Carries"
      ;; The desktop's files travel on the medium for the machine that keeps it,
      ;; and the live account is a machine that can start a session before any
      ;; store answers: live-config is the mechanism, so the component runs at
      ;; boot on the medium and nowhere on a disk.
      (let ((component (described (debian-live-component-path))))
        (assert-true (string-prefix? "#!" component)
          #:name "The component is written as a program live-config runs")
        (assert-true (contains? component "/usr/lib/live/config.sh")
          #:name "It is a live-config component, and uses its library")
        (assert-true (contains? component (image-home-dir))
          #:name "It copies the home the build rendered")
        (assert-true (contains? component "tar -C")
          #:name "With tar, which keeps a file the account already has")
        (assert-true (contains? component "chown -R")
          #:name "And hands it to the live account, which owns its home")
        (assert-true (contains? component "issue-live")
          #:name "It is also what puts the live banner in front of a console"))
      (assert-true (contains? (described (debian-live-issue-path)) (debian-live-user))
        #:name "And that banner is rendered on the medium as a file of its own"))
    (test "The System Says It Is Heks, Built On Debian"
      ;; The Void image says what it is in /etc/os-release and so does this one:
      ;; a system summary, a login box and every tool that asks what it is running
      ;; on read that file, and two media that answer differently are two systems
      ;; to whoever holds one of each.  What changes is only what it is built on.
      (let ((release (described "config/includes.chroot/etc/os-release")))
        (assert-true (contains? release "NAME=\"Heks GNU/Linux\"")
          #:name "The name a person reads is the tree's")
        (assert-true (contains? release "ID=heks")
          #:name "The identifier is the tree's")
        (assert-true (contains? release "ID_LIKE=debian")
          #:name "And what it is built on is Debian, not Void")))
    (test "The Live Medium Logs Its Account In, And A Disk Does Not"
      ;; Debian's installer copies this rootfs to the disk, so the prompt an
      ;; installed machine keeps must not name an account to log in by itself.
      ;; The live medium's copy is written at boot by the component that runs
      ;; only there: no password is typed on a medium whose password the banner
      ;; prints anyway.
      (let ((installed (described (format #f "config/includes.chroot~a"
                                          greetd-config-path)))
            (live (described (debian-live-greetd-config-path)))
            (component (described (debian-live-component-path))))
        (assert-true (not (contains? installed "[initial_session]"))
          #:name "The prompt an installed machine boots to is a prompt")
        (assert-true (contains? live "[initial_session]")
          #:name "The live medium's own file starts a session before the prompt")
        (assert-true (contains? live (format #f "user = \"~a\""
                                             (debian-live-user)))
          #:name "As the account the medium creates")
        (assert-true (contains? live (debian-greeter-user))
          #:name "With the prompt Debian's greetd package runs")
        (assert-true (contains? component
                                (format #f "~a/~a" (debian-share-dir)
                                        (debian-live-greetd-config-filename)))
          #:name "And the component writes it where greetd reads it, at boot")))
    (test "The Login Prompt Starts The Session The List Offers"
      ;; The tree's session wrapper is what puts the account's own programs on the
      ;; PATH and gives the session a bus when no user manager has one; both rows
      ;; of tuigreet's list run it, and Void's default session does too.  A prompt
      ;; whose Enter key ran the bare compositor would be a different session
      ;; from the first row of its own list.
      (assert-true (contains? (described (format #f "config/includes.chroot~a"
                                                 greetd-config-path))
                              (greeter-session))
        #:name "The session behind the prompt is the wrapper's"))
    (test "The Console Greetd Takes Has One Owner"
      ;; Debian's systemd enables getty@tty1 and Debian's greetd opens the same
      ;; console, so two programs write to one screen: what a person saw was a
      ;; getty's login line where the prompt should have been.  Void stops its
      ;; getty for the console greetd takes; this medium masks Debian's.
      (assert-true (if (member (debian-greetd-getty) (debian-masked-units)) #t #f)
        #:name "The getty on greetd's console is masked")
      (let ((dir (format #f "/tmp/heks-image-debian-mask-spec-~a" (getpid))))
        (system* "rm" "-rf" dir)
        (install-debian-image-config #:dir dir)
        (assert-true (equal? "/dev/null"
                             (false-if-exception
                              (readlink (format #f "~a/config/includes.chroot~a/~a"
                                                dir
                                                "/etc/systemd/system"
                                                (debian-greetd-getty)))))
          #:name "By a link to /dev/null, which is what a mask is")
        (assert-true (contains? (described (format #f "config/includes.chroot~a"
                                                   greetd-config-path))
                                (format #f "vt = ~a" (greeter-vt)))
          #:name "And the prompt draws on the console that is now its own")))))

(define (firstboot-cases)
  (suite "The installed machine finishes itself"
    (test "The First Boot Runs The Setup, Once, For The Account Debian Made"
      ;; Debian's installer writes a disk and asks the account its name; the
      ;; desktop is what `heks-setup` renders for that account.  Void's install
      ;; finishes itself, and so does a machine installed from this medium: a
      ;; oneshot unit, once, and only off the medium - the live system is the
      ;; same rootfs and boots with `boot=live`.
      (let ((unit (described (debian-firstboot-unit-path)))
            (program (described (debian-firstboot-program-path))))
        (assert-true (contains? unit "ConditionPathExists=!/var/lib/heks/firstboot-done")
          #:name "The unit asks whether this machine has finished itself")
        (assert-true (contains? unit "ConditionKernelCommandLine=!boot=live")
          #:name "And never runs on the medium it was installed from")
        (assert-true (contains? unit "After=network-online.target")
          #:name "It runs when the network is there, because the stores come over it")
        (assert-true (contains? unit (format #f "ExecStart=~a"
                                             (debian-firstboot-program-on-medium)))
          #:name "And it runs the program the medium carries")
        (assert-true (string-prefix? "#!" program)
          #:name "Which is a program")
        (assert-true (contains? program "getent passwd")
          #:name "It finds the account the installer created")
        (assert-true (contains? program "heks-setup")
          #:name "And hands it to the setup")
        (assert-true (contains? program "firstboot-done")
          #:name "Leaving the marker that says this machine is finished")
        ;; The ids a rootless container maps: Debian's installer chose the
        ;; account's name, so the range is written here, for that account,
        ;; before the setup that installs podman runs.
        (assert-true (contains? program "subuid")
          #:name "It writes the subordinate user ids for the account it found")
        (assert-true (contains? program "subgid")
          #:name "And the group ids, in the same range")
        (assert-true (contains? program
                                (string-trim-right
                                 (containers-subordinate-ids "$account")))
          #:name "Which are the ones the registry hands out first")))
    (test "The Hook Enables It, And The Setup Marks It Done"
      (assert-true (if (member (debian-firstboot-unit-name) debian-enabled-services)
                     #t
                     #f)
        #:name "The services hook enables the unit")
      (assert-true (contains? (described
                               (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                                       (debian-setup-filename)))
                              "/var/lib/heks/firstboot-done")
        #:name "A setup somebody ran by hand is the same answer, so it marks it too"))))

(define (tree-source)
  "Return the checkout's @file{src} directory, as an absolute path.

A launcher finds its program in the description it ships in, so a case that runs
one has to build that half: the machine's copy of the description gets a symlink
to the tree the case itself is reading.
"
  (let ((directory (source-tree "heks-linux/image")))
    (if (string-prefix? "/" directory)
      directory
      (format #f "~a/~a" (getcwd) directory))))

(define (described-machine name script)
  "Return a machine running @var{script} as the description renders it.

The program travels at @file{config/includes.chroot/usr/local/lib/heks-linux/src}
- the path the medium's own payload has - so the launcher is run on a machine
whose description carries the modules, which is the machine it is written for.
The answer is @code{(machine . launcher-path)}.
"
  (let* ((machine (test-machine name))
         (payload (format #f "~a/config/includes.chroot/usr/local/lib/heks-linux"
                          (machine-bin machine))))
    (make-directories payload)
    (symlink (tree-source) (format #f "~a/src" payload))
    (cons machine (render-script! machine script (described script)))))

(define (build-cases)
  (suite "The build script is a program"
    (test "The Launcher Names The Program It Ships With"
      ;; The file a person runs is the launcher and nothing else: what the build
      ;; does is (heks-linux image debian-build)'s, and a launcher that named a
      ;; module the description does not carry would be a build that stops in its
      ;; first second.
      (let ((script (described (debian-build-filename))))
        (assert-true (string-prefix? "#!" script)
          #:name "Written as a program, which is what live-build is run from")
        (assert-true (contains? script "heks-linux image debian-build")
          #:name "And it names the module the build lives in")
        (assert-true (contains? script
                                "config/includes.chroot/usr/local/lib/heks-linux/src")
          #:name "At the path the description carries the modules at")
        (assert-true (contains? (debian-build-script) "HEKS_GUILE")
          #:name "With a way to say which interpreter to use")))
    (test "It Builds, Names The Artefact, And Writes Its Checksum"
      (let* ((described (described-machine "debian-build" (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (code (cdr described))
             (run (machine-run machine code '()
                               #:stubs `(("findmnt" "echo rw,relatime")
                                         ("lb" "echo live-build ran
touch live-image-amd64.hybrid.iso")
                                         ("rm" "exit 0")
                                         ("chown" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The build finishes")
        (assert-equal #:expect
          (list (list "findmnt" "--list" "--noheadings" "--output" "TARGET")
                (list "rm" "-f" (format #f "~a/.build/config" dir))
                (list "rm" "-f" (format #f "~a/.build/binary_iso" dir))
                (list "findmnt" "-no" "OPTIONS" "-T" dir)
                (list "lb" "build")
                (list "chown" "-R" "1000:1000"
                      (format #f "~a/auto" dir) (format #f "~a/config" dir)))
          #:got (machine-calls machine)
          #:name
          "What a dead build left, the stamps, the mount check, live-build, the hand-back")
        (assert-true (contains?
                      (call-with-input-file (format #f "~a/build.log" dir)
                                            get-string-all)
                      "live-build ran")
          #:name "live-build's output is kept in the log beside the artefact")
        (assert-true (file-exists? (format #f "~a/~a" dir (debian-image-name)))
          #:name "The ISO is named after this tree, not after live-build's default")
        (assert-true (file-exists? (format #f "~a/~a.sha256" dir (debian-image-name)))
          #:name "With its checksum beside it")
        (assert-true (contains? (call-with-input-file
                                 (format #f "~a/~a.sha256" dir (debian-image-name))
                                 get-string-all)
                                (debian-image-name))
          #:name "Which names the artefact's own file, so the two verify together")
        (assert-true (contains? (cdr run)
                                (format #f "~a/~a" dir (debian-image-name)))
          #:name "And the build says where the medium is")))
    (test "A Nodev Build Directory Is Bound With Dev"
      ;; live-build debootstraps a chroot inside the description and does not
      ;; bind the host's /dev into it: its /dev/null is a device node under the
      ;; build directory.  On a nodev mount - this tree's /home - every postinst
      ;; that opens /dev/null gets EACCES and dpkg stops before one package is
      ;; configured.  The bind has flags of its own, so dev is cleared on the
      ;; bind and the parent mount is left alone.
      (let* ((described (described-machine "debian-nodev" (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (run (machine-run machine (cdr described) '()
                               #:stubs '(("findmnt" "echo rw,nosuid,nodev")
                                         ("mount" "exit 0")
                                         ("umount" "exit 0")
                                         ("lb" "touch live-image-amd64.hybrid.iso")
                                         ("rm" "exit 0")
                                         ("chown" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
             (calls (machine-calls machine)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The build finishes")
        (assert-true (not (eq? #f (member (list "mount" "--bind" dir dir) calls)))
          #:name "The directory is bound on itself")
        (assert-true (not (eq? #f (member (list "mount" "-o" "remount,bind,dev"
                                                dir dir)
                                          calls)))
          #:name "And that bind is remounted with dev")
        (assert-true (not (eq? #f (member (list "umount" dir) calls)))
          #:name "And unmounted again when the build ends")))
    (test "A Nodev Build That Stops Still Unmounts Its Bind"
      (let* ((described (described-machine "debian-nodev-stop"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (run (machine-run machine (cdr described) '()
                               #:stubs '(("findmnt" "echo rw,nodev")
                                         ("mount" "exit 0")
                                         ("umount" "exit 0")
                                         ("lb" "exit 0")
                                         ("rm" "exit 0")
                                         ("chown" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A build that left no ISO stops")
        (assert-true (not (eq? #f (member (list "umount" dir)
                                          (machine-calls machine))))
          #:name "And the bind is unmounted before it does")))
    (test "A Lock Left By A Killed Build Is Dropped Before The Build"
      ;; live-build takes `.lock' in the build directory for every stage that
      ;; mounts or unmounts something and removes it from an exit trap.  A build
      ;; that was killed - a container stopped, a machine that went down - leaves
      ;; the file, and the next build stops at `lb chroot_devpts install' with
      ;; "already locked" before it has done anything.  It is the one piece of
      ;; live-build's state nothing in this tree was dropping.
      (let* ((described (described-machine "debian-stale-lock"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (lock (format #f "~a/.lock" dir)))
        (call-with-output-file lock (lambda (port) (display "" port)))
        (let* ((run (machine-run machine (cdr described) '()
                                 #:stubs '(("findmnt" "echo rw,relatime")
                                           ("lb" "touch live-image-amd64.hybrid.iso")
                                           ("rm" "exit 0")
                                           ("chown" "exit 0"))
                                 #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
               (calls (machine-calls machine))
               (drop-at (list-index (lambda (call)
                                      (equal? call (list "rm" "-f" lock)))
                                    calls))
               (build-at (list-index (lambda (call)
                                       (equal? call (list "lb" "build")))
                                     calls)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (and drop-at build-at (< drop-at build-at))
            #:name "The lock is dropped before live-build is asked to build")
          (assert-true (contains? (cdr run) "lock")
            #:name "And the build says that a lock was there"))))
    (test "An Interrupted dpkg In The Chroot Is Configured Before The Build"
      ;; dpkg writes what it is about to do into `var/lib/dpkg/updates' and
      ;; removes the entries it applied.  A build killed while the chroot's
      ;; apt-get was installing leaves them, and every dpkg run in that chroot
      ;; afterwards - live-build's own `lb chroot_archives install' first -
      ;; answers "dpkg was interrupted, you must manually run 'dpkg --configure
      ;; -a'": the next build stops in the chroot stage before one package is
      ;; installed, and says nothing about the chroot being the reason.
      (let* ((described (described-machine "debian-dpkg-journal"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (updates (format #f "~a/chroot/var/lib/dpkg/updates" dir))
             ;; `chroot' names the tree the journal is in as well as the program
             ;; that repairs it, and this case's description is the machine's own
             ;; stub directory: the program stands on a PATH of its own, one
             ;; directory before it.
             (programs (test-machine "debian-dpkg-journal-programs")))
        (make-directories updates)
        (call-with-output-file (format #f "~a/0000" updates)
                               (lambda (port) (display "Package: dash\n" port)))
        (stub! programs "chroot" "exit 0")
        (let* ((run (machine-run machine (cdr described) '()
                                 #:stubs '(("findmnt" "echo rw,relatime")
                                           ("lb" "touch live-image-amd64.hybrid.iso")
                                           ("rm" "exit 0")
                                           ("chown" "exit 0"))
                                 #:env (list "SUDO_UID=1000" "SUDO_GID=1000"
                                             (format #f "PATH=~a:~a:~a"
                                                     (machine-bin programs)
                                                     (machine-bin machine)
                                                     (or (getenv "PATH") "")))))
               (calls (machine-calls machine))
               (repair-at (list-index (lambda (call)
                                        (equal? call
                                                (list "chroot" (format #f "~a/chroot" dir)
                                                      "dpkg" "--configure" "-a")))
                                      calls))
               (build-at (list-index (lambda (call)
                                       (equal? call (list "lb" "build")))
                                     calls)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (and repair-at build-at (< repair-at build-at))
            #:name "The chroot's dpkg is configured before live-build is asked to build")
          (assert-true (contains? (cdr run) "dpkg was interrupted")
            #:name "And the build says that the chroot's dpkg was interrupted"))))
    (test "The Mounts A Killed Build Left Under The Description Come Off First"
      ;; A build killed while live-build had its chroot's `proc', `sys' and
      ;; `dev/pts' mounted leaves them under the description: `lb clean --all'
      ;; runs `rm -rf chroot' through them, and `chroot_devpts' mounts devpts
      ;; over a devpts that is still there.  They come off deepest first, and the
      ;; description's own directory is not among them - in the container that
      ;; directory is the description mounted in.
      (let* ((described (described-machine "debian-left-mounts"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (chroot (format #f "~a/chroot" dir))
             (pts (format #f "~a/dev/pts" chroot))
             (proc (format #f "~a/proc" chroot))
             (run (machine-run
                   machine (cdr described) '()
                   #:stubs
                   `(("findmnt"
                      ,(format #f "case \"$*\" in
                                     *--output*) printf '%s\\n' '~a' '~a' '~a' '~a' '/proc' ;;
                                     *) echo rw,relatime ;;
                                   esac"
                               pts proc chroot dir))
                     ("mountpoint" "exit 1")
                     ("umount" "exit 0")
                     ("lb" "touch live-image-amd64.hybrid.iso")
                     ("rm" "exit 0")
                     ("chown" "exit 0"))
                   #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
             (calls (machine-calls machine))
             (pts-at (list-index (lambda (call)
                                   (equal? call (list "umount" "-R" "-f" pts)))
                                 calls))
             (proc-at (list-index (lambda (call)
                                    (equal? call (list "umount" "-R" "-f" proc)))
                                  calls))
             (build-at (list-index (lambda (call)
                                     (equal? call (list "lb" "build")))
                                   calls)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The build finishes")
        (assert-true (and pts-at proc-at (< pts-at proc-at))
          #:name "The deepest mount comes off before the one it is under")
        (assert-true (and proc-at (< proc-at build-at))
          #:name "And live-build is asked to build only after them")
        (assert-true (not (any (lambda (call)
                                 (and (equal? (car call) "umount")
                                   (member dir call)))
                               calls))
          #:name "And the description's own directory is not unmounted")))
    (test "A Mount Left Under The Bind Does Not Keep It Mounted"
      ;; `lb build' that stops before its clean-exit handler leaves the chroot's
      ;; mounts behind, and a plain `umount' of the description then answers
      ;; "target is busy": a bind cannot come off while a mount is stacked on the
      ;; directory it binds.  The mount under it is detached first, so the bind
      ;; does not outlive the build that made it.
      (let* ((described (described-machine "debian-busy-bind"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (chroot (format #f "~a/chroot" dir))
             (proc (format #f "~a/proc" chroot))
             (run (machine-run
                   machine (cdr described) '()
                   #:stubs
                   `(("findmnt"
                      ,(format #f "case \"$*\" in
                                     *--output*) printf '%s\\n' '~a' '~a' ;;
                                     *) echo rw,nosuid,nodev ;;
                                   esac"
                               proc dir))
                     ("mount" "exit 0")
                     ("mountpoint" "exit 1")
                     ("umount" "exit 0")
                     ("lb" "exit 0")
                     ("rm" "exit 0")
                     ("chown" "exit 0"))
                   #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
             (calls (machine-calls machine))
             (proc-at (list-index (lambda (call)
                                    (equal? call (list "umount" "-R" "-f" proc)))
                                  calls))
             (bind-at (list-index (lambda (call)
                                    (equal? call (list "umount" dir)))
                                  calls)))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A build that left no ISO stops")
        (assert-true (and proc-at bind-at (< proc-at bind-at))
          #:name "The mount under the bind is detached before the bind is unmounted")))
    (test "A Bind A Process Still Holds Is Detached Lazily, And Not Named"
      ;; The kernel answers "target is busy" to a bind mount a process still has
      ;; open, and a bind cannot be forced: `umount -l' takes it out of the way at
      ;; once.  A `mountpoint' that still answers yes to the description is not a
      ;; mount left behind: in the container that directory is the description
      ;; mounted in, which the build runs inside.  Only a bind of this module's own
      ;; is named.
      (let* ((described (described-machine "debian-busy-detach"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (run (machine-run machine (cdr described) '()
                               #:stubs '(("findmnt" "echo rw,nosuid,nodev")
                                         ("mount" "exit 0")
                                         ("mountpoint" "exit 0")
                                         ("umount" "exit 1")
                                         ("lb" "exit 0")
                                         ("rm" "exit 0")
                                         ("chown" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
             (calls (machine-calls machine)))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A build that left no ISO stops")
        (assert-true (not (eq? #f (member (list "umount" "-l" dir) calls)))
          #:name "The bind is detached lazily when umount says it is busy")
        (assert-true (not (contains? (cdr run) "still there"))
          #:name "And the mount the container runs in is not named as a bind left")))
    (test "A Dev Bind Of This Build's Own That Outlived It Is Named"
      ;; The one bind this module makes has dev where the mount above it is nodev,
      ;; because the description is on this tree's nodev /home.  A directory like
      ;; that still mounted after the unmount is a bind somebody has to look at,
      ;; and it is named with the command that takes it off.
      (let* ((described (described-machine "debian-self-bind-left"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (run (machine-run
                   machine (cdr described) '()
                   #:stubs
                   `(("findmnt"
                      ,(format #f "case \"$*\" in
                                     *\"-T ~a\") if [ -e \"$HEKS_SPEC_LOG.mounted\" ]
                                                   then echo rw,dev
                                                   else echo rw,nodev
                                                   fi ;;
                                     *--output*) echo '' ;;
                                     *) echo rw,nodev ;;
                                   esac"
                               dir))
                     ("mount" "touch \"$HEKS_SPEC_LOG.mounted\"")
                     ("mountpoint" "exit 0")
                     ("umount" "exit 1")
                     ("lb" "exit 0")
                     ("rm" "exit 0")
                     ("chown" "exit 0"))
                   #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A build that left no ISO stops")
        (assert-true (contains? (cdr run)
                                (format #f "the dev bind mount is still there: umount ~a"
                                        dir))
          #:name "And the bind that outlived it is named with its unmount")))
    (test "A Stamp With An ISO Beside It Is Trusted"
      ;; The stamp is dropped for one reason: the ISO left the directory and
      ;; live-build's `binary_iso' stamp did not, so a build that trusted it would
      ;; skip xorriso and finish with nothing to name.  An ISO that is still there
      ;; is a stage that did what it says, and a build that threw the stamp away
      ;; anyway would run the binary stage - minutes - for nothing.
      (let* ((described (described-machine "debian-stamped" (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine)))
        (call-with-output-file (format #f "~a/live-image-amd64.hybrid.iso" dir)
                               (lambda (port) (display "a medium" port)))
        (let ((run (machine-run machine (cdr described) '()
                                #:stubs '(("findmnt" "echo rw,relatime")
                                          ("lb" "exit 0")
                                          ("rm" "exit 0")
                                          ("chown" "exit 0"))
                                #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (not (any (lambda (call)
                                   (equal? call
                                           (list "rm" "-f"
                                                 (format #f "~a/.build/binary_iso" dir))))
                                 (machine-calls machine)))
            #:name "And the stamp the build already had is left alone"))))
    (test "A Description Without Live-build's Config Is Cleared, Cache Kept"
      ;; A render that replaced the whole config tree before the renderer kept
      ;; live-build's own files left stage stamps and a chroot with no
      ;; config/common: lb build would skip lb config and use the defaults -
      ;; testing, not trixie - and reuse what the wrong suite touched.
      (let* ((described (described-machine "debian-stale" (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine)))
        (system* "mkdir" "-p" (format #f "~a/.build" dir))
        (call-with-output-file (format #f "~a/.build/config" dir)
                               (lambda (port) (display "" port)))
        (let* ((run (machine-run machine (cdr described) '()
                                 #:stubs '(("findmnt" "echo rw,relatime")
                                           ("lb" "case \"$1\" in
                                                  clean) exit 0;;
                                                  build) touch live-image-amd64.hybrid.iso;;
                                                  esac")
                                           ("rm" "exit 0")
                                           ("chown" "exit 0"))
                                 #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
               (calls (machine-calls machine))
               (clean-at (list-index (lambda (call)
                                       (equal? call (list "lb" "clean" "--all")))
                                     calls))
               (build-at (list-index (lambda (call)
                                       (equal? call (list "lb" "build")))
                                     calls)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (and clean-at build-at (< clean-at build-at))
            #:name "The stale stages are cleared keeping the cache, before the build"))))
    (test "A Configured Description Keeps Its Stage Stamps"
      (let* ((described (described-machine "debian-configured"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine)))
        (system* "mkdir" "-p" (format #f "~a/.build" dir)
                 (format #f "~a/config" dir))
        (call-with-output-file (format #f "~a/.build/config" dir)
                               (lambda (port) (display "" port)))
        (call-with-output-file (format #f "~a/config/common" dir)
                               (lambda (port) (display "# options" port)))
        (let* ((run (machine-run machine (cdr described) '()
                                 #:stubs '(("findmnt" "echo rw,relatime")
                                           ("lb" "touch live-image-amd64.hybrid.iso")
                                           ("rm" "exit 0")
                                           ("chown" "exit 0"))
                                 #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
               (calls (machine-calls machine)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (not (any (lambda (call)
                                   (equal? call (list "lb" "clean" "--all")))
                                 calls))
            #:name "And live-build's stages are kept for the quick next build"))))
    (test "The Old Medium Tree Goes When The Installer Stage Runs Again"
      ;; `installer_debian-installer' makes `binary/dists/stable' (and `testing'
      ;; and `unstable') symlinks to the suite's own directory, and
      ;; `binary/debian' a symlink to `binary'.  `ln -s' refuses when they are
      ;; there, and they are there after any build that reached the binary
      ;; stage - so a build whose installer stage has to run again (the
      ;; description changed, or the last one died in it) stopped on
      ;; `ln: failed to create symbolic link ... File exists' before it had
      ;; assembled anything.  The tree that stage writes into goes with the
      ;; stamp.
      (let* ((described (described-machine "debian-stale-binary"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (tree (format #f "~a/binary" dir)))
        (system* "mkdir" "-p" (format #f "~a/dists/trixie" tree))
        (symlink "trixie" (format #f "~a/dists/testing" tree))
        (symlink "." (format #f "~a/debian" tree))
        (let* ((run (machine-run machine (cdr described) '()
                                 #:stubs '(("findmnt" "echo rw,relatime")
                                           ("lb" "touch live-image-amd64.hybrid.iso")
                                           ("rm" "echo past-the-stub")
                                           ("chown" "exit 0"))
                                 #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
               (calls (machine-calls machine))
               (drop-at (list-index (lambda (call)
                                      (equal? call (list "rm" "-rf" tree)))
                                    calls))
               (build-at (list-index (lambda (call)
                                       (equal? call (list "lb" "build")))
                                     calls)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (and drop-at build-at (< drop-at build-at))
            #:name "The old binary tree is dropped before live-build runs")
          (assert-true (contains? (cdr run) "medium tree")
            #:name "And the build says it dropped it"))))
    (test "A Medium Tree Whose Installer Stage Ran Is Kept"
      ;; The other half: with the installer stage stamped the tree is this
      ;; build's own, and dropping it would throw away the squashfs and the
      ;; images for a rebuild that only has to run xorriso.
      (let* ((described (described-machine "debian-kept-binary"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (tree (format #f "~a/binary" dir)))
        (system* "mkdir" "-p" (format #f "~a/.build" dir) tree)
        (call-with-output-file (format #f "~a/.build/installer_debian-installer"
                                       dir)
                               (lambda (port) (display "" port)))
        (call-with-output-file (format #f "~a/live-image-amd64.hybrid.iso" dir)
                               (lambda (port) (display "a medium" port)))
        (let* ((run (machine-run machine (cdr described) '()
                                 #:stubs '(("findmnt" "echo rw,relatime")
                                           ("lb" "exit 0")
                                           ("rm" "exit 0")
                                           ("chown" "exit 0"))
                                 #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
               (calls (machine-calls machine)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (not (any (lambda (call)
                                   (equal? call (list "rm" "-rf" tree)))
                                 calls))
            #:name "The tree the last build left is not dropped"))))
    (test "A Build That live-build Fails In Stops, And Says So"
      ;; The tee that keeps the build's output in a file must not swallow
      ;; live-build's status: a shell's pipeline answers the status of its last
      ;; program, and `tee' exits zero whatever it was handed - so a stage that
      ;; failed came back as a build that "finished without an ISO", a different
      ;; failure with a different answer.
      (let* ((described (described-machine "debian-lb-fails"
                                           (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (run (machine-run machine (cdr described) '()
                               #:stubs '(("findmnt" "echo rw,relatime")
                                         ("lb" "echo 'E: a stage failed'
exit 1")
                                         ("rm" "exit 0")
                                         ("chown" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "The build fails")
        (assert-true (contains? (cdr run) "live-build stopped")
          #:name "And says that live-build stopped")
        (assert-true (not (contains? (cdr run) "finished without an ISO"))
          #:name "Not that it finished without an ISO")
        (assert-true (contains? (call-with-input-file
                                 (format #f "~a/build.log" dir) get-string-all)
                                "a stage failed")
          #:name "And what live-build said is still in the log")))
    (test "A Build That Left No ISO Stops, And Says Where The Reason Is"
      ;; live-build can finish having written no ISO - a stage it believed was
      ;; done, a mirror that hung up, a disk that filled - and a build that ends
      ;; zero without an artefact is the failure this case is about.
      (let* ((described (described-machine "debian-no-iso" (debian-build-filename)))
             (machine (car described))
             (run (machine-run machine (cdr described) '()
                               #:stubs '(("findmnt" "echo rw,relatime")
                                         ("lb" "exit 0")
                                         ("rm" "exit 0")
                                         ("chown" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-true (contains? (cdr run) "without an ISO")
          #:name "And says the build finished without one")
        (assert-true (contains? (cdr run) "build.log")
          #:name "And names the log that says why")
        (assert-true (not (eq? #f (member "chown" (map car (machine-calls machine)))))
          #:name "And the renderer's trees are handed back before it stops")))
    (test "A Machine Without live-build Is Refused, And Told What Carries It"
      (let* ((described (described-machine "debian-no-lb" (debian-build-filename)))
             (machine (car described))
             (run (machine-run machine (cdr described) '()
                               #:without '("lb")
                               #:stubs '(("rm" "exit 0")))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-true (contains? (cdr run) "sudo apt-get install live-build")
          #:name "With the command that installs it on the machine it runs on")))
    (test "It Builds On A Machine That Is Not Debian"
      ;; live-build is Debian's tool and a machine that is not Debian carries no
      ;; lb.  The same rendered description is what a container runs, so the
      ;; medium is built from any system that has podman - which this desktop
      ;; already carries - rather than only from Debian.
      (let* ((described (described-machine "debian-container"
                                           (debian-container-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (run (machine-run machine (cdr described) '()
                               #:stubs '(("podman" "exit 0"))
                               #:env '("SUDO_UID=1000" "SUDO_GID=1000")))
             (call (car (machine-calls machine))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The container build finishes")
        (assert-equal #:expect
          (list "podman" "run" "--rm" "--privileged" "--security-opt"
                "label=disable" "-e" "SUDO_UID=1000" "-e" "SUDO_GID=1000"
                "-v" (format #f "~a:~a" dir dir) "-w" dir
                (debian-container-image) "sh" "-c")
          #:got (take call 17)
          #:name "podman runs Debian privileged, in the description, on the same build")
        (assert-true (contains? (list-ref call 17) "apt-get install")
          #:name "live-build is installed in the container, not on the host")
        (assert-true (contains? (list-ref call 17) "guile-3.0")
          #:name "With the interpreter the build is a program of")
        (assert-equal #:expect (format #f "~a/~a" dir (debian-build-filename))
          #:got (last call)
          #:name "And the same build script runs inside it")))
    (test "docker Is The Second Engine, And Neither Is A Sentence"
      (let* ((described (described-machine "debian-docker"
                                           (debian-container-build-filename)))
             (machine (car described))
             (run (machine-run machine (cdr described) '()
                               #:without '("podman")
                               #:stubs '(("docker" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "A machine with docker builds")
        (assert-equal #:expect "docker"
          #:got (car (car (machine-calls machine)))
          #:name "By running docker"))
      (let* ((described (described-machine "debian-no-engine"
                                           (debian-container-build-filename)))
             (machine (car described))
             (run (machine-run machine (cdr described) '()
                               #:without '("podman" "docker"))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A machine with neither fails")
        (assert-true (contains? (cdr run) "neither podman nor docker")
          #:name "And says what the two engines are for")))))

(define (stage-cases)
  (suite "A description that changed is not a cached stage"
    (test "A Render That Changed The Description Drops The Cached Stages"
      ;; live-build remembers every stage with a stamp, and a build that finds
      ;; `.build/chroot_install-packages.install' there skips the package install
      ;; even when the render has just written a new package list.  A medium
      ;; built that way is the last release's rootfs in a new file - the medium
      ;; whose banner named a version its packages did not come from.  A stamp
      ;; this tree did not build from the description it just rendered goes.
      (let* ((described (described-machine "debian-changed" (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (stamp (lambda (name) (format #f "~a/.build/~a" dir name))))
        (system* "mkdir" "-p" (format #f "~a/config/includes.chroot/etc" dir)
                 (format #f "~a/.build" dir))
        (call-with-output-file (format #f "~a/config/includes.chroot/etc/issue" dir)
                               (lambda (port) (display "a banner" port)))
        (for-each (lambda (name)
                    (call-with-output-file (stamp name) (lambda (port) #t)))
                  '("bootstrap" "config" "chroot_hooks" "installer_preseed"
                    "chroot_install-packages.install"))
        (let ((run (machine-run machine (cdr described) '()
                                #:stubs '(("findmnt" "echo rw,relatime")
                                          ("lb" "touch live-image-amd64.hybrid.iso")
                                          ("chown" "exit 0"))
                                #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (not (file-exists? (stamp "chroot_hooks")))
            #:name "The chroot stage live-build would have skipped is dropped")
          (assert-true (not (file-exists? (stamp "chroot_install-packages.install")))
            #:name "And the package install the new list would not have run")
          (assert-true (not (file-exists? (stamp "installer_preseed")))
            #:name "And the installer's")
          (assert-true (file-exists? (stamp "bootstrap"))
            #:name "The bootstrap the chroot is built on stays")
          (assert-true (contains? (cdr run) "the description changed")
            #:name "And the build says why it is building again"))))
    (test "A Description That Did Not Change Keeps Its Stages"
      ;; The other half of the same question: a build that renders nothing new
      ;; has nothing to install and a stage it can trust, and dropping it anyway
      ;; would compile GNU Emacs from master for a medium that is already right.
      (let* ((described (described-machine "debian-same" (debian-build-filename)))
             (machine (car described))
             (dir (machine-bin machine))
             (args (cdr described))
             (stubs '(("findmnt" "echo rw,relatime")
                      ("lb" "touch live-image-amd64.hybrid.iso")
                      ("chown" "exit 0")))
             (stamps '("chroot_hooks" "chroot_install-packages.install")))
        (system* "mkdir" "-p" (format #f "~a/config/includes.chroot/etc" dir)
                 (format #f "~a/.build" dir))
        (call-with-output-file (format #f "~a/config/includes.chroot/etc/issue" dir)
                               (lambda (port) (display "a banner" port)))
        (machine-run machine args '() #:stubs stubs
                     #:env '("SUDO_UID=1000" "SUDO_GID=1000"))
        (for-each (lambda (name)
                    (call-with-output-file (format #f "~a/.build/~a" dir name)
                                           (lambda (port) #t)))
                  stamps)
        (let ((run (machine-run machine args '() #:stubs stubs
                                #:env '("SUDO_UID=1000" "SUDO_GID=1000"))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes")
          (assert-true (every (lambda (name)
                                (file-exists? (format #f "~a/.build/~a" dir name)))
                              stamps)
            #:name "And the stages the last build made are still there")
          (assert-true (not (contains? (cdr run) "the description changed"))
            #:name "With nothing said about building again"))))
    (test "A Reused Chroot Does Not Build The Editor Twice"
      ;; A chroot a build kept already carries the editor the last build put in
      ;; it, and the recipe is an hour of compilation.  The hook asks the binary
      ;; before it reaches for the source.
      (let ((hook (described "config/hooks/normal/0500-heks-emacs.hook.chroot")))
        (assert-true (contains? hook (format #f "~a/bin/emacs --version"
                                             (emacs-prefix)))
          #:name "It asks the editor the last build installed")
        (assert-true (contains? hook "nothing to build")
          #:name "And says it is leaving the build alone")
        (assert-true (contains? hook " build")
          #:name "The cold path is still there for a chroot without one")))))

(define (render-cases)
  (suite "The description is written, not described"
    (test "Every File Is Written Under The Build Directory"
      (let ((dir (format #f "/tmp/heks-image-debian-spec-~a" (getpid))))
        (system* "rm" "-rf" dir)
        (install-debian-image-config #:dir dir)
        (for-each (lambda (path)
                    (assert-true (file-exists? (format #f "~a/~a" dir path))
                      #:name (string-append path " is written")))
                  (rendered-paths))
        (for-each (lambda (script)
                    (assert-true (access? (format #f "~a/~a" dir script)
                                          X_OK)
                      #:name (string-append script " is executable")))
                  (list (debian-config-filename) (debian-build-filename)
                        (debian-container-build-filename)))
        ;; A file the medium's own files name as a command has to be one.
        ;; The session entries' Exec line names /usr/local/bin/heks-session, and
        ;; the quickstart's three commands name heks-setup: live-build copies the
        ;; description as it stands, so a 0644 file is "Permission denied" at the
        ;; login prompt and at the first `sudo heks-setup', with the file right
        ;; there - the same machine the Void medium's sudoers bug made, one command
        ;; later.
        (for-each (lambda (program)
                    (assert-true (access? (format #f "~a/~a" dir program) X_OK)
                      #:name (string-append program " is a program, not a file")))
                  (append
                   (map (lambda (name)
                          (format #f "config/includes.chroot/usr/local/bin/~a" name))
                        '("heks-setup" "heks-render" "heks-help" "heks-session"))
                   (list
                    (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                            (debian-setup-filename))
                    (format #f "config/includes.chroot/usr/local/lib/heks-linux/~a"
                            (image-payload-script-filename))
                    ;; live-config runs every program under its component
                    ;; directory, and a component it cannot execute is a live
                    ;; account with no home.
                    (debian-live-component-path)
                    ;; And systemd runs the first-boot program the same way.
                    (debian-firstboot-program-path))))
        (assert-equal #:expect '()
          #:got (remove (lambda (path)
                          (zero? (system* "sh" "-n"
                                          (format #f "~a/~a" dir path))))
                        (filter (lambda (path)
                                  (string-suffix? ".sh" path))
                                (rendered-paths)))
          #:name "And every shell script in it parses")
        ;; The live-config component is a shell script too, and its name is
        ;; live-config's (`0035-heks-live') rather than a `.sh' file's: the
        ;; suffix filter above would never read it.
        (assert-true (zero? (system* "sh" "-n"
                                     (format #f "~a/~a" dir
                                             (debian-live-component-path))))
          #:name "As does the component live-config runs at boot")))
    (test "A Render Keeps Live-build's Own Config"
      ;; live-build writes config/common, bootstrap, chroot and binary from
      ;; auto/config, and remembers them with .build/config.  A render that
      ;; deleted the whole config tree left the stamp behind and lb build used
      ;; its defaults - the testing suite, not the one the description names.
      (let* ((dir (format #f "/tmp/heks-image-debian-config-spec-~a" (getpid)))
             (common (format #f "~a/config/common" dir))
             (stale (format #f "~a/config/includes.chroot/stale" dir))
             (stale-boot
              (format #f "~a/config/bootloaders/syslinux_common/stale.cfg" dir)))
        (system* "rm" "-rf" dir)
        (system* "mkdir" "-p" (format #f "~a/config/includes.chroot" dir))
        (call-with-output-file common (lambda (port) (display "# options" port)))
        (call-with-output-file stale (lambda (port) (display "old" port)))
        (make-directories (dirname stale-boot))
        (call-with-output-file stale-boot (lambda (port) (display "old" port)))
        (install-debian-image-config #:dir dir)
        (assert-true (file-exists? common)
          #:name "live-build's generated config survives the render")
        (assert-true (not (file-exists? stale))
          #:name "And a stale payload file is still removed")
        (assert-true (not (file-exists? stale-boot))
          #:name "And a stale boot menu override is still removed")))
    (test "The Medium Carries The First Login's Home"
      ;; The Void medium renders a home into its payload and its configuration
      ;; phase copies it into the account; this medium has no wizard of ours, so
      ;; the same files travel in the chroot and `heks-setup' hands them to the
      ;; account before it reaches for the network.  A Debian installed without
      ;; one is a compositor with no keybindings until a store answers.
      (let ((dir (format #f "/tmp/heks-image-debian-home-spec-~a" (getpid))))
        (system* "rm" "-rf" dir)
        (install-debian-image-config #:dir dir)
        (for-each
         (lambda (file)
           (assert-true
             (file-exists?
              (format #f "~a/config/includes.chroot/usr/local/lib/heks-linux/~a/~a"
                      dir (image-home-dir) file))
             #:name (string-append file " travels on the medium")))
         '(".config/niri/config.kdl"
           ".config/auga-lens/settings.scm"
           ".config/balkr/settings.scm" ".config/gagn/settings.scm"
           ".config/gna/settings.scm" ".config/hittir/settings.scm"
           ".config/kveld/settings.scm" ".config/loka/settings.scm"
           ".config/skyla/settings.scm"
           ".config/waybar/config.jsonc" ".config/labwc/rc.xml"
           ".config/mako/config" ".config/gtk-3.0/settings.ini"
           ".config/lambdock/settings.scm")))
      (assert-true (contains? (described
                               (format #f "config/includes.chroot~a"
                                       (format #f "/usr/local/lib/heks-linux/~a"
                                               (debian-setup-filename))))
                              "tar -C \"$home\" -xf - --skip-old-files")
        #:name "And the setup gives it to the account, with tar, not cp -n"))

    (test "The Medium Carries No Model"
      ;; The same guarantee as the Void medium: a builder that has the model
      ;; must not render it into a medium that is a download away from having
      ;; one.  The case plays that builder with a fixture.
      (let* ((fixture (format #f "/tmp/heks-image-debian-model-fixture-~a" (getpid)))
             (dir (format #f "/tmp/heks-image-debian-model-spec-~a" (getpid)))
             (paths (write-model-fixture! fixture)))
        (system* "rm" "-rf" dir)
        (parameterize ((model-weights-dir (first paths))
                       (model-runner-dir (second paths))
                       (model-runner-stamp (third paths)))
          (let ((installed? (model-installed?)))
            (install-debian-image-config #:dir dir)
            (let* ((home (string-append
                          "config/includes.chroot/usr/local/lib/heks-linux/"
                          (image-home-dir)))
                   (card (format #f "~a/~a/.config/heill/settings.scm" dir home)))
              (assert-true installed?
                #:name "The builder this case plays has the model installed")
              (assert-true (file-exists? card)
                #:name "The welcome card is still on the medium")
              (assert-true (not (contains? (call-with-input-file card
                                                                 get-string-all)
                                           "Ask the local model"))
                #:name "And carries no row offering a model the medium has not got")
              (assert-equal #:expect '()
                #:got (filter model-artefact? (tree-files dir))
                #:name "The medium carries no weights, runner, corpus or desktop entry"))))))))

(define (deb-cases)
  (suite "A Medium Built After The Packages Carries Them"
    (test "The Built Packages Land Where The Quickstart Reads Them"
      ;; `maak deb-build' leaves the collection's .deb files in `dist/deb', and
      ;; the renderer copies them onto the medium so a machine installed from it
      ;; has its bar without fetching three packages.  A render that reads the
      ;; directory has to find the files in it: one that cannot list it copies
      ;; nothing and ships the medium it shipped before, silently.
      (let* ((dir (format #f "/tmp/heks-image-debian-deb-spec-~a" (getpid)))
             (built (string-append dir "-built")))
        (system* "rm" "-rf" dir built)
        (mkdir built)
        (call-with-output-file (format #f "~a/balkr-1.0_amd64.deb" built)
                               (lambda (port) (display "not really a package" port)))
        (parameterize ((debian-deb-source built))
          (install-debian-image-config #:dir dir))
        (assert-true (file-exists?
                      (format #f "~a/config/includes.chroot~a/balkr-1.0_amd64.deb"
                              dir (debian-deb-dir)))
          #:name "The .deb is in the medium, in the directory the help names")))))

(define (spec)
  (veritas-run (config-cases) (package-cases) (payload-cases) (live-cases)
    (firstboot-cases)
    (build-cases) (stage-cases)
    (render-cases)
    (deb-cases)))
