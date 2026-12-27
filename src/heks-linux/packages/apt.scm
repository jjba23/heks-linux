;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Debian package list, and the backend that installs it.
;;
;; Debian is the second target: Void with runit and xbps is the path this tree
;; was written on, and an apt machine runs the same modules with one package
;; manager swapped and one init system answered instead of assumed.  What is
;; *not* shared is the names.  Void's `mesa-dri' is Debian's `libgl1-mesa-dri',
;; Void's `fd' is Debian's `fd-find', Void's `elogind' and `polkit' are Debian's
;; `polkitd' and systemd's own logind, and `guile', `rust' and `ninja' are
;; versioned or suffixed on Debian.  A list copied across installs nothing: apt
;; resolves the whole command or none of it.
;;
;; Which is why a name here is a package only if a Debian repository the machine
;; has carries it, exactly as in the Void list.  `apt-cache policy NAME'
;; answers from the indexes the machine already has, and is the minute each name
;; below deserves:
;;
;;   apt-cache policy fd-find libgl1-mesa-dri polkitd
;;
;; A name Debian does not carry is a name for the documentation, not for this
;; list: `rmpc', `wbg' and `socklog-void' are Void packages, and the pages under
;; `docs/' that describe Debian say what to install instead.
;;
;; Two Debianisms worth knowing before editing this file:
;;
;; - Debian splits a program from its data and its plugins, and installs the
;;   recommends it thinks a package wants.  This list names every program the
;;   desktop runs and passes `--no-install-recommends', because a desktop built
;;   out of recommends is a desktop nobody can read.
;; - `fd-find' installs `fdfind', not `fd', because Debian already had an `fd'
;;   (fdclone's).  The editor's own doctor names `fd', so a Debian machine
;;   either links it once or lives with `fdfind'; the Debian page in `docs/'
;;   says so where a person will read it.
;;
;;; Code:

(define-module (heks-linux packages apt)
  #:declarative? #t
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages collection)
  #:export (heks-linux-apt
            heks-linux-debian-build-apt
            apt-install-set
            heks-linux-session-apt
            heks-linux-desktop-apt
            heks-linux-apps-apt
            heks-linux-cli-apt
            heks-linux-dev-apt
            heks-linux-font-apt
            apt-package-name
            apt-install-args
            apt-backend
            install-apt))

;; ===========================================
;; The session: what has to exist before a window can be drawn
;; ===========================================

;; The same session the Void list describes, in Debian's spellings.  The seat,
;; the session id and `loginctl' come from systemd-logind, which is already
;; there on a Debian machine - so there is no elogind to install, and the power
;; menu keeps working because it asks logind the same question either way.
;;
;; EGL reaches a compositor in the same three pieces as on Void, under Debian's
;; names: `libegl1' is the loader and `libgl1-mesa-dri' is the drivers behind
;; it.  A machine with the compositors and neither draws nothing.
;;
;; Niri is not on this list, and that is not an omission: Debian 13 carries no
;; Niri at all, so `maak install-apt' naming it would be a command apt answers
;; with "Unable to locate package" and installs nothing from.  The compositor is
;; built from its own repository, which is what the Debian page walks through -
;; one `cargo install' and one session entry.
;;
;; `xwayland' stays: the floating session is labwc, whose wlroots starts that
;; binary itself when it is present.  Niri does not use it - it starts
;; `xwayland-satellite' on demand since 25.08, and that program is not a Debian
;; package either.
(define heks-linux-session-apt
  (make-parameter '(dbus
                    polkitd
                    ;; The dialog polkit asks through: a desktop with polkitd and
                    ;; no agent refuses every elevation with nothing on screen.
                    ;; Debian 13 has no polkit-gnome - policykit-1-gnome was
                    ;; removed - so the agent is mate-polkit's, and session
                    ;; startup resolves it at the path its package installs.
                    mate-polkit
                    ;; The other half of that pair: the agent is the dialog, and
                    ;; this is the command that asks it.  Void's polkit package
                    ;; ships /usr/bin/pkexec; Debian 13 splits it out, and a
                    ;; machine with only the agent has a prompt nothing opens.
                    pkexec
                    ;; The bar's power-profile reading is `powerprofilesctl',
                    ;; and the module goes quiet when nothing provides it - so a
                    ;; machine without this renders a tile that can never appear,
                    ;; which is indistinguishable from a bar that lost the
                    ;; reading.  Debian carries the daemon under the same name
                    ;; Void does.
                    power-profiles-daemon
                    rtkit
                    network-manager
                    pipewire
                    ;; Debian splits the PulseAudio-compatible server out of
                    ;; pipewire: without it an application that speaks libpulse
                    ;; has no sound, and Void's pipewire ships the same server in
                    ;; the same package.
                    pipewire-pulse
                    wireplumber
                    xdg-desktop-portal
                    xdg-desktop-portal-gtk
                    xdg-desktop-portal-gnome
                    libegl1
                    libgl1-mesa-dri
                    labwc
                    ;; The pointer: Debian's package carries both DMZ sets,
                    ;; DMZ-White and DMZ-Black, where Void splits them into the
                    ;; light set and the dark one.
                    dmz-cursor-theme
                    xwayland
                    swaybg
                    swayidle
                    wev
                    ;; The clipboard and its two histories: hittir reads
                    ;; cliphist, the fallback bar reads clipman.
                    wl-clipboard
                    cliphist
                    clipman
                    brightnessctl
                    kitty
                    zenity
                    ;; What every desktop assumes: xdg-open for a launcher that
                    ;; opens a file, and the user directories the session's own
                    ;; settings name - the screenshots directory among them.
                    xdg-utils
                    xdg-user-dirs
                    ;; The same six the Void list carries, in Debian's names: the
                    ;; mixer, the codec profiles and the audio DSP firmware a
                    ;; laptop needs for its speakers to be speakers, the two
                    ;; commands that say what hardware this is, and Bluetooth.
                    alsa-utils
                    alsa-ucm-conf
                    firmware-sof-signed
                    pciutils
                    usbutils
                    bluez
                    ;; The bar and the launcher for a machine without the
                    ;; collection, which is every Debian machine that did not
                    ;; build this tree's packages - in Debian's names.  Font
                    ;; Awesome is the 4.7 release here: the bar asks for Font
                    ;; Awesome 6 first and falls back to this family, and a
                    ;; machine that wants the drawing the icons were made for
                    ;; installs the 6 Free face itself, as the Debian page says.
                    ;; There is no symbols font package in trixie either.
                    waybar
                    rofi
                    mako-notifier
                    ;; `gdbus', which is not in the library package: the bar's
                    ;; do-not-disturb indicator asks the notification daemon -
                    ;; gná, when the machine has it - for its mode over its
                    ;; control interface, and Debian keeps the GLib command line
                    ;; tools in a package of their own while Void's `glib'
                    ;; carries them.  Without it the indicator has no glyph; the
                    ;; click still toggles the mode.
                    libglib2.0-bin
                    swaylock
                    fonts-font-awesome
                    ;; Niri has no X server of its own, and Rofi 1.7 - what
                    ;; Debian 13 ships - speaks nothing else.  The satellite
                    ;; that gives it one is built from its own source; the
                    ;; Debian page has the lines, and this list cannot install
                    ;; what Debian does not carry.
                    ;; The manual pages and the pager for them: Debian calls the
                    ;; content `manpages', where Void has `man-pages'.
                    man-db
                    manpages
                    ;; The login prompt, which Debian packages as two programs
                    ;; like Void: greetd authenticates and tuigreet draws.
                    greetd
                    tuigreet)))

;; ===========================================
;; The desktop: the programs a session is used with
;; ===========================================

;; What a session is used with, minus the ones the distribution does not carry.
;; `rmpc' is not a Debian package - the MPD client is built from its own source
;; and the Debian page says how - `satty' is not one either, so the capture
;; module's annotation step gets `swappy', which Debian does carry and which the
;; same script already knows how to drive.  `wl-screenrec' is not a Debian
;; package, so the capture module's `wf-recorder' fallback is what a Debian
;; machine records with.  mpd is here because a client with no server is a
;; window with nothing in it.
;;
;; Emacs is not: the editor this desktop runs is built from master into
;; /usr/local by `maak install-emacs', on Debian as on Void, because the flags
;; that matter - native compilation ahead of time, tree-sitter, pure GTK - are
;; master's before they are a release's.
(define heks-linux-desktop-apt
  (make-parameter '(cava
                    ffmpeg
                    grim
                    ;; What the palette picker draws its cards with: `convert'
                    ;; from this package, and no cards rather than no picker
                    ;; when it is absent.  Debian ships ImageMagick 6, whose
                    ;; `convert' is the name the picker tries second.
                    imagemagick
                    mpd
                    mpv
                    pavucontrol
                    playerctl
                    slurp
                    swappy
                    wf-recorder
                    ;; The typing tools Bálkr's global menu sends a row's chord
                    ;; through: wtype on a Wayland window, xdotool on an X11 one.
                    wtype
                    xdotool
                    ;; A machine that can run other machines, in Debian's
                    ;; spellings.  Debian splits QEMU one target per package and
                    ;; puts `qemu-img' in a package of its own; its libvirt is
                    ;; the daemon, the client tools and the system integration
                    ;; where Void keeps one package; its firmware is `ovmf' and
                    ;; its default network's DHCP is `dnsmasq-base', because the
                    ;; `dnsmasq' package is a daemon of its own and this list
                    ;; passes `--no-install-recommends'.  The KVM kernel module
                    ;; is in the kernel Debian already runs.
                    qemu-system-x86
                    qemu-utils
                    libvirt-daemon-system
                    libvirt-clients
                    virt-manager
                    virt-viewer
                    dnsmasq-base
                    ovmf
                    swtpm)))

;; ===========================================
;; The applications a workstation opens
;; ===========================================

;; The same programs the Void list names, in Debian's spellings, so a machine
;; installed from either page has the browser, the file manager and the editor
;; its keys already open.  Debian names its browser after its release channel,
;; and OBS with a suffix.
;;
;; One row is missing on purpose: `google-chrome' has no Debian package (its
;; .deb comes from Google and installs its own repository), and no Void package
;; either, which is why the browser the keys open is `chromium' on both targets.
;; 1Password has no package on either - the Flatpak module carries its vendor
;; @file{.flatpakref}.
;;
;; The GNOME entries are the same parts the Void list names, in the same
;; spellings - Debian calls every one of them what upstream does - and for the
;; same reason: the menus, the cards and the file types this tree renders name
;; those programs.  Debian carries `gnome-logs' where Void has no package for
;; it, so Debian installs it natively and Void gets the Flathub build; an
;; application neither distribution packages (`gnome-notes') comes from
;; Flathub on both.  `gnome', `gnome-core', `gnome-shell' and `gnome-session'
;; are not among them: apt with `--no-install-recommends' still installs a
;; metapackage's depends, and these are the parts of GNOME a workstation opens
;; rather than the desktop environment the session is not.
(define heks-linux-apps-apt
  (make-parameter '(firefox-esr
                    chromium
                    nautilus
                    gimp
                    obs-studio
                    baobab
                    eog
                    file-roller
                    gnome-calculator
                    gnome-calendar
                    gnome-characters
                    gnome-clocks
                    gnome-color-manager
                    gnome-connections
                    gnome-contacts
                    gnome-disk-utility
                    gnome-font-viewer
                    ;; Debian 13 carries gnome-logs natively where Void has no
                    ;; package for it; the Void list gets org.gnome.Logs from
                    ;; Flathub instead (see (heks-linux packages apps)).
                    gnome-logs
                    gnome-maps
                    gnome-music
                    gnome-photos
                    gnome-power-manager
                    gnome-screenshot
                    gnome-system-monitor
                    gnome-text-editor
                    gnome-usage
                    gnome-weather
                    papers)))

;; ===========================================
;; The command line
;; ===========================================

;; The same list the Void backend declares, in Debian's names: `fd' is
;; `fd-find', and `7zip' is Debian's own package of that name.  `btop' is a
;; Debian package and so is `fastfetch'; `mg' is the console Emacs and `ed' the
;; editor every machine has.
(define heks-linux-cli-apt
  (make-parameter '("7zip"
                    bat
                    btop
                    ;; The sandbox's backend, in the set the medium carries.
                    bubblewrap
                    cmatrix
                    ;; The repository's own `.envrc' is what puts the pinned
                    ;; toolchain on PATH, and direnv is what reads it; Debian
                    ;; spells it the same way.  It is in the command line set
                    ;; rather than the dev one because the medium carries this
                    ;; set and not that one.
                    direnv
                    ed
                    fastfetch
                    fd-find
                    ;; The sender the bar's About tile, the palette picker's
                    ;; progress line and the agent menu's rows notify through;
                    ;; Debian spells it the same way.
                    fyi
                    fzf
                    gifsicle
                    ;; The GitHub CLI, the spelling Debian uses where Void says
                    ;; `github-cli'; its desktop window is a Flatpak, because no
                    ;; distribution packages one.
                    gh
                    htop
                    jq
                    less
                    mg
                    ;; The host firewall, the same rules as every other backend
                    ;; installs: (heks-linux image) writes them, and this is
                    ;; what reads them.
                    nftables
                    ripgrep
                    yq
                    ;; The two archive formats nothing else here opens.
                    unzip
                    zip)))

;; ===========================================
;; Development
;; ===========================================

;; What this tree's own tasks need and what the editor's bridges look for, in
;; Debian's spellings.  `guile-3.0' is the interpreter package (Debian installs
;; it as `guile'), `rustc' and `cargo' are two packages rather than one `rust',
;; `ninja-build' carries the suffix, and `nix-bin' is the store and its daemon -
;; with `nix-setup-systemd', which is the other half of Debian's packaging: the
;; unit and the store's own directories.  `pkg-config' is the shim Debian keeps
;; pointed at pkgconf.
;;
;; clang, lld and lldb are named separately because Debian packages them
;; separately: Void's single `llvm' carries all three.
;;
;; The tool Guix's installer needs that Debian does not put in a base: it
;; builds as an unprivileged user through `newuidmap' and `newgidmap', and
;; without them it stops with "Missing commands: newgidmap" before it installs
;; anything.  Void's shadow package ships both, which is why the Void list has
;; no name for this.
(define heks-linux-dev-apt
  (make-parameter '(cargo
                    clang
                    curl
                    flatpak
                    gcc
                    git
                    gnupg
                    gradle
                    guile-3.0
                    lld
                    lldb
                    make
                    ninja-build
                    nix-bin
                    nix-setup-systemd
                    uidmap
                    pandoc
                    pkg-config
                    podman
                    rustc
                    wget)))

;; ===========================================
;; The fonts the session cannot start without
;; ===========================================

;; Debian's font packages are the families themselves: DejaVu, Liberation and
;; Noto cover Latin text and the interface's glyph fallbacks, and the emoji face
;; is a package of its own.  JuliaMono and Work Sans have no Debian package
;; either, so they stay outside the distribution list and a machine installs
;; them itself; Source Serif 4 is `fonts-source-serif-pro' where the release
;; carries it, and the Debian page names both cases rather than this list
;; guessing.
(define heks-linux-font-apt
  (make-parameter '(fonts-dejavu
                    fonts-liberation
                    fonts-noto-cjk
                    fonts-noto-color-emoji
                    fonts-noto-core)))

(define (apt-package-name package)
  "Return @var{package}'s name.
A category spells a name as a symbol, except where the name is not a valid
symbol such as \"7zip\"; both are accepted here rather than at every call site."
  (if (symbol? package)
    (symbol->string package)
    package))

(define (heks-linux-apt)
  "Return the packages this tree installs on a Debian machine."
  (package-sorted-set
   (append (heks-linux-session-apt)
           (heks-linux-desktop-apt)
           (heks-linux-cli-apt)
           (heks-linux-dev-apt)
           (heks-linux-font-apt))
   apt-package-name))

(define (heks-linux-debian-build-apt)
  "Return the build tools the collection's own Debian packaging names.

The list is read, not kept: @code{debian-build-dependencies} reads every
@code{Build-Depends} field under @file{packaging/debian}, so a recipe that grows
a dependency grows this list with it.  Two names no control file can carry are
added, because the batch itself invokes them: @command{dpkg-buildpackage} is
@code{dpkg-dev}'s, and the @code{-rfakeroot} the batch passes is
@code{fakeroot}'s.

It is a list of its own rather than part of @code{heks-linux-apt}: a build tool
is not something the session runs, and a desktop's package list that grew the
toolchain needed to build it would be a list nobody could keep in step."
  (package-sorted-set
   (append (debian-build-dependencies) '("dpkg-dev" "fakeroot"))
   apt-package-name))

(define (apt-install-set)
  "Return every package `install-apt' hands apt: the session's, and the tools.

The two are declared apart for the reason `heks-linux-debian-build-apt' gives;
this is the one place they are added together, so the task and the test that
guards it read the same list."
  (package-sorted-set
   (append (heks-linux-apt) (heks-linux-debian-build-apt))
   apt-package-name))

(define (apt-install-args packages)
  "Return the argument vector that installs @var{packages} with apt.

@code{sudo} is an argument rather than the beginning of a shell line, and every
package name is the argument @code{apt-get} receives: a name that was checked by
@code{package-name?} is never interpolated into a command.

@option{--no-install-recommends} is the whole of why this is not one line: apt
installs a package's recommends unless it is told not to, and a recommends list
is where a Debian desktop grows a second office suite.  @option{--yes} answers
the confirmation, and the index is not refreshed here - `maak update-apt' is
what refreshes it, and an install that quietly upgraded the machine would be a
task that does more than its name says."
  (append (list "sudo" "apt-get" "install" "--yes" "--no-install-recommends")
          (map apt-package-name packages)))

;; The apt backend: Debian's own package manager.
(define apt-backend
  (package-backend 'apt
                   #:packages (lambda () (heks-linux-apt))
                   #:name-of apt-package-name
                   #:name-valid? package-name?
                   #:install (lambda (packages)
                               (let ((argv (apt-install-args packages)))
                                 (run-package-command (car argv)
                                                      (cdr argv))))))

(define (install-apt)
  "Install every package @code{heks-linux-apt} names with apt, and the tools.

The session's list is the deduplicated union of the category lists declared in
this module, so a package needed by two categories is installed once; the build
tools follow, because a machine that ran the documented steps and then
@code{maak deb-build} should not stop for a missing @command{dpkg-buildpackage}.
This is the one task that needs administrator rights, and it prompts for them."
  (package-backend-install apt-backend (apt-install-set)))
