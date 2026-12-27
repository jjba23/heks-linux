;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Void Linux package list, and the backend that installs it.
;;
;; xbps is the reason this list can be curated instead of assembled: there are
;; no patterns, no recommends and no desktop metapackage, so what is written
;; here is the whole of what a Void machine receives from its distribution.
;; That changes what an omission means.  On a distribution with patterns, a
;; missing entry is often pulled in by something else; here, a program that is
;; not named is not installed, which is why the lists below are short and why
;; every name is a program a surface in this tree actually runs.
;;
;; The backend has the same shape as the others so the rest of the tree does not
;; care which of them a machine uses: a name, a package set, the spelling of a
;; name, a shape check on it, and an installer handed an argument vector.
;;
;;; Code:

(define-module (heks-linux packages xbps)
  #:declarative? #t
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux packages)
  #:export (heks-linux-repository-xbps
            heks-linux-xbps
            heks-linux-session-xbps
            heks-linux-desktop-xbps
            heks-linux-apps-xbps
            heks-linux-cli-xbps
            heks-linux-dev-xbps
            heks-linux-font-xbps
            xbps-package-name
            xbps-install-args
            xbps-backend
            install-xbps))

;; ===========================================
;; The repositories
;; ===========================================

;; Void keeps its non-free tree in a repository of its own: the CPU microcode,
;; the firmware a wireless card cannot do without, and the drivers whose licence
;; keeps them out of main.  `void-repo-nonfree' is the package that adds it to
;; xbps's configuration, so it is enabled by installing this one entry - on the
;; medium, on the installed system it unpacks, and on any Void machine that runs
;; `maak install-xbps'.
;;
;; It is on by default because a machine whose wireless card needs a firmware
;; blob should not have to find out there is a second repository first, and
;; because adding a repository installs nothing by itself: the non-free packages
;; a machine takes are still the ones somebody asked for.
(define heks-linux-repository-xbps
  (make-parameter '("void-repo-nonfree")))

;; ===========================================
;; The session: what has to exist before a window can be drawn
;; ===========================================

;; The login session, the compositor and the terminal it opens.  elogind is
;; systemd's logind as a standalone daemon - it is what owns the seat, the
;; session id and `loginctl', which is the one command the shell's power menu
;; needs and the one thing on this list that has no replacement.
;;
;; The portals are the Wayland answers to X11's implicit access: a screenshot,
;; a file chooser and a screencast each go through one.  Both the GTK and the
;; GNOME portal are named because programs ask for different ones and a missing
;; portal is a dialog that never appears.
(define heks-linux-session-xbps
  (make-parameter '(dbus
                    elogind
                    polkit
                    ;; polkit decides and this is the dialog that asks: without
                    ;; an agent every elevation a desktop program requests is
                    ;; refused with nothing on screen to answer.
                    polkit-gnome
                    ;; The bar's power-profile reading is `powerprofilesctl',
                    ;; and the module goes quiet when nothing provides it - so a
                    ;; machine without this renders a tile that can never appear,
                    ;; which is indistinguishable from a bar that lost the
                    ;; reading.  The daemon backs the toggle as well as the
                    ;; reading: `powerprofilesctl cycle' is what the click runs.
                    power-profiles-daemon
                    rtkit
                    NetworkManager
                    pipewire
                    wireplumber
                    xdg-desktop-portal
                    xdg-desktop-portal-gtk
                    xdg-desktop-portal-gnome
                    ;; What the two compositors below draw with.  EGL reaches a
                    ;; machine in three pieces and Void hands a compositor one
                    ;; of them: `libglvnd' is the loader - wlroots depends on
                    ;; it, and niri opens one at runtime - `mesa' is the
                    ;; implementation behind the loader, and `mesa-dri' is the
                    ;; drivers behind that.  mesa does not depend on mesa-dri,
                    ;; so a machine with both compositors and neither of these
                    ;; has everything but a renderer: labwc exits with `unable
                    ;; to create renderer' and niri with the EGL error above it,
                    ;; on hardware as much as in a virtual machine.  mesa-dri is
                    ;; also where llvmpipe lives, so a machine whose GPU nothing
                    ;; drives draws its desktop in software rather than not at
                    ;; all.
                    mesa
                    mesa-dri
                    niri
                    ;; The second session the prompt offers: a stacking
                    ;; compositor for the person who drags windows where they
                    ;; belong.  Its configuration is rendered by
                    ;; (heks-linux labwc) with the rest of the desktop.
                    labwc
                    ;; The pointer, as the palette asks for it: the color
                    ;; scheme's brightness picks the DMZ set, and the two
                    ;; packages are the light cursor's artwork and the dark
                    ;; one's.  A machine with neither draws whatever cursor its
                    ;; toolkit fell back to, which is a pointer that changes
                    ;; shape where a window ends.
                    xcursor-vanilla-dmz
                    xcursor-vanilla-dmz-aa
                    ;; X11 applications reach the session through this
                    ;; satellite; niri never speaks X11 itself.
                    xwayland-satellite
                    swaybg
                    swayidle
                    ;; wbg is the wallpaper engine's alternative renderer:
                    ;; layer-shell only, so it needs nothing from wlroots and
                    ;; works on Niri as-is.
                    wbg
                    ;; wev is how a keybinding is found: the input event names
                    ;; are what niri's config has to spell.
                    wev
                    ;; The clipboard, its history and the two readers of that
                    ;; history: hittir's clipboard mode reads cliphist, and the
                    ;; fallback bar's glyph reads clipman.  Both are installed
                    ;; so the session picks one watcher, not the list.
                    wl-clipboard
                    cliphist
                    clipman
                    brightnessctl
                    kitty
                    ;; The shell's menus and the capture scripts ask a question
                    ;; through zenity; without it a keybinding that needs an
                    ;; answer does nothing at all.
                    zenity
                    ;; xdg-open is what every launcher reaches for when it is
                    ;; asked to open a file or a link, and xdg-user-dirs is what
                    ;; makes the directories the session's own settings name -
                    ;; the screenshots directory among them - exist at all.  Two
                    ;; packages every desktop assumes and a curated list has to
                    ;; say out loud.
                    xdg-utils
                    xdg-user-dirs
                    ;; The manual pages and the program that reads them.  Void's
                    ;; base-system carries neither, so a machine installed from
                    ;; this medium answers `man ls' with "command not found" -
                    ;; on the machine whose documentation is its own source
                    ;; tree, which is exactly when a person reaches for one.
                    man-db
                    man-pages
                    ;; Sound is the one thing a desktop is judged by first, and
                    ;; these are the three pieces Void does not put in a
                    ;; session: `alsa-utils' is alsamixer, the mixer a person
                    ;; opens when nothing else says why there is no sound;
                    ;; `alsa-ucm-conf' is the use-case profiles laptops' codecs
                    ;; need to be routed at all, and `sof-firmware' is the
                    ;; audio DSP firmware on the Intel machines of the last
                    ;; decade - a machine without it has a card with no
                    ;; speakers.
                    alsa-utils
                    alsa-ucm-conf
                    sof-firmware
                    ;; The two commands that answer "what is in this machine":
                    ;; `lspci' and `lsusb' are what a person runs before
                    ;; anything else when a card, a camera or a keyboard is not
                    ;; there, and neither is in a Void base.
                    pciutils
                    usbutils
                    ;; The bar and the launcher a machine without the
                    ;; collection draws with.  The collection's programs are
                    ;; packages this repository builds, so a machine that never
                    ;; built them - or a Debian one - has no bar at all; Waybar
                    ;; and Rofi are in both distributions' repositories, this
                    ;; tree renders their configuration from the same palette,
                    ;; and the session starts Waybar when Bálkr is not there.  A
                    ;; bar is what a session opens its windows from, so its
                    ;; fallback is a bar.  The capital is the repository's: xbps
                    ;; matches a package name exactly, so `waybar' is a name it
                    ;; answers "not found" to.
                    Waybar
                    rofi
                    ;; The two things Bálkr does not do: keep the session's
                    ;; notifications, and lock the screen.
                    mako
                    swaylock
                    ;; The two faces the bar's glyphs come from: Font Awesome 6
                    ;; for the icons Waybar's own modules draw, and Nerd Font
                    ;; Symbols for the glyphs this tree writes into its rows.  A
                    ;; machine with neither draws boxes where an icon belongs.
                    font-awesome6
                    nerd-fonts-symbols-ttf
                    ;; Bluetooth.  `bluez' ships bluetoothctl and the
                    ;; `org.bluez' D-Bus service that dbus starts on demand, so
                    ;; a headset is one command away on a machine that has the
                    ;; radio - and no daemon runs on the machines that do not.
                    bluez)))

;; ===========================================
;; The desktop: the programs a session is used with
;; ===========================================

;; Deliberately not a desktop environment.  There is no GNOME, no KDE and no
;; metapackage that would bring either, because the session is Niri plus the
;; shell - a bar, a launcher, a notification daemon and a lock screen that are
;; one program - and everything else is a program that was asked for.
;;
;; The capture stack is the list (heks-linux capture) drives: grim and slurp for
;; the region, satty to annotate it, wf-recorder for video and ffmpeg for the
;; GIF.  All five are Void packages, which is why none of them is a Flatpak;
;; wl-screenrec, the recorder the module prefers when it is installed, is not
;; packaged, and the module already falls back when it is absent.
;;
;; Emacs is the editor this tree is built around: heks-emacs carries its
;; configuration, and the editor itself is not this list's business any more -
;; it is built from master by `maak install-emacs', because native compilation,
;; tree-sitter and the pure GTK build are what an editor is for and a
;; distribution's release is months behind them.  A machine that wants the
;; distribution's copy back runs `maak uninstall-emacs' and installs it.
(define heks-linux-desktop-xbps
  (make-parameter '(cava
                    ;; The server rmpc is a client for: a window with nothing in
                    ;; it is what a machine without it gets.
                    mpd
                    ffmpeg
                    grim
                    ;; The palette picker draws one 96x96 card per palette with
                    ;; `magick' (or the `convert' symlink), and skips the cards
                    ;; rather than the picker when neither is there: this is what
                    ;; makes a palette a picture in the launcher's row instead of
                    ;; a name.  Void splits ImageMagick three ways and this is the
                    ;; command line one.
                    ImageMagick
                    mpv
                    pavucontrol
                    playerctl
                    rmpc
                    satty
                    slurp
                    wf-recorder
                    ;; The typing tool Bálkr's global menu sends a row's chord
                    ;; through - wtype on a Wayland window, xdotool on an X11
                    ;; one - so the bar's menus have a tool for each session.
                    wtype
                    xdotool
                    ;; A machine that can run other machines.  KVM is the
                    ;; kernel's own - it is in `base-system', not here - and what
                    ;; is here is everything above it: `qemu' is the monitor that
                    ;; uses it, `libvirt' the daemon that owns the guests and the
                    ;; network they sit on, and `virt-manager' the window a person
                    ;; opens.  `dnsmasq' is what libvirt's default NAT network
                    ;; hands addresses out with, `edk2-ovmf' the UEFI firmware a
                    ;; guest boots when it is asked for one, and `swtpm' the TPM
                    ;; that Windows 11 refuses to install without.
                    ;;
                    ;; Void has no recommends: a name left out is a guest that
                    ;; starts with no network or a manager with no window, and
                    ;; nothing says which.  `virt-viewer' is named for the same
                    ;; reason - the window virt-manager opens on a guest.
                    qemu
                    libvirt
                    virt-manager
                    virt-viewer
                    dnsmasq
                    edk2-ovmf
                    swtpm)))

;; ===========================================
;; The applications a workstation opens
;; ===========================================

;; The programs this desktop's keys, dock and menus already name: the browser
;; Super+I opens, the file manager Super+B opens, the editor the capture menu
;; falls back to, the recorder `heks-capture' hands a video to, and the browser
;; whose absence the README's "browsers" section starts from.  A machine without
;; them is a machine with keys that say nothing.
;;
;; They are not in @code{heks-linux-xbps}, and that is the medium's size rather
;; than a judgement about browsers: the payload carries the session, and this
;; list is what the wizard's checklist offers - on by default - through
;; @code{maak install-apps}.  A machine that unticked it, or installed before the
;; item existed, is one command from the same desktop.
;;
;; @code{chromium} is the browser Void's own repository carries: its non-free
;; tree has never held @code{google-chrome}, and a name no repository answers is
;; an xbps transaction that installs none of the four above it either.  The
;; browser the keys run is this one, in the same spelling, so a fresh machine's
;; @kbd{Super+I} opens the browser it installed.  Chrome from Google's own
;; @file{.deb} still works on a machine somebody installs it on by hand; nothing
;; here asks for it.  1Password is neither a Void package nor a catalog entry:
;; the Flatpak module carries its vendor @file{.flatpakref}.
;;
;; The GNOME entries are parts, never the desktop: the calendar the bar's clock
;; and gagn's card open, the clocks the card next to it opens, the power
;; statistics the battery card opens, the calculator the compositors float, the
;; text editor and the font viewer, the image viewer, the PDF reader, the archive
;; manager and the disk tools - and the character map, maps, weather, contacts,
;; music, photos, screenshot, usage and colour manager beside them.  Each is a
;; program this tree's menus or its file types name, and none of them drags in a
;; session.  @code{gnome}, @code{gnome-core}, @code{gnome-shell} and
;; @code{gnome-session} are deliberately absent: this desktop is Niri plus its
;; own bar, notification daemon and lock screen, and the metapackage would put a
;; second set beside them.  Void carries no @code{gnome-logs}, so that one comes
;; from Flathub through the fallback table in (heks-linux packages apps).
;; @code{apps-spec} holds both halves - the parts present on both targets, the
;; metapackages absent from both.
(define heks-linux-apps-xbps
  (make-parameter '(firefox
                    chromium
                    nautilus
                    gimp
                    obs
                    chromium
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

(define heks-linux-cli-xbps
  (make-parameter '("7zip"
                    bat
                    btop
                    ;; The sandbox's backend: `heks-sandbox' refuses to start a
                    ;; profile without it, so it lives in a set the mediums
                    ;; carry and not in the dev one.
                    bubblewrap
                    cmatrix
                    ;; The repository's own `.envrc' is what puts the pinned
                    ;; toolchain on PATH, and direnv is what reads it: a machine
                    ;; without it has a file that does nothing.  It is in the
                    ;; command line set rather than the dev one because the
                    ;; medium carries this set and not that one, so the person
                    ;; who boots the image and clones the tree gets the same
                    ;; environment as one installed from it.
                    direnv
                    ed
                    fastfetch
                    ;; fd is what dired and the project search reach for before
                    ;; find(1), and heks-emacs' doctor names it.
                    fd
                    ;; The sender the bar's About tile, the palette picker's
                    ;; progress line and the agent menu's rows notify through:
                    ;; a menu without it is a click that reports nothing.
                    fyi
                    fzf
                    gifsicle
                    ;; `gh' on the PATH, the CLI a person drives GitHub with; its
                    ;; desktop window is a Flatpak, because no distribution
                    ;; packages one.  Void spells the package `github-cli' where
                    ;; Debian says `gh'.
                    github-cli
                    ;; htop is the monitor a console gets without a desktop:
                    ;; btop is the session's, and an install in progress or a
                    ;; recovery shell has neither btop's colours nor its config.
                    htop
                    jq
                    ;; heks-help opens the quickstart with less, and a Void base
                    ;; carries no pager: without it the one command a lost
                    ;; person is told to type answers "command not found".
                    less
                    ;; mg is Emacs in a terminal - the same keys, no window, no
                    ;; daemon - for a console that has no session to open a
                    ;; frame on.  ed stays for the machine that has nothing
                    ;; else.
                    mg
                    ;; The host firewall.  A desktop that accepts an inbound
                    ;; connection to every port it happens to have open is a
                    ;; desktop whose containers, editors and dev servers are
                    ;; reachable from the coffee-shop network; the rules this
                    ;; tree ships are in (heks-linux image), and this is what
                    ;; reads them: Void's package carries /etc/sv/nftables.
                    nftables
                    ;; The other fetch: fastfetch says what the machine is,
                    ;; onefetch says what the repository in the working
                    ;; directory is - languages, authors, the licence.  Void
                    ;; carries it and Debian 13 does not, which is why the
                    ;; parity table has a row for it and the apt list no name.
                    onefetch
                    ripgrep
                    ;; Every install path in this tree runs `sudo xbps-install'
                    ;; - `maak install-collection', `maak install-xbps', the
                    ;; desktop's own tasks - and a Void base carries neither sudo
                    ;; nor a sudoers rule for wheel, so a machine without it is a
                    ;; machine whose first install stops at "command not found".
                    ;; The image writes the %wheel rule beside it: see
                    ;; (heks-linux image) and its sudoers drop-in.
                    sudo
                    ;; yq is the YAML half of what jq does for JSON.
                    yq
                    ;; The two archive formats nothing else on this list opens.
                    ;; 7zip reads every format and writes none of these, and a
                    ;; machine that cannot make a .zip is a machine somebody
                    ;; curses on the first day.
                    unzip
                    zip)))

;; ===========================================
;; Development
;; ===========================================

;; What the project's own tasks need, and what the editor's bridges look for.
;; The two package managers are here because this tree installs its shell, its
;; dock and its editor's packages from them - Void packages nix with a runit
;; service, and Guix arrives from its own installer.
;;
;; llvm is the package that carries clang, clang-tools-extra and lldb on Void:
;; the three have no template of their own, and the editor's clangd arrives with
;; them.  pandoc and gradle are here because Void packages both, which is why
;; they left the Nix list; distrobox is not, and is a program a machine installs
;; for itself.
(define heks-linux-dev-xbps
  (make-parameter '(cargo
                    curl
                    flatpak
                    gcc
                    git
                    ;; gpg verifies the Guix installer's download and decrypts
                    ;; the ECA key; wget is what that installer downloads with.
                    gnupg
                    gradle
                    guile
                    llvm
                    make
                    ;; ninja is the backend CMake drives: Void packages it as
                    ;; `ninja', Debian as `ninja-build'.
                    ninja
                    nix
                    pandoc
                    pkg-config
                    podman
                    rust
                    wget)))

;; ===========================================
;; The fonts the session cannot start without
;; ===========================================

;; A compositor does not depend on a font, so a machine with none draws
;; rectangles.  DejaVu, Liberation and Noto cover Latin text and the interface's
;; glyph fallbacks; font-adobe-source-serif-pro is Source Serif 4, the face the
;; session renders prose in, and the one of the desktop's three faces Void
;; carries.  JuliaMono and Work Sans have no Void package, so they stay outside
;; the distribution list: a machine installs them itself, and the fontconfig
;; fallbacks cover the gap until it does.
(define heks-linux-font-xbps
  (make-parameter '(dejavu-fonts-ttf
                    font-adobe-source-serif-pro
                    liberation-fonts-ttf
                    noto-fonts-ttf
                    ;; Emoji in colour, and CJK: a session that draws a page of
                    ;; Japanese as boxes and a face as a rectangle is a session
                    ;; with a fallback list that stops at Latin.
                    noto-fonts-emoji
                    noto-fonts-cjk)))

(define (xbps-package-name package)
  "Return @var{package}'s name.
A category spells a name as a symbol, except where the name is not a valid
symbol such as \"7zip\"; both are accepted here rather than at every call site."
  (if (symbol? package)
    (symbol->string package)
    package))

;; The login prompt is part of the session, not an optional extra: a machine
;; with niri and no greeter boots to a console that has to be told what to run.
;; (heks-linux greeter) owns the prompt, so the packages come from there and
;; there is one place to read what logging in needs.
(define (heks-linux-xbps)
  "Return the packages this tree installs on a Void machine."
  (package-sorted-set
   (append (heks-linux-repository-xbps)
           (heks-linux-session-xbps)
           greeter-packages
           ;; The machine's log.  Void ships no syslog daemon, and every service
           ;; that has a log/run hands its output to one anyway: on a machine
           ;; without socklog those lines are thrown away, and what is left on
           ;; the console the prompt is drawn on is the kernel's own printk.
           logging-packages
           (heks-linux-desktop-xbps)
           (heks-linux-cli-xbps)
           (heks-linux-dev-xbps)
           (heks-linux-font-xbps))
   xbps-package-name))

(define (xbps-install-args packages)
  "Return the argument vector that installs @var{packages} with xbps.

@code{sudo} is an argument rather than the beginning of a shell line, and every
package name is the argument @code{xbps-install} receives: a name that was
checked by @code{package-name?} is never interpolated into a command.
@code{-S} is the repository sync - a machine that has not synced installs
yesterday's index and then reports a package that does not exist."
  (append (list "sudo" "xbps-install" "-S" "--yes")
          (map xbps-package-name packages)))

;; The xbps backend: Void's own package manager.
(define xbps-backend
  (package-backend 'xbps
                   #:packages (lambda () (heks-linux-xbps))
                   #:name-of xbps-package-name
                   #:name-valid? package-name?
                   #:install (lambda (packages)
                               (let ((argv (xbps-install-args packages)))
                                 (run-package-command (car argv)
                                                      (cdr argv))))))

(define (install-xbps)
  "Install every package @code{heks-linux-xbps} names with xbps.
The list is the deduplicated union of the category lists declared in this
module, so a package needed by two categories is installed once.  This is the
one task that needs administrator rights, and it prompts for them."
  (package-backend-install xbps-backend (heks-linux-xbps)))
