;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux user-settings)
  #:declarative? #f
  #:use-module (heks-linux prelude)
  #:export (heks-linux-palette heks-linux-language
                               heks-linux-timezone
                               heks-linux-hostname
                               heks-linux-screenshots-dir
                               heks-linux-password-command
                               heks-linux-password-startup-args
                               heks-linux-session-startups
                               heks-linux-clone-dir
                               heks-linux-void-mirror
                               heks-linux-mono-font
                               heks-linux-serif-font
                               heks-linux-sans-font
                               heks-linux-emacs-theme
                               heks-linux-emacs-clone-dir
                               heks-linux-notes-roam-dir
                               heks-linux-keyboard-layout
                               heks-linux-keyboard-options
                               heks-linux-bash-highlight
                               heks-linux-client-side-decorations?
                               heks-linux-blur?
                               heks-linux-caps-to-ctrl?
                               heks-linux-natural-scroll?
                               heks-linux-cursor-size
                               heks-linux-maximized-apps
                               heks-linux-fullscreen-apps
                               heks-linux-floating-apps
                               heks-linux-private-apps
                               heks-linux-model-sections
                               heks-linux-model-context-bytes))

;; ===========================================

;; Valid palettes for the system, and for Emacs are:
;;
;; catppuccin-latte
;; catppuccin-frappe
;; catppuccin-macchiato
;; catppuccin-mocha
;; dracula
;; ef-autumn
;; ef-bio
;; ef-cyprus
;; ef-day
;; ef-dream
;; ef-melissa-light
;; ef-kassio
;; everforest-dark
;; everforest-light
;; gruvbox-dark
;; gruvbox-light
;; heavy-metal
;; kaolin-dark
;; modus-vivendi
;; modus-vivendi-tinted
;; modus-vivendi-deuteranopia
;; modus-vivendi-tritanopia
;; modus-operandi
;; modus-operandi-tinted
;; modus-operandi-deuteranopia
;; modus-operandi-tritanopia
;; solarized-light
;; solarized-dark
;; doom-tomorrow-night
;; doom-molokai
;; doom-one
;; doom-one-light
;; nord
;; tokyo-night
;; rose-pine
;; rose-pine-moon
;; rose-pine-dawn
;; kanagawa
;; ayu-dark
;; ayu-mirage
;; ayu-light
;; golden-gate-light
;; golden-gate-dark
;; windows-xp
;;
(define heks-linux-palette
  (make-parameter 'modus-vivendi-tinted))

(define heks-linux-emacs-theme
  (make-parameter 'modus-vivendi-tinted))

;; Common color choices for the bash highlight:
;;
;; 0: Black
;; 1: Red
;; 2: Green
;; 3: Yellow
;; 4: Blue
;; 5: Magenta
;; 6: Cyan
;; 7: White
;;
;; See the man pages for tput for more information
(define heks-linux-bash-highlight
  (make-parameter "\"$(tput setaf 5)\""))

;;
;; --- Fonts ---
;;

;; In most systems ~/.fonts is supported
;; for some situations and flatpak, ~/.local/share/fonts
;;
;; If you like, ensure your custom font packages are installed,
;; like Iosevka
;; https://github.com/be5invis/Iosevka/releases
;;
;; Then you can customize the heks-linux fonts

;; Honorable mentions are:
;; -  (builtin) Noto Mono
;; - Iosevka Term
;; - IBM Plex Mono
;; - Intel One Mono
;;
;; JuliaMono is the monospace face this desktop configures.  It was drawn for a
;; programming language and ended up being one of the best text faces on a
;; terminal: a humanist skeleton instead of the squared-off geometry most code
;; fonts have, a tall x-height that keeps 12 point readable at arm's length, and
;; the confusable glyphs pulled apart on purpose - a slashed zero, an l with a
;; tail, three distinct shapes for i, l and 1.  Its coverage is the reason it is
;; here at all: the box drawing, the arrows, the mathematical operators, the
;; Greek and the emoji-adjacent symbols are in the same file, so a terminal
;; stops falling back to a second font mid-line when something prints a lambda
;; or a box.  Legible, complete, and it does not look like a spreadsheet.
;;
;; It is free software - SIL Open Font License 1.1 - and no Void repository
;; carries it, so it is not in the xbps font list: a machine installs it itself,
;; and the fallbacks below cover a machine that has not.  Nothing is vendored in
;; this checkout.
;;
;; Every surface that shows code asks for it by name: Kitty, Emacs through the
;; bridge, GTK's monospace setting, Niri's own font.  The fontconfig module also
;; answers the generic `monospace' with it, so a browser and a GTK view that name
;; nothing get the same face.
(define heks-linux-mono-font
  (make-parameter "JuliaMono"))

;; Honorable mentions are:
;; - (built-in) Adwaita Sans
;; - Plus Jakarta Sans
;; - Iosevka Aile
;; - IBM Plex Sans
;;
;; Work Sans is a grotesque drawn for screens: a wide lowercase, open counters,
;; a real bold rather than a synthesised one, and an italic that was drawn rather
;; than slanted.  That is what a menu bar's row of 11 point words needs, for the
;; same reason the reference's own row was set in a face with those proportions.
;;
;; It is free software - SIL Open Font License 1.1 - and no Void repository
;; carries it, so `maak install-xbps' cannot be what puts it on a machine: it is
;; installed beside the desktop, not by the distribution, and the fallbacks
;; below cover a machine that has not.  Nothing is vendored in this checkout,
;; which carries no font files at all.
;;
;; A machine that has not installed it falls back through (heks-linux fontconfig)'s
;; `fontconfig-sans-fallbacks' to Helvetica Neue - the face the reference desktop
;; draws its own interface in - and then to Adwaita Sans, rather than to whatever the
;; distribution calls the default.
;;
;; Nothing here is asked for by name alone: the fontconfig module also points
;; the generic families at this one, so a stylesheet that says `sans-serif'
;; draws in it too.
(define heks-linux-sans-font
  (make-parameter "Work Sans"))

;; Honorable mentions are:
;; - (built-in) DejaVu Serif
;; - Iosevka Slab
;; - IBM Plex Serif
;; - Spectral
;;
;; Source Serif 4 is the serif that goes with the other two.  It is modern in the
;; way that matters here: drawn for a screen first, at text sizes, with a low
;; stroke contrast so it does not shimmer at 11 point, short sturdy serifs, and a
;; variable optical-size axis - the same family tightens up for a heading and
;; opens up for a document instead of pretending one drawing serves both.  It sits
;; between the other two rather than fighting them: humanist like JuliaMono, calm
;; like Work Sans, and quiet enough to read a page of prose in without announcing
;; itself.
;;
;; It is free software - SIL Open Font License 1.1 - and Void packages it as
;; `font-adobe-source-serif-pro', one line in the xbps font list, so
;; `maak install-xbps' is what puts it on a machine.
;;
;; Emacs gets it through the bridge for prose buffers, and the fontconfig module
;; answers the generic `serif' with it, so a document in a browser reads in the
;; same family as a note in Emacs instead of in the distribution's Times clone.
(define heks-linux-serif-font
  (make-parameter "Source Serif 4"))

;; -- Other settings --

(define heks-linux-keyboard-layout
  (make-parameter "us"))

;; Additional XKB options for the keyboard, given as a list of option strings.
;; Use this to enable extra input levels or overlays on top of the layout.
;; The `ctrl:nocaps' option is composed in automatically while
;; `heks-linux-caps-to-ctrl?' is enabled.
(define heks-linux-keyboard-options
  (make-parameter '()))

;; The two answers a machine gives about where it is.  They are defaults for a
;; medium and for the wizard's screens, not anybody's opinion about the machine
;; that will run this file: a value that is one person's home is a desktop
;; rendered in a city somebody else has never been to, which is what the
;; installer's own comment warns about.  `en_US' and `UTC' are the pair that
;; claims nothing, and both are answers the installer asks for and writes.
(define heks-linux-language
  (make-parameter "en_US"))

(define heks-linux-timezone
  (make-parameter "UTC"))

(define heks-linux-hostname
  (make-parameter "heks-linux"))

;; Where a screenshot goes, as a directory.  One setting because two surfaces
;; need it: niri builds its strftime pattern from it, and the dock's Screenshots
;; stack reads it.  Two places that have to agree on where a screenshot lands is
;; one place too many - the stack would quietly show an empty folder while every
;; screenshot went somewhere else.
;; The English XDG directory rather than one machine's localised name: the
;; session's own `xdg-user-dirs-update' makes ~/Pictures, and a default written
;; in somebody's language is a Screenshots stack that opens an empty folder for
;; everybody who does not speak it.  A machine whose XDG directory is localised
;; sets this to its own path in `local-settings.scm' - one line, and the two
;; surfaces that read it follow.
(define heks-linux-screenshots-dir
  (make-parameter "~/Pictures/Screenshots"))

;; The password manager, as a command line.  One setting because two surfaces
;; need it, the way the screenshots directory is one setting: the session starts
;; it at login and the bar's key glyph opens it, and a machine that changed one
;; and not the other would start a vault it cannot click.
;;
;; The default is the Flatpak this tree installs: `maak install-apps' adds
;; 1Password from the vendor's own @file{.flatpakref}, so the command a click
;; runs is the one the application was installed as - a default naming a bare
;; `1password' binary would be a key that does nothing on a machine this tree
;; built.  A machine with the vendor's RPM has that binary and points this at
;; `1password', and one that keeps its passwords somewhere else points it at
;; that program.
(define heks-linux-password-command
  (make-parameter "flatpak run com.onepassword.OnePassword"))

;; The arguments that start it with the session instead of in front of you:
;; 1Password's own `--silent' keeps the app in the tray until it is asked for.
;; A manager that has no such flag sets this to the empty string, and the
;; session starts it the way a click would.
(define heks-linux-password-startup-args
  (make-parameter "--silent"))

;; The programs a session starts once it is up, one line each, with their
;; arguments.  The session asks the PATH for the first word of every line and
;; starts nothing when it is not there, so this list can name programs a machine
;; may not have - which is what makes one default right for a desktop this tree
;; assembled and for one somebody installed a distribution onto.
;;
;; A machine replaces the whole list in its own settings rather than switching
;; entries on and off:
;;
;; @example
;; (heks-linux-session-startups
;;  '("emacs --daemon" "warp-svc" "1password --silent"))
;; @end example
;;
;; The two defaults are the ones a Heks machine is built around: the editor's
;; daemon, which the session's bridge and the palette picker both talk to, and
;; the container service, which is what a `podman run' needs before it can run.
;; Cloudflare's client, other password managers and anything else one person
;; runs at login belong in an override, not in everybody's session.
(define heks-linux-session-startups
  (make-parameter '("emacs --daemon"
                    "podman system service --time=0 unix:///tmp/podman.sock")))

(define heks-linux-clone-dir
  (make-parameter "~/Hacking/heks-linux"))

;; The Void mirror the images fetch their packages from and the checkout
;; `maak xbps-build' builds in fetches its chroot packages from.  The default is
;; the project's own load-balanced name; a machine whose route to it is slow
;; names a closer mirror here and both follow, because the mirror is one value
;; rather than two files.
;;
;; A mirror serves the same tree under the same path, so the value is the full
;; repository URL - `https://repo-de.voidlinux.org/current' - and the musl tree
;; is that path plus `/musl'.
(define heks-linux-void-mirror
  (make-parameter "https://repo-default.voidlinux.org/current"))

;; Where the heks-emacs configuration lives, if it is checked out at all.
;; A separate project with its own release cycle: the keyboard reference reads
;; the file it publishes and never depends on it being there.
(define heks-linux-emacs-clone-dir
  (make-parameter "~/Hacking/heks-emacs"))

(define heks-linux-notes-roam-dir
  (make-parameter "~/Hacking/private-notes"))

(define heks-linux-caps-to-ctrl?
  (make-parameter #t))

;; Whether to show window title bars and close/minimize buttons
(define heks-linux-client-side-decorations?
  (make-parameter #t))

;; Whether to use blur effects
(define heks-linux-blur?
  (make-parameter #t))

;; "natural" scrolling: content follows the fingers on a
;; touchpad and the wheel direction is inverted for mice.
(define heks-linux-natural-scroll?
  (make-parameter #f))

;; The mouse cursor, in logical pixels.  One number for the whole session: the
;; compositor draws the cursor it is given and every client that draws its own
;; reads the same size, so a pointer does not change shape crossing a window
;; border.  Logical pixels are the point of it - the compositor scales a cursor
;; with the output it is drawn on, so a HiDPI screen and a scaled output need no
;; second number here, and one that had been multiplied by the scale would come
;; out twice as large.  32 is a third larger than the 24 every toolkit defaults
;; to, which is the size that reads across a desk; 24 is the number to ask for
;; in local settings when it does not.
(define heks-linux-cursor-size
  (make-parameter 32))

;; --- Which windows open how --------------------------------------------
;;
;; The compositors render these lists as window rules: Niri reads them as
;; @code{window-rule} nodes, and LabWC reads the same ids as @code{windowRule}
;; elements.  One list per answer, because two sessions that disagreed about
;; which application opens wide would be two desktops wearing one name.
;;
;; An entry is the application id as the compositor sees it - for a Flatpak that
;; is the app id, because a sandboxed window announces its sandbox id on
;; Wayland and not the command that started it.  Both spellings of a program
;; that ships as a distribution package and as a Flatpak are listed for that
;; reason.  Emptying a list is how a machine says it does not want that rule at
;; all.

;; The whole width of the output, with the bar still drawing over it: browsers,
;; the video tools whose timeline is the window, and the 3D and vector canvases
;; that are read at the size of the screen.
(define heks-linux-maximized-apps
  (make-parameter '("google-chrome"
                    "chromium"
                    "firefox"
                    "org.mozilla.firefox"
                    "mpv"
                    "vlc"
                    "org.kde.kdenlive"
                    "com.obsproject.Studio"
                    "obs"
                    "blender"
                    "org.gnome.Nautilus"
                    "nautilus"
                    "com.spotify.Client"
                    "org.signal.Signal"
                    "org.gimp.GIMP"
                    "org.inkscape.Inkscape"
                    "org.remmina.Remmina")))

;; Empty on purpose: fullscreen covers the bar as well as the desktop, and
;; nothing this configuration installs is worth hiding the bar for.  Adding an
;; id here - a game, a player watched full screen - is how a machine says it
;; wants one window to itself.
(define heks-linux-fullscreen-apps
  (make-parameter '()))

;; Dialogs and small utilities.  Tiled, a mixer becomes a column-shaped window
;; the height of the screen and the work it was opened to change is pushed off
;; to the side; floating, it sits over the window it is about.  A stacking
;; compositor floats everything, so it has nothing to do with this list.
(define heks-linux-floating-apps
  (make-parameter '("pavucontrol"
                    "org.gnome.Calculator"
                    "nm-connection-editor"
                    ;; The display studio is a window about the whole desk: as a
                    ;; tile it squeezes the layout whose arrangement it is
                    ;; showing, and it is closed as soon as Apply is kept.
                    "vindauga")))

;; Windows that should not be in a picture of the desktop, or in the window
;; list a bar keeps.  A screenshot is taken to be shown to someone, and the
;; vault is the one window on the desktop whose contents are nobody else's
;; business.
(define heks-linux-private-apps
  (make-parameter '("1password"
                    "com.onepassword.OnePassword"
                    "org.keepassxc.KeePassXC")))

;; The local model's retrieval: how many corpus sections an answer reads, and
;; how many bytes of them fit in the prompt.  Both are numbers a machine changes
;; in local-settings.scm - a small model wants fewer sections, a larger context
;; wants more bytes - rather than constants only the tree can change.
(define heks-linux-model-sections
  (make-parameter 6))

(define heks-linux-model-context-bytes
  (make-parameter 8192))

(load-local-overrides '(heks-linux user-settings)
                      'local-settings)
