;;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (maak)
  #:export (agents api-docs-directory apply-dconf-settings audit
                   backup-codeberg check-formatting check-updates ci
                   codeberg-api-url codeberg-copy-argv codeberg-copy-repositories
                   codeberg-credentials! codeberg-json->scm codeberg-repository-page
                   codeberg-repository-row codeberg-repository-rows codeberg-token
                   collection-debs-built? collection-debs-current?
                   collection-packages-built? collection-packages-current? compile
                   coverage-report deb-build
                   deb-changelog-version deb-template-packages default deploy
                   describe diagrams docs docs-keybindings docs-surfaces doctor
                   fetch-skill
                   elevation-ask! elevation-asks? elevation-keep-alive
                   elevation-refresh-seconds elevation-valid?
                   with-elevation-asked
                   first-existing-file fmt gc-flatpak gc-guix gc-nix gc-snapshots
                   guix-pull home-reconfigure image image-build-space-adequate?
                   images
                   image-build-tooling-installed? image-build-tooling-required!
                   image-check image-clean image-clean-script
                   image-debian image-debian-check image-doctor
                   image-debian-render image-leftover-mounts? image-render
                   install-apt install-apps install-auga-lens install-balkr
                   install-bash-bridge
                   install-agents
                   install-btop
                   install-capture
                   install-collection
                   install-containers-config
                   install-dconf install-distrobox install-eca install-emacs
                   rebuild-emacs reinstall-emacs uninstall-emacs emacs-status
                   install-emacs-bridge
                   install-fastfetch install-flatpak
                   install-flatpak-overrides install-fontconfig
                   install-font-files install-gagn
                   install-git install-gna install-gtk install-heks-tools
                   install-sandbox
                   install-hittir install-home-config install-welcome
                   install-icon-files install-image-tools install-kitty
                   install-kotlin-lsp install-kveld install-labwc install-lambdock
                   install-layer-shell
                   install-locale install-loka install-mime install-model
                   install-model-weights
                   install-niri
                   install-nix-packages
                   install-polkit
                   install-rmpc install-shell-emacs install-skyla install-ssh
                   install-snapshots
                   install-upgrade
                   install-tela-icons
                   install-theme install-unsloth install-vindauga install-vm-guest
                   install-wallpaper-files install-wallpapers install-xbps
                   lint
                   nix-argv palette-reload-commands pins pins-check pins-update
                   profile pulled-guix reconfigure record-demo release
                   versions versions-check versions-update
                   reload-palette-surfaces render-configs repl
                   run-heks-command run-heks-expression
                   run-heks-install-config-script run-heks-install-config-scripts
                   slurp spec-name? spec-names surfaces
                   system-reconfigure
                   template-field test test-spec thermal
                   time-machine-manifest-container-shell update update-apt
                   update-flatpak update-guix update-nix update-xbps
                   users users-check validate website xbps-build
                   xbps-package-built? xbps-template-packages)
  #:declarative? #t
  #:use-module (maak maak)
  ;; A release finds a version by a pattern rather than by a
  ;; line number.
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module ((ice-9 rdelim) #:select (read-line))
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 threads)
  #:use-module (ice-9 time)
  ;; `string-drop-right' names each rendered diagram after its source, and the
  ;; three below read a package's version out of a template and a changelog, and
  ;; an escalation command out of its own words.
  #:use-module ((srfi srfi-13) #:select (string-drop-right string-prefix?
                                                           string-suffix?
                                                           string-trim-both))
  #:use-module (srfi srfi-1))

;; `nix profile' and the flake are Nix's experimental commands, and they are off
;; on a machine whose /etc/nix/nix.conf does not name them.  Every task here
;; that talks to Nix builds an argv with this, so the flags travel with the
;; command instead of depending on that file.  (heks-linux packages nix) builds
;; the same vector for the tasks that run through the pinned shell; maak is
;; loaded by the task runner, which has no (heks-linux ...) on its load path.
(define (nix-argv . args)
  "Return the argv that runs nix with flakes enabled, followed by ARGS."
  (append (list "nix" "--extra-experimental-features" "nix-command flakes")
          args))

;;; ====== Certificate store ======

;;; Guix links its Git support against OpenSSL, whose compiled-in trust store
;;; is its own store directory and therefore empty; libgit2 then falls back to
;;; /etc/ssl/certs/ca-certificates.crt, which a distribution that keeps its
;;; bundle somewhere else does not have.  Without a bundle every channel fetch
;;; fails with "Git-fout: the SSL certificate is invalid" before a single object
;;; moves, which reads like a network problem rather than a missing CA file, and
;;; it is what `guix time-machine --channels=channels.scm' -- and with it every
;;; task below that runs in the pinned manifest shell -- reported.
;;;
;;; Point the environment at whichever bundle this machine has: SSL_CERT_FILE is
;;; what OpenSSL and libgit2 read, GIT_SSL_CAINFO what a plain `git' reads.  An
;;; SSL_CERT_FILE already set wins, so a machine with its own bundle keeps it.
(define ca-bundle-candidates
  '("/etc/ssl/certs/ca-certificates.crt" "/etc/ssl/ca-bundle.pem"
    "/etc/pki/tls/certs/ca-bundle.crt" "/etc/ssl/cert.pem"))

(define (first-existing-file files)
  "Return the first of FILES that exists, or #f."
  (cond
    [(null? files)
     #f]
    [(file-exists? (car files))
     (car files)]
    [else (first-existing-file (cdr files))]))

(let ((bundle (or (getenv "SSL_CERT_FILE")
                (first-existing-file ca-bundle-candidates))))
  (when bundle
    (setenv "SSL_CERT_FILE" bundle)
    (setenv "GIT_SSL_CAINFO" bundle)))

;;; ====== Character encoding ======

;;; A machine whose glibc cannot resolve the locale its profile names - a Guix
;;; profile that exports GUIX_LOCPATH to a directory holding no locales - leaves
;;; Guile on ANSI_X3.4-1968.  Every file such a task reads or writes, and every
;;; argv it passes on, then carries a `?' for each byte of a character outside
;;; ASCII, and `maak release' finds no notes because NEWS.org's em dash was read
;;; as one.  C.UTF-8 is compiled into glibc rather than looked up on disk, so it
;;; answers on every machine this tree runs on.  LC_CTYPE alone: the encoding is
;;; what is missing, and the session's language and collation are the session's.
;;; A machine that resolved its own locale keeps it, and a glibc too old to know
;;; C.UTF-8 answers #f and keeps the locale it had.
(unless (string=? (or (fluid-ref %default-port-encoding) "") "UTF-8")
  (setlocale LC_CTYPE "C.UTF-8"))

;;; ====== Maak constants ======

;;; The URL for the CSS style-sheet used to style API documentation.
(define api-docs-css-url
  "https://jointhefreeworld.org/static/css/jointhefreeworld.css")

;;; The path to the directory where the API documentation will be deployed.
(define deploy-api-docs-dir
  "/srv/http/jointhefreeworld.org")

;;; Where the website is published.  The directory is served at its own path, so
;;; the manual is read at https://jointhefreeworld.org/heks-linux/ - beside the
;;; reference at /api-docs/heks-linux/ rather than in place of it.
(define deploy-website-dir
  "/srv/http/jointhefreeworld.org/heks-linux")

;;; The name of the project, represented as a symbol.
(define project-name
  'heks-linux)

;;; The home directory, resolved once.  The file helpers run their program
;;; without a shell, so a `~' left in a path would be a literal directory name;
;;; every path below is written from this instead.
(define home
  (home-dir))

;;; ====== Maak tasks ======

(define* (run-heks-install-config-script func
                                         #:key (mod #f)
                                         (config-suffix? #t) verbose?)
  "Render one surface in the pinned shell, by naming its install function.

FUNC is the module, or the function inside MOD when one is given; a surface
whose installer is not called `install-FUNC-config' passes
@code{#:config-suffix? #f}."
  (let ((expr (~ "'((@(heks-linux ~a) install-~a~a))'"
                 (if mod mod func) func
                 (if config-suffix? "-config" ""))))
    (time-machine-manifest-shell (list "guile" "-L" "./src" "-c" expr)
                                 #:verbose? verbose?)))

;;; The surfaces whose contents embed palette colours, as (module function) pairs
;;; naming each `install-FUNCTION-config'.
;;;
;;; The GTK surfaces are listed apart from the rest because they are written as a
;;; pass of their own, with the dconf keys applied in between.  See
;;; `render-configs' for why that split is what makes the icons follow a switch.
(define theme-gtk-surfaces
  '((gtk gtk3)
    (gtk gtk4)
    (gtk gtk-dconf)))

(define theme-other-surfaces
  '((dconf dconf)
    (niri niri)
    ;; The bar, the cards, the notification daemon, the launcher, the night
    ;; light, the lock screen, the welcome screen and the wallpaper engine are
    ;; eight programs now, each with its own settings file, and the overlays are
    ;; the ninth: a lens, a zoom, a picker, a key HUD and a volume card in one.
    (auga-lens auga-lens)
    (balkr balkr)
    (gagn gagn)
    (gna gna)
    (welcome welcome)
    (hittir hittir)
    (kveld kveld)
    (loka loka)
    (skyla skyla)
    ;; The display studio is a window rather than a drawn surface, but the
    ;; theme and the accent it opens with are the palette's: a studio in
    ;; yesterday's accent beside a bar in today's is two machines.
    (vindauga vindauga)
    ;; The palette picker is a program, not a configuration, but its swatch
    ;; table and its cache signature are palette colours: a switch has to
    ;; rewrite it or the first card in the list would be painted in the palette
    ;; being left.
    (palette-picker palette-picker)
    (kitty kitty)
    (btop btop)
    (lambdock lambdock)
    ;; The floating session's decorations are palette colours too, so a
    ;; switch that leaves LabWC on yesterday's accent is a half switch.
    (labwc labwc)
    (wallpaper wallpaper)
    ;; The bar, the launcher and the notifications a machine without the
    ;; collection draws with.  They are palette colours like every surface
    ;; above, and a switch that rewrote them only on the next full reconfigure
    ;; left a desktop in two palettes at once.
    (waybar waybar)
    (rofi rofi)
    (mako mako)
    ;; The player is a terminal surface with a palette of its own: its theme
    ;; file embeds the accent and the panel colours the same way Kitty's does.
    (rmpc rmpc)
    ;; The bridge is how Emacs learns the theme and the fonts.  It belongs here
    ;; because a palette switch that repaints the desktop and leaves Emacs
    ;; reading yesterday's file is a switch that only half happened.
    (bridges heks-linux-to-emacs-bridge)))

;;; Every surface a palette switch re-renders, in the order it is written.
(define theme-surfaces
  (append theme-gtk-surfaces theme-other-surfaces))

;;; The files a home reconfigure writes that a palette does not touch.  Together
;;; with `theme-surfaces' this is the whole of `maak home-reconfigure'.
;;; The session's own two files - the portal's back ends and the PATH - and the
;;; surfaces the palette does not colour: the capture tools, the editor's
;;; configuration, git, SSH, the fetch banner and the container registries.
;;; Waybar, Rofi, Mako and rmpc used to be here and are in `theme-surfaces'
;;; instead: their files embed palette colours, so a switch has to write them.
(define home-surfaces
  '((agents heks-agent)
    (sandbox sandbox)
    (capture capture)
    (eca eca)
    ;; The local model's program: a launcher, rendered with the rest of the
    ;; dotfiles.  The runner it starts is a download of its own and
    ;; `maak install-model' is the only task that fetches it.
    (model model)
    (git git)
    (session session)
    ;; The session's way out: `heks-power' is a program rather than a file, and
    ;; it is here because every menu that ends a session runs it.
    (services power)
    (ssh ssh)
    ;; The association database: which program a page, a file, a picture and a
    ;; video are handed to.  It is not a palette surface - a colour has no
    ;; business in a MIME type - and it is rendered with the rest of the dotfiles
    ;; because a reconfigure is what puts a machine back in the state the tree
    ;; describes.
    (mime mime)
    (fastfetch fastfetch)
    (fontconfig fontconfig)
    (containers containers-registries)
    (containers containers-policy)
    (distrobox distrobox)
    (bridges heks-linux-to-bash-bridge)))

(define (surface-calls surfaces)
  "Return the Scheme calls that render @var{surfaces}, one per line.

@var{surfaces} is a list of @code{(module function)} pairs, each naming the
@code{install-FUNCTION-config} procedure of that module."
  (string-join (map (lambda (surface)
                      (format #f
                              "((@(heks-linux ~a) install-~a-config))"
                              (car surface)
                              (cadr surface)))
                    surfaces)
               "\n       "))

(define* (run-heks-install-config-scripts surfaces
                                          #:key verbose?)
  "Render every surface in @var{surfaces} inside one Guile process.

@var{surfaces} is a list of @code{(module function)} pairs, each naming the
@code{install-FUNCTION-config} procedure of that module.  Entering the pinned
manifest shell once for thirteen files is what makes a palette switch feel like
a click; entering it thirteen times is what made it feel like a build."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     (format #f "'(begin ~a)'"
                                             (surface-calls surfaces)))
                               #:verbose? verbose?))

(define (dconf-writer-paths)
  "Return the two generated dconf writers, by absolute path.

They are named rather than run here so that a render can call them from inside
its own Guile process, between the GTK files and the surfaces that reload
themselves - the order `render-configs' documents."
  (map (lambda (name) (~ "~a/.local/bin/~a" home name))
       '("write-gtk-dconf-settings" "write-heks-linux-dconf-settings")))

(define* (render-configs-expression surfaces #:key locale?)
  "Return the expression `render-configs' hands Guile.

@var{surfaces} is every surface to render, as @code{(module function)} pairs:
the GTK ones first, the dconf writers between the passes, the rest after them.
@var{locale?} puts the translation catalogues first in the same process.

The dconf writers are passed as @code{#:scripts}.  @code{render-configs!} takes
them by keyword, and a third positional list is what Guile reads as a keyword -
the shape this expression had, and every @command{maak home-reconfigure} died in
@code{render-configs!} with @samp{Invalid keyword: (...)} before a single file
was written."
  (format #f
          "(begin ~a ((@(heks-linux prelude) render-configs!) (quote ~s) (quote ~s) ~
#:scripts (list ~a)))"
          (if locale?
            "((@(heks-linux prelude) install-locale-catalogue))"
            "")
          theme-gtk-surfaces
          (lset-difference equal? surfaces theme-gtk-surfaces)
          (string-join (map (lambda (path) (format #f "~s" path))
                            (dconf-writer-paths))
                       " ")))

(define* (render-configs surfaces
                         #:key verbose? locale?)
  "Render @var{surfaces}, with the GTK pass and its dconf keys first.

@var{surfaces} is every surface to write, as @code{(module function)} pairs; the
GTK ones are rendered first and skipped in the second pass, so a caller can pass
the whole list it has - @code{theme-surfaces}, or that plus
@code{home-surfaces}.

The order is not cosmetic.  GTK is where the icon theme comes from, and a
running surface rebuilds itself when its own file is rewritten - lambdock
re-resolves every launcher icon about 150ms after its settings file changes.  A
switch that rewrote the dock in the same pass as everything else applied the
dconf keys seconds later, so the dock rebuilt its launchers from the icon theme
of the palette being *left* and kept them until the next switch.  Writing the
GTK files first, applying dconf, and only then rewriting the surfaces that
reload themselves is what makes the icons follow the palette.

The order is one process.  It used to be two - a crossing into the pinned shell
for the GTK files, the dconf writers from here, and a second crossing for the
rest - and a crossing costs as much as the twelve files it renders.  So the three
steps are one expression, and the dconf writers are called from inside it.

@var{locale?} puts the translation catalogues first in that expression, which is
where a reconfigure needs them: the prose is translated when it is rendered, so a
session that wants Dutch needs the Dutch @file{.mo} on disk before the first file
is written.  It is the same process as the render rather than a crossing of its
own.

The three steps are one transaction: @code{(heks-linux prelude)}'s
@code{render-configs!} renders both passes into a scratch tree and asks each
changed file's own reader before it writes the first of them, so a surface that
raises leaves the machine as it was rather than with the seven files before it
written and the session reloaded into them.  The files it then writes are the
same ones, in the same order - GTK, the dconf writers, the rest."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         (format #f "'~a'" (render-configs-expression surfaces #:locale? locale?)))
   #:verbose? verbose?))

(define (apply-dconf-settings)
  "Write the GTK and Heks Linux dconf keys from the current settings.

Both writers are generated scripts, and both are called by absolute path rather
than by name: a palette picker started from a session whose PATH has no
@file{~/.local/bin} would miss them, and `#:allow-failure?' swallows that
silently.  A switch that repaints every dotfile and leaves the icon theme where
it was is exactly what that looked like from the outside."
  (for-each (lambda (path)
              (run (list path) #:allow-failure? #t #:verbose? #t))
            (dconf-writer-paths)))

;;; A render is followed by a signal to the two surfaces that do not read their
;;; file back.  It is not `reload-surfaces' back: Niri reloads its KDL when it is
;;; written, and each of the collection's programs watches its own settings file
;;; and applies a save without a signal - a signal to those would be a second,
;;; worse answer to a question they already answer.  Waybar
;;; and mako keep the configuration they started with, so a palette switch that
;;; wrote their files and told nobody left the bar in the palette being left.

(define (palette-reload-commands)
  "Return the argv lists that make a surface re-read the file just written.

Waybar takes @code{SIGUSR2} and mako has @code{makoctl reload}; both are
best-effort, because a machine may not be running either and a switch must not
fail for that.

The commands are named as arguments rather than as one shell line: nothing here
came from input, and an argv survives a path with a space in it."
  (list (list "pkill" "-USR2" "-x" "waybar")
        (list "makoctl" "reload")))

(define (reload-palette-surfaces)
  "Tell the surfaces that do not watch their own file to read it again.

A missing program and a program that is not running are the same answer here:
nothing to reload."
  (for-each (lambda (argv)
              (catch #t
                     (lambda ()
                       (run argv #:allow-failure? #t #:verbose? #t))
                     (lambda (key . args) #f)))
            (palette-reload-commands)))

(define (compile)
  "Compile the project's source that is out of date, in parallel workers.

A compile used to be a single @code{guild compile} over the whole tree, and it
was the slowest step of a reconfigure, ahead of rendering everything the
reconfigure writes.  Every file goes through a compiler that parses it and its
imports from scratch - work that splits cleanly - so the files are cut into
groups and compiled side by side, and the task fails if any worker did.

All of it is @code{(heks-linux compile)}'s: which files are out of date, the
groups, the workers, and the merge of the caches they wrote.  No shell string is
built here, and the question of what to compile is asked inside the shell that
does the compiling - which is the only place that can answer it, because a cache
is laid out per ABI and this process's Guile is not the compiler's.

It asks for the render shell, not the development one: what compiling needs is
the compiler and the libraries the modules import, and see
@file{manifest-render.scm} for why the difference matters to a machine that is
rendering its own home."
  (time-machine-render-shell
   (list "guile" "--no-auto-compile" "-L" "./src" "-c"
         "((@ (heks-linux compile) main) (command-line))")))

;; The shell a render runs in.  Named rather than spelled at each call site, so
;; the spec can read which manifest a render asks for; see
;; @file{manifest-render.scm} for what is in it and what is deliberately not.
(define render-manifest
  (make-parameter "manifest-render.scm"))

(define* (time-machine-render-shell cmd-parts #:key (verbose? #f))
  "Run @var{cmd-parts} in the pinned render shell.

The pin is the project's own @file{channels.scm}, and the manifest is
@code{render-manifest}: the compiler, the modules' libraries and @command{msgfmt},
not the test suite and the editor.

@var{cmd-parts} is an argv - a program and one string per argument - and it
reaches @command{guix} as an argv rather than as a joined line, so a caller can
pass a list of file names without any of them being re-read by a shell.  That is
what makes it the right way to run a program of this tree: the compile hands over
the files it found, and a path with a space in it is still one argument."
  (run (append (list "guix" "time-machine" "--channels=channels.scm" "--"
                     "shell" "-m" (render-manifest) "--")
               cmd-parts)
       #:verbose? verbose?))

;;; Run @var{cmd-parts} in the pinned manifest shell, but inside a Guix
;;; container.  A plain `guix shell' (even with --pure) inherits the caller's
;;; $HOME and $XDG_CONFIG_HOME, so loading a config module at test time would
;;; read the developer's ~/.config/heks-linux/local-settings.scm and make the
;;; suite depend on host state.  The container gives the tests a private /home
;;; and /tmp, so they run the same way on any machine.
;;;
;;; @var{container?} @code{#f} is for a caller that is already isolated: a
;;; Byggsteg job is itself a container, a second user namespace cannot be
;;; created inside the first, and asking for one there fails in
;;; `call-with-container' before a single test runs -- which is what every
;;; pipeline run of this configuration did until `maak ci' existed.  The private
;;; home the container was providing is kept by hand, so what it was protecting
;;; still holds.
(define* (time-machine-manifest-container-shell cmd-parts
                                                #:key (verbose? #f)
                                                (channels "channels.scm")
                                                (manifest "manifest.scm")
                                                (container? #t))
  "Run CMD-PARTS in the pinned manifest shell, or in its container.

@code{#:container? #f} is for a task a pipeline already runs inside a
namespace: the same toolchain, without a second user namespace to fail in."
  ;; The manifest-shell helpers have no `--container' option, so the pinned
  ;; `guix time-machine' line is built here: `time-machine' prepends the pin
  ;; and takes the rest of the command as argv.
  (if container?
    (time-machine (append (list "shell" "-m" manifest "--container" "--"
                                "env" "XDG_DATA_HOME=/tmp")
                          cmd-parts)
                  #:channels channels
                  #:verbose? verbose?)
    (time-machine (append (list "shell" "-m" manifest "--"
                                "env" "HOME=/tmp" "XDG_CONFIG_HOME=/tmp"
                                "XDG_DATA_HOME=/tmp")
                          cmd-parts)
                  #:channels channels
                  #:verbose? verbose?)))

(define (deb-build)
  "Build the collection's Debian packages into `dist/deb'.

The collection's programs and Maak are programs of their own, and this
repository carries their Debian packaging under `packaging/debian/'.  This task
fetches the release each one's Void template names - the same version, the same
archive, the same SHA-256 - drops that packaging into the unpacked tree and runs
`dpkg-buildpackage'.  What comes out is one .deb per program, which
`maak install-collection' installs and `maak image-debian' puts on the medium.

It runs on Debian, because that is what builds a .deb: the toolchain and the
machine's own build dependencies have to be there, and the collection's own
libraries are not one of them - this task builds those from the same batch, so a
control file that names them is answered here rather than asked of the machine.
On Void the same programs come from `maak xbps-build'."
  (run-heks-expression
   "'((@ (heks-linux packages collection) build-debs))'"))

(define (install-collection)
  "Install the collection's desktop programs from the packages built here.

The bar, the cards, the notification daemon, the launcher, the night light, the
lock screen, the wallpaper engine and Lambdock are what a session
needs and what no distribution repository
carries, so they are this repository's packages rather than a store's: build
them with `maak xbps-build' on Void or `maak deb-build' on Debian, and this task
installs what was built with the machine's own manager - xbps or apt - which is
what makes them upgraded, removed and audited like everything else on the
machine.

Maak itself is packaged too and is not installed here: a machine that is running
this task already has a runner, and a second copy from a package is a second
version to keep in step."
  (run-heks-expression
   "'((@ (heks-linux packages collection) install-collection))'"))

(define (install-lambdock)
  "Install the dock from its package, then render its configuration.

Lambdock is one of the collection's three programs, so it is installed the way
the other two are: as a package this repository builds - `maak xbps-build' on
Void, `maak deb-build' on Debian - and installed by `maak install-collection'.
No store is involved, and `maak update-xbps' or `maak update-apt' is what moves
it with the rest of the machine.

Its configuration is what this renders - ~/.config/lambdock/settings.scm and
styles.css, both read by the running dock."
  (install-collection)
  (mkdir-p (~ "~a/.config/lambdock" home))
  (run-heks-install-config-script 'lambdock))

(define (install-capture)
  "Install the capture program, then check what it needs is present.

The program is only half of it: grim and slurp take the picture, the recorders
encode it and satty, swappy, gifsicle and ffmpeg change what came out.  The
check prints what is missing and where it comes from, so a fresh machine is told
what to install instead of failing the first time a key is pressed."
  (mkdir-p (~ "~a/.local/bin" home))
  (run-heks-install-config-script 'capture)
  (run (list (~ "~a/.local/bin/heks-capture" home) "doctor")
       #:allow-failure? #t
       #:verbose? #t))

(define (record-demo)
  "Record the demo GIF from the running session into `dist/heks-demo.gif'.

The tour is @code{(heks-linux record-demo)}'s - the program
@code{maak install-heks-tools} also installs as @command{heks-record-demo} - so
the task and the command are one program.  It needs a running session, so this is
a convenience rather than part of a build; run the program itself for its flags:
@option{--dry-run} prints the tour and its beats without touching the screen,
@option{--rehearse} walks the tour without recording, and @option{--from}
re-encodes a clip you kept.  @file{HACKING.org} has the rest."
  (mkdir-p "dist")
  ;; --small: the README loads this file inline, so the encode is the capture
  ;; program's 640 px, 12 fps preset; the program's own default is that preset.
  (run-heks-command "record-demo"
                    '("--small" "--output" "dist/heks-demo.gif")))

(define (thermal . args)
  "Measure temperature under a load that is the same load every time.

Runs @file{scripts/thermal-bench.scm}: a fixed idle phase, then
@command{stress-ng} on every core with its work method pinned, sampling each
hwmon sensor once a second.  The run is written to
@file{~/.local/share/heks-linux/thermal/<label>} as @file{samples.csv} and
@file{summary.txt}, and the summary reports what the machine settled at - the
last quarter of the load - rather than the coolest or the hottest moment.

This is the task to run before and after a repaste, a new cooler or a fan curve:
the same load from the same starting point on the same number of workers, so two
summaries differ only in how well the machine sheds heat.

Arguments go to the script - @code{maak thermal -- --minutes 20 --label
after} - and @command{scripts/thermal-bench.scm --help} lists them.  One
thing no run can see is the room temperature, so keep the room the same and put
the ambient next to the label."
  (run (append (list "guile" "--no-auto-compile" "scripts/thermal-bench.scm")
               args)
       #:verbose? #t))

(define (install-niri)
  "Install Niri config files."
  (mkdir-p (~ "~a/.config/niri" home))
  (run-heks-install-config-script 'niri))

(define (install-auga-lens)
  "Install the overlays' configuration: the lens, the zoom, the key HUD and the
volume card."
  (mkdir-p (~ "~a/.config/auga-lens" home))
  (run-heks-install-config-script 'auga-lens))

(define (install-balkr)
  "Install the bar's configuration."
  (mkdir-p (~ "~a/.config/balkr" home))
  (run-heks-install-config-script 'balkr))

(define (install-gagn)
  "Install the desktop cards' configuration."
  (mkdir-p (~ "~a/.config/gagn" home))
  (run-heks-install-config-script 'gagn))

(define (install-gna)
  "Install the notification daemon's configuration."
  (mkdir-p (~ "~a/.config/gna" home))
  (run-heks-install-config-script 'gna))

(define (install-welcome)
  "Install the welcome screen's configuration, and read it back with heill.

heill is the program that draws this file, and `--check-config' is it saying what
a card cannot draw: a row with neither a command nor an address, an address with
no scheme, a key the settings language does not have.  Those are findings this
renderer cannot make about its own output - it wrote the file rather than read
it - and a machine override is where they happen, which is why the check runs
here: the moment somebody edited one and wants to know whether it reads.

A machine without heill is neither checked nor complained about.  The screen is
a package of the collection, and a checkout that has not built it still renders
the file the medium carries."
  (mkdir-p (~ "~a/.config/heill" home))
  (run-heks-install-config-script 'welcome)
  (when (command-on-path? "heill" (getenv "PATH"))
    (run (list "heill" "--check-config" "--config"
               (~ "~a/.config/heill/settings.scm" home))
         #:verbose? #t)))

(define (install-hittir)
  "Install the launcher's configuration."
  (mkdir-p (~ "~a/.config/hittir" home))
  (run-heks-install-config-script 'hittir))

(define (install-kveld)
  "Install the night light's configuration."
  (mkdir-p (~ "~a/.config/kveld" home))
  (run-heks-install-config-script 'kveld))

(define (install-loka)
  "Install the lock screen's configuration."
  (mkdir-p (~ "~a/.config/loka" home))
  (run-heks-install-config-script 'loka))

(define (install-skyla)
  "Install the wallpaper engine's configuration."
  (mkdir-p (~ "~a/.config/skyla" home))
  (run-heks-install-config-script 'skyla))

(define (install-vindauga)
  "Install the display studio's configuration.

The studio is opened from @kbd{Mod+Shift+P} in the tiling session, from
@kbd{W-S-p} in the floating one, and from the bar's monitor mark; what this
renders is the file it reads when it opens - the theme, the accent, snapping and
the countdown that puts an unkept arrangement back.  The arrangement itself is
not a configuration file this project can know: it names connectors, and
`vindauga dump` writes the one on screen as a profile to paste in."
  (mkdir-p (~ "~a/.config/vindauga" home))
  (run-heks-install-config-script 'vindauga))

(define (install-rmpc)
  "Install RMPC config files."
  (mkdir-p (~ "~a/.config/rmpc" home))
  (run-heks-install-config-script 'rmpc))

(define (install-kitty)
  "Install Kitty config files."
  (mkdir-p (~ "~a/.config/kitty" home))
  (run-heks-install-config-script 'kitty))

(define (install-eca)
  "Install ECA for the terminal: the shared configuration and the client.

ECA is the chat heks-emacs runs; `eca-cli' is the same assistant in a terminal,
so both read the one =~/.config/eca/config.json= this renders.  The client is a
self-contained release binary in =~/.local/bin=, left alone when it already
reports the pinned version - which is why a home reconfigure renders the config
and this task is the one that downloads."
  (run-heks-install-config-script 'eca
                                  #:config-suffix? #f
                                  #:verbose? #t))

(define (install-unsloth)
  "Install Unsloth Desktop, the local-model window no catalog carries.

The release is the project's own AppImage, pinned and digest-checked in
=(heks-linux unsloth)=.  It is a task of its own for the same reason
=install-eca= is: the download is 170 MB, so a home reconfigure renders the rest
of the desktop and leaves this to the person who asked for it.  A machine
already at the pin fetches nothing."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@(heks-linux unsloth) install-unsloth-desktop))'")
   #:verbose? #t))

(define (install-model)
  "Install the local model: llama.cpp's `llama-server`, the program, and weights.

The runner is the release tree in =(heks-linux model)=, checked against its
SHA-256 and unpacked under =~/.local/share/heks-linux/model/runner=, with a
wrapper in =~/.local/bin=.  The weights of the tier `heks-model doctor`
recommends for this machine are fetched beside it, and
=maak install-model-weights -- --tier NAME= installs another tier instead.  It
is a task of its own for the same reason =install-unsloth= is: a home
reconfigure renders =heks-model= and downloads nothing, and a machine already at
the pins fetches nothing."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@(heks-linux model) install-model))'")
   #:verbose? #t))

(define (install-model-weights . args)
  "Install the local model's weights for one tier, pinned and digest-checked.

The tier is =--tier NAME= after =--= (=small=, =default= or =large=), or the
tier this machine's RAM and GPU can hold when none is named: =maak
install-model-weights -- --tier default=.  The file lands under
=~/.local/share/heks-linux/model/= with a stamp beside it, and a second run
fetches nothing.  A digest that does not match fails the task and leaves no
file; a machine with no room is told so, with the number, before anything is
fetched.  The runner is =maak install-model=."
  (let ((tier (let loop ((rest args))
                (cond
                  [(null? rest) (if (pair? args) (car args) "")]
                  [(string=? (car rest) "--tier")
                   (if (pair? (cdr rest)) (cadr rest) "")]
                  [else (loop (cdr rest))]))))
    (time-machine-manifest-shell
     (list "guile" "-L" "./src" "-c"
           (format #f "'((@(heks-linux model) install-model-weights) ~s)'"
                   tier))
     #:verbose? #t)))

(define (install-sandbox)
  "Render the sandbox runner from the profiles this machine declares.

The runner is a program and not a configuration file: =heks-sandbox PROFILE=
starts a program with the grants its profile names, and =heks-sandbox --list=
prints the profiles.  A machine that declares none gets a runner that lists
none and starts nothing - nothing is sandboxed behind a person's back - and the
profiles come from =$XDG_CONFIG_HOME/heks-linux/sandbox-settings.scm=."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@(heks-linux sandbox) install-sandbox))'")
   #:verbose? #t))

(define (install-agents)
  "Install every assistant the machine declares, through its own installer.

The table in =src/heks-linux/agents.scm= is the whole list: a machine that
declares no agents installs none, and a second agent is a record there plus its
own settings module - nothing here changes.  The menu the key opens is rendered
by =maak home-reconfigure= with the rest of the dotfiles."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@(heks-linux agents) install-agents))'")
   #:verbose? #t))

(define (install-btop)
  "Install Btop config files."
  (mkdir-p (~ "~a/.config/btop" home))
  (run-heks-install-config-script 'btop))

(define (install-mime)
  "Write the file type associations, `~/.config/mimeapps.list`.

The file is what `xdg-open' and every launcher read before the applications'
own MimeType lines, so this is where a double click on a page, a file, a picture
or a video is answered."
  (run-heks-install-config-script 'mime))

(define (install-git)
  "Install Git config files."
  (run-heks-install-config-script 'git))

(define (install-ssh)
  "Install the SSH config and make sure the key agent will be there.

=~/.ssh/config= is written with one Host block per machine and
=AddKeysToAgent yes=.  How the agent is provided follows the init system: under
systemd it is a user unit, enabled and started here, with
=~/.config/environment.d/10-ssh-agent.conf= exporting its socket to the session
(and =gcr-ssh-agent.socket= used when the machine has it).  Under runit there is
no per-user manager, so the session starts the agent itself and Niri's
configuration is rendered from this task too; the running session picks it up
on its next config reload.

Either way a passphrase-protected key costs one prompt instead of one per push.
A key the config names but that does not exist is reported with the =ssh-keygen=
line that makes it; keys are never generated here."
  ;; Same logger as `home-reconfigure': without it the report about a missing
  ;; key is written to a silent logger and the task looks like it did nothing.
  (setenv "SCRIBA_LOGGER" "color-console")
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c" "'((@(heks-linux ssh) install-ssh!))'")
   #:verbose? #t)
  ;; Under runit the session is what starts the agent, and the session is
  ;; Niri's configuration.  Rendering it here is what makes this task's promise
  ;; true on Void; on systemd it is the same file `maak install-niri' writes.
  (run-heks-install-config-script 'niri))

(define (install-dconf)
  "Install DConf config files."
  (run-heks-install-config-script 'dconf))

(define (install-fastfetch)
  "Install FastFetch config files."
  (mkdir-p (~ "~a/.config/fastfetch" home))
  (run-heks-install-config-script 'fastfetch))

(define (install-gtk)
  "Install GTK config files and apply them.
The three GTK surfaces of @code{theme-gtk-surfaces} are written by one Guile
process instead of three, and the dconf keys are applied straight afterwards:
the files on disk only take effect once dconf has them, and the icon theme is
one of those keys."
  (run-heks-install-config-scripts theme-gtk-surfaces
                                   #:verbose? #t)
  (apply-dconf-settings))

(define (install-fontconfig)
  "Install the font rendering rules.

This is the file that decides text is smoothed in grey, hinted lightly and left
alone by the LCD filter - the reference's rendering - rather than rendered as subpixel
text.  It sits beside the surfaces that choose fonts rather than with them: it is
read by every fontconfig client on the machine, not by one program."
  (mkdir-p (~ "~a/.config/fontconfig" home))
  (run-heks-install-config-script 'fontconfig))

;; The faces the desktop names, and the four weights of each that a document or
;; an editor actually asks for.
;;
;; (heks-linux user-settings) configures the mono, sans and serif family by name,
;; and a machine that has none of them is drawn in the distribution's default:
;; the menu bar, the launcher and the notifications in Arial, a note in Emacs in
;; whatever fontconfig answers with.  No distribution packages all three - Void
;; packages Source Serif 4 and nothing else, Debian packages none of them - so
;; they arrive from upstream into ~/.local/share/fonts, which is a directory
;; fontconfig already reads and one the medium carries into the machine it
;; installs, which is what makes them present before the first network.
;;
;; The URL names the release the files were read from and the checksum is the
;; pin: a download that does not match is not installed.  A row is (FAMILY
;; DIRECTORY URL (FILE . SHA256) ...), and the spec is what keeps the families
;; equal to the three settings.
(define desktop-font-faces
  '(("JuliaMono" "juliamono"
     "https://raw.githubusercontent.com/cormullion/juliamono/v0.63.2/"
     ("JuliaMono-Regular.ttf"
      . "40a07da0d1601215eb6b89312eb44128a3e2f36675d3e1f518264bd391fc7023")
     ("JuliaMono-Bold.ttf"
      . "a886d817cbd02fb7b646c3eb722de572bf6819ad223d66d64dbef33207964fea")
     ("JuliaMono-RegularItalic.ttf"
      . "35260252fa576b3e2ae6cda538475e6fa78a053eade7784518b53f0a5dbaa526")
     ("JuliaMono-BoldItalic.ttf"
      . "a3f09c2216eeca9d35f967fe9b096419a2f0a5da6d38280e934a708f84064cf3"))
    ("Work Sans" "work-sans"
     "https://raw.githubusercontent.com/weiweihuanghuang/Work-Sans/v2.010/fonts/static/TTF/"
     ("WorkSans-Regular.ttf"
      . "22e7f1607ebc29d03be61d893ec47dde307847eaf60fbec260e286695001982a")
     ("WorkSans-Bold.ttf"
      . "e5c36b1191be27046270da352f231fc342ad4333cfb2967f393e00d18c274cdc")
     ("WorkSans-Italic.ttf"
      . "8fcbc2499374a09594ff28ed488852191f3451ec2ef430d421ec327b3d6c15e8")
     ("WorkSans-BoldItalic.ttf"
      . "8f7b9e47221fab81026d48d1d746f3e8cbad4b045524c09645d052efd181ca19"))
    ("Source Serif 4" "source-serif-4"
     "https://raw.githubusercontent.com/adobe-fonts/source-serif/4.005R/TTF/"
     ("SourceSerif4-Regular.ttf"
      . "e5a4ee6a3d87bb9024796be390c6771e2a0eb1883dae25effaf57ca01668e24b")
     ("SourceSerif4-Bold.ttf"
      . "7cf4f4e1ad74f45058d5bc61716b82560442fbdcd9d3654d2dea96bf6c683d86")
     ("SourceSerif4-It.ttf"
      . "9d2950a8f1da66e21502c35d646a1d2148e79f9ea43fd2158cf02f5232e7f430")
     ("SourceSerif4-BoldIt.ttf"
      . "7b215b37f8873f5579f3f8d2ded3ca7c588e2f435cd996605ebfc5befe2cd5eb"))))

(define (installed-font-families)
  "Return the font families fontconfig answers on this machine.

@command{fc-list} is the only thing that knows: a face installed by a package, by
this task or by hand answers here, and that is what keeps a machine from carrying
a second copy of one it already has - a Void machine keeps its packaged Source
Serif 4 instead of growing another in its home.  The report goes to a fixed path
because the command is a literal: nothing in it is assembled from data.

A machine where the question cannot be asked answers nothing installed, so the
faces are fetched: a second copy of a face is harmless, and a desktop with none
of them is drawn in the distribution's default.  A dry run reaches the same
answer, because nothing was run to write the report."
  (let ((report "/tmp/heks-font-families.txt"))
    (when (file-exists? report) (delete-file report))
    (run (list "sh" "-c" "fc-list : family > /tmp/heks-font-families.txt")
         #:allow-failure? #t)
    (if (file-exists? report)
      (delete-duplicates
       (append-map (lambda (line) (map string-trim-both (string-split line #\,)))
                   (string-split (slurp report) #\newline)))
      '())))

(define (install-font-files)
  "Install the faces the desktop configures and no distribution carries.

Run as the account whose home keeps them: they go to
@file{~/.local/share/fonts/<face>}, which fontconfig reads for that account and
which the medium carries into the machine it installs.

A family fontconfig already answers is left alone, so nothing is fetched on a run
that finds all three installed - which is what makes the task safe on a machine
with no network, and a first boot may well be one.  A family that is downloaded
is checked against the checksum pinned in @var{desktop-font-faces} before a
single file of it is installed, so a truncated or substituted download is a
stopped run rather than a fontconfig cache built out of halves."
  (let* ((staging "/tmp/heks-fonts")
         (destination (~ "~a/.local/share/fonts" home))
         (installed (installed-font-families)))
    (delete-file-recursively staging)
    (mkdir-p staging)
    (for-each
     (lambda (face)
       (let ((family (car face))
             (directory (cadr face))
             (url (caddr face))
             (files (cdddr face)))
         (if (member family installed)
           (log-info (~ "~a is already installed: nothing to fetch" family))
           (let ((manifest (~ "~a/~a.sha256" staging directory))
                 (target (~ "~a/~a" destination directory)))
             (for-each (lambda (file)
                         (curl-download (string-append url (car file))
                                        #:output (~ "~a/~a" staging (car file))
                                        #:verbose? #t))
                       files)
             (when (file-exists? staging)
               (call-with-output-file manifest
                                      (lambda (port)
                                        (for-each (lambda (file)
                                                    (format port "~a  ~a/~a~%"
                                                            (cdr file) staging (car file)))
                                                  files))))
             (run (list "sha256sum" "--check" "--status" manifest))
             (mkdir-p target)
             (for-each
              (lambda (file)
                (run (list "install" "-m" "644"
                           (~ "~a/~a" staging (car file))
                           (~ "~a/~a" target (car file)))))
              files)
             (log-info (~ "~a is installed: ~a files" family
                          (length files)))))))
     desktop-font-faces)
    (delete-file-recursively staging)
    (run (list "fc-cache" "--force" destination))))

(define (install-flatpak)
  "Install Flatpak packages."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     "'((@(heks-linux packages flatpak) install-flatpak))'")
                               #:verbose? #t))

(define (install-flatpak-overrides)
  "Apply the per-application Flatpak permissions the settings declare.

What a program may reach is a machine's decision, so it is written in
=~/.config/heks-linux/flatpak-settings.scm= as a list of the arguments
=flatpak override= takes, and this is the task that applies it.  A machine that
declares none writes nothing; =maak install-flatpak= runs this after the
applications, so a fresh machine and a reconfigured one land in the same state."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@(heks-linux packages flatpak) install-flatpak-overrides))'")
   #:verbose? #t))

(define (gc-flatpak)
  "Garbage collection of Flatpak."
  (run (list "flatpak" "uninstall" "--unused")
       #:verbose? #t))

(define (update-flatpak)
  "Update Flatpak packages."
  (run (list "flatpak" "update" "-y")
       #:verbose? #t)
  (gc-flatpak))

(define (guix-pull)
  "Update Guix channels to the pinned ones.

channels.scm is copied to ~/.config/guix/trusted-channels.scm first.  Guix
only pulls a channel that carries an introduction if the channel is one of the
trusted ones -- those in that file, or else the channels the running guix
already has -- and without it the first pull after a channel is added warns
that the channel is not trusted."
  (run (list "install"
             "-D"
             "-m"
             "644"
             "channels.scm"
             (~ "~a/.config/guix/trusted-channels.scm" home))
       #:verbose? #t)
  (run (list "guix" "pull" "--channels=channels.scm")
       #:verbose? #t)
  ;; `hash' is a shell builtin -- there is no program to run -- so this line
  ;; keeps its shell.
  ($ '("hash guix")
     #:verbose? #t))

(define (update-guix)
  "Update Guix packages.

The upgrade runs through @code{pulled-guix}, not through whatever @code{guix} is
first on @file{PATH}.  On a foreign distribution that is the installer's guix,
which knows only the default channels: asked to upgrade, it answers that the
packages the profile holds from the jointhefreeworld channel no longer exist and
upgrades nothing that comes from it - the collection this configuration is
built from.  The pull still uses PATH's guix, because pulling is what writes the
profile that @code{pulled-guix} then names."
  (guix-pull)
  (run (list (pulled-guix) "upgrade")
       #:verbose? #t)
  (gc-guix))

(define (gc-guix)
  "Garbage collection of Guix."
  (run (list "guix" "gc")
       #:verbose? #t))

(define (install-xbps)
  "Install Heks Linux system XBPS packages (Void Linux)."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     "'((@(heks-linux packages xbps) install-xbps))'")
                               #:verbose? #t))

(define (install-polkit)
  "Install the polkit rule that lets the administration group power off, sleep
and manage the network without a password.

The mediums this tree builds carry the same file, at the same path; this is that
file for a machine that did not come from one.  The text is rendered as the user
- it needs no root - and the one privileged command that puts it under
@file{/etc/polkit-1/rules.d} asks for root through this task's own elevation, so
a run asks once and the file is either written whole or not at all."
  ;; The staging directory is the module's, and private: the file is installed
  ;; by root, so a predictable name under /tmp would be a rule another local
  ;; account could have written.  The two paths this task spells are held to the
  ;; module's own by polkit-spec.
  (let ((stage (format #f "~a/.cache/heks-linux/polkit" (getenv "HOME")))
        (name "49-heks-wheel.rules"))
    (run-heks-expression
     (format #f "'((@ (heks-linux polkit) stage-polkit-rules) #:dir ~s)'" stage))
    (with-elevation-asked
      (lambda ()
        (run (list "install" "-D" "-m" "0644"
                   (format #f "~a/~a" stage name)
                   "/etc/polkit-1/rules.d/49-heks-wheel.rules")
             #:sudo? #t #:verbose? #t))
      #:what "the polkit rule")))

(define (install-apps . halves)
  "Install the applications this desktop's keys, dock and menus name.

The browser @kbd{Super+I} opens, the file manager @kbd{Super+B} opens, GIMP,
OBS, and the applications that have no distribution package at all - Signal,
Bruno and 1Password - as their vendors and Flathub ship them.  Which half
is which is the target's: Void's names on runit, Debian's on systemd, and the
Flatpak applications on both.

The wizard's checklist offers this on by default, because a desktop whose keys
open nothing is not a desktop; a machine that unticked it, or installed before
the item existed, is this one command from the same place.  See
@code{(heks-linux packages apps)}.

@var{halves} names the half to install - @code{packages} for the distribution's
own, @code{flatpak} for the account's - and is empty for both.  The two are two
privileges, so a machine that has root and no terminal to answer a password on
runs them one at a time, each as its own owner; @code{heks-setup} does.

@example
maak install-apps
maak install-apps -- packages
maak install-apps -- flatpak
@end example"
  ;; Only the names above reach the expression, and only as #t or #f: what a
  ;; shell handed this task cannot become code here.
  (let ((named (map string->symbol halves)))
    (for-each (lambda (half)
                (unless (memq half '(packages flatpak))
                  (error "install-apps: neither `packages` nor `flatpak`:" half)))
              named)
    (run-heks-expression (install-apps-expression halves))))

(define (install-apps-expression halves)
  "Return the Guile expression that installs @var{halves}, as a shell string.

It is a procedure of its own because the string is the production code, and the
one thing worth asserting on: the module form names the module and the procedure,
and the halves are arguments of the call beside it.  See
@file{test/veritas/unit/maak-spec.scm}."
  (format #f "'((@(heks-linux packages apps) install-apps) ~a)'"
          (format #f "#:distribution? ~a #:flatpak? ~a"
                  (if (or (null? halves) (member "packages" halves)) "#t" "#f")
                  (if (or (null? halves) (member "flatpak" halves)) "#t" "#f"))))

(define (install-vm-guest)
  "Install the guest tools this machine's hypervisor wants.

A virtual machine is a desktop with three things missing that no compositor can
supply - the clipboard and the display size the host is told about, the clock
kept in step with it, and a shutdown the host can ask for - and every hypervisor
ships a program that supplies them.  None of those programs is on this tree's
package lists, because a bare-metal machine has no use for any of them, so this is
a task of its own rather than one more name in a list: the installer offers it
while it runs, and this is the same offer on a machine already installed -
including one installed before the question existed.

The hypervisor is detected rather than asked for, from the firmware's own strings;
see `(heks-linux virtual-machine)'.  A machine that is not a guest says so and
installs nothing, which is not an error.

@example
maak install-vm-guest
@end example"
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((lambda ()
               (unless ((@ (heks-linux virtual-machine) install-virtual-machine-guest))
                 (exit 1))))'")
   #:verbose? #t))

(define (install-apt)
  "Install Heks Linux system APT packages (Debian, Ubuntu and their children).

The Debian list is the same desktop in Debian's spellings: the session and its
two compositors, the greetd prompt, the capture stack, the command line, the
toolchain and the fonts.  It is the second target and the list is smaller than
Void's, because Debian has no elogind to install and no non-free repository to
enable; what it does not carry at all - rmpc, wbg, the JuliaMono and Work Sans
faces - is named in `docs/install-debian.org' rather than asked for here, since
`apt-get install' resolves every name or none.

@option{--no-install-recommends} is in the argument vector the backend builds:
a Debian machine gets the programs this tree names and not the ones apt thinks
they would like."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     "'((@(heks-linux packages apt) install-apt))'")
                               #:verbose? #t))

(define (update-xbps)
  "Update XBPS packages on Void Linux.

@command{xbps-install -Suy} is Void's one update command: it syncs the index,
upgrades every package and answers yes, and it upgrades xbps itself first when
xbps has a new release."
  (run (list "xbps-install" "-Suy")
       #:sudo? #t
       #:verbose? #t))

(define (update-apt)
  "Update Debian's packages.

Two commands, in the order apt expects: @command{apt-get update} refreshes the
indexes and upgrades nothing, and @command{apt-get upgrade -y} is the upgrade
that will not remove a package to make room - which is what distinguishes it
from @command{full-upgrade}, a command that on a rolling desktop can take a
dependency with it.  A machine that wants the second one runs it itself."
  (run (list "apt-get" "update")
       #:sudo? #t
       #:verbose? #t)
  (run (list "apt-get" "upgrade" "-y")
       #:sudo? #t
       #:verbose? #t))

;;; ====== Root, asked once ======

;;; A medium is built by a dozen commands that need root and takes an hour: two
;;; void-mklive scripts one after the other in `maak image', one live-build in
;;; `maak image-debian', and both at once in `maak images'.  The escalation
;;; command - sudo, or doas where a machine has that instead - answers the first
;;; with a password and every later one from the answer it remembers, and it
;;; remembers it for five minutes by default, fifteen on a Debian: less than the
;;; build takes.  So the second half of a medium asks again, an hour in, with the
;;; terminal scrolling and nobody watching it - and on `maak images' the first
;;; ask is already an hour late, because two hours of preparation run before the
;;; one root shell.
;;;
;;; What follows is the answer: ask once, in the first second of the task, and
;;; renew that answer in the background until the last command of it.  Nothing
;;; about the build changes - `run #:sudo? #t' still runs the privileged
;;; commands, through the same escalation command.

;;; How often the answer root was given is renewed, in seconds.
;;;
;;; Fifty is comfortably inside sudo's five-minute default, and inside the
;;; shorter timeout a hardened machine may set.  A renewal that landed after the
;;; answer had expired would be the prompt this file exists to keep away, which
;;; is why the number is a fifth of the shortest timeout anybody runs rather than
;;; one near it.  It is also the loop's first sleep, and so the most a stopped
;;; renewal can delay the end of a task.
(define elevation-refresh-seconds
  50)

(define (elevation-asks?)
  "Return @code{#t} when root goes through a program that can stop for a password.

@env{MAAK_ELEVATE} empty is how a root shell, a test or an unprivileged container
turns @code{#:sudo?} into a no-op: there is then nothing to ask for and nothing
to keep valid."
  (let ((command (elevation-command)))
    (and (string? command)
      (not (string=? "" (string-trim-both command))))))

(define (elevation-valid?)
  "Return @code{#t} when root can be had without a prompt.

The question is asked with the escalation command's non-interactive flag, so a
machine that would ask answers @code{#f} rather than asking: this runs before a
password is wanted, and again every @code{elevation-refresh-seconds} through a
build, and neither of those is a place a prompt can appear."
  (or (not (elevation-asks?))
    (zero? (system* "sh" "-c"
                    (format #f "exec ~a -n true >/dev/null 2>&1"
                            (string-trim-both (elevation-command)))))))

(define (elevation-ask!)
  "Ask for the password, in the foreground, where somebody can answer it.

The command is @command{true} rather than the escalation command's own \"validate
and exit\" flag: sudo has one and doas does not, and a program that ran is the
same proof either way."
  (run (list "true") #:sudo? #t #:verbose? #t))

(define* (elevation-keep-alive #:key (seconds elevation-refresh-seconds))
  "Renew the answer root was given, in the background, until it is stopped.

Returns the thunk that stops it.  The renewal is a shell loop of its own rather
than a thread of this process: the fork a command needs is not something to do
from a thread beside a running build, and a loop that is a process can be
stopped the way every other process here is.

@var{seconds} may be fractional - a test asks for a renewal it can watch - and is
a real number of seconds rather than `sleep''s integer.  The renewal asks with the
non-interactive flag, so it can fail without anybody noticing, which is the point:
a token that has expired by the time the next privileged command runs is still
that command's prompt to write.  The loop gives up when the flag is refused,
rather than spinning against a machine that will never say yes."
  (let* ((command (string-trim-both (elevation-command)))
         (loop (string-append "while :; do sleep " (number->string seconds)
                              "; " command " -n true >/dev/null 2>&1"
                              " || exit 0; done"))
         (job (run (list "sh" "-c" loop) #:async? #t #:dev-null? #t)))
    (lambda ()
      (run (list "kill" (number->string (job-pid job)))
           #:allow-failure? #t
           #:dev-null? #t)
      (wait-job job))))

(define* (with-elevation-asked thunk #:key (what "the build"))
  "Run THUNK with root's answer asked for once, before it starts.

A task that needs root for an hour asks here, rather than letting each privileged
command ask on its own: the password is typed once, in the first second, and the
background renewal keeps that answer valid until the last command of the task.
On a machine that answers without a password - @code{NOPASSWD}, a root shell,
@env{MAAK_ELEVATE} empty - nothing is asked and nothing is renewed.

What it cannot do is keep an answer a program never keeps: @command{doas} with no
@code{persist} rule in @file{/etc/doas.conf} asks on every call, and a build on
such a machine asks every time it needs root.  That is that file's decision, and
this sentence is where a person reading this hears about it.

THUNK is a thunk; @var{what} names the task in the line that says why a password
is wanted now rather than an hour from now."
  (cond
    ;; A dry run records the privileged commands and runs nothing, so there is no
    ;; answer to ask for - and a renewal process under it would have nothing to
    ;; renew and a command line of its own to print.
    [(or (dry-run?) (not (elevation-asks?)))
     (thunk)]
    [else
      (unless (elevation-valid?)
        (log-info "==> root: ~a needs it until it finishes; asking once, now" what)
        (elevation-ask!))
      (let ((stop (elevation-keep-alive)))
        (dynamic-wind (lambda () #t) thunk (lambda () (stop))))]))

;;; ====== The images ======

;;; The build, under `dist/', which git already ignores: an image is an
;;; artefact, not a source file.
(define image-description-dir
  "dist/image")

;;; void-mklive is a handful of shell scripts, not a package this project
;;; depends on: it is cloned once beside the build, where the rendered scripts
;;; look for it.
(define image-mklive-dir
  "dist/image/void-mklive")

;;; What the build needs around it.  The number is generous on purpose - the
;;; chroot, the unpacked image and the ISO all exist at once - because a build
;;; that dies of a full disk at ninety percent is an hour spent to learn a number
;;; that `df' prints in a second.
(define image-minimum-free-gigabytes
  25)

(define (image-build-tooling-installed?)
  "Return @code{#t} when void-mklive's scripts are where the build looks."
  (and (file-exists? (string-append image-mklive-dir "/mkrootfs.sh"))
    (file-exists? (string-append image-mklive-dir "/mklive.sh"))))

(define (image-build-tooling-required!)
  "Stop, with the command that fetches it, when void-mklive is not here."
  (unless (image-build-tooling-installed?)
    (error (string-append
            "void-mklive is not here. Fetch it with:"
            " git clone https://github.com/void-linux/void-mklive "
            image-mklive-dir))))

(define* (image-build-space-adequate? directory
                                      #:key (gigabytes image-minimum-free-gigabytes))
  "Return @code{#t} when @var{directory}'s filesystem has room for a build.

@var{gigabytes} is what is asked for; the default is one build's worth.  Two
builds at once ask for twice.

An unreadable answer counts as adequate: `df' failing is not a reason to refuse
to build, and the build itself will say so if it runs out."
  (zero? (system* "sh" "-c"
                  (~
                   "avail=$(df -BG --output=avail '~a' 2>/dev/null | tail -1 | tr -dc '0-9')
               [ -z \"$avail\" ] || [ \"$avail\" -ge ~a ]"
                   directory gigabytes))))

;;; The work directories, as opposed to the artefacts: what an interrupted build
;;; leaves and `maak image-clean' removes.
(define image-scratch-paths
  '("dist/image/work-rootfs"
    "dist/image/work-base.tar.xz"
    "dist/image/payload-iso"
    "dist/image/tmp"))

(define (image-leftover-mounts? directory)
  "Return @code{#t} when something is still mounted at or below @var{directory}.

The build mounts the host's /proc, /sys and /dev inside its work directory, and
void-mklive mounts loop devices of its own.  A build that is killed - out of
memory, out of disk, a closed terminal - leaves those mounts behind, and the
next build's first step deletes the work directory: with a bind mount inside it,
`rm -rf' deletes the host's own device nodes, and a machine whose /dev has been
emptied is a machine where every command that writes to /dev/null fails.

The mount table is read whole and filtered, because `findmnt --submounts' only
answers for a path that is itself a mountpoint and the work directory is a plain
directory: the question would be answered with an empty list and the mount would
be there all the same."
  (zero? (system* "sh" "-c"
                  (~
                   "base=$(readlink -f '~a' 2>/dev/null) || exit 1
               [ -n \"$base\" ] || exit 1
               findmnt --list --noheadings --output TARGET 2>/dev/null | grep -qF \"$base/\""
                   directory))))

(define (image-clean-script)
  "Return the shell @code{maak image-clean} runs, as one program.

The mounts come off first and deepest first, because the work directory can still
have the host's /proc, /sys and /dev bound into it: `rm -rf' of a tree with a bind
mount inside it deletes the filesystem on the other end.

A mount that will not come off is detached instead of stopping the task.  The
kernel answers @samp{target is busy} when a process still has a file open under
it - a leftover of the build that was interrupted - and a bind mount cannot be
forced: @code{umount -R} was tried, so @code{umount -R -l} detaches it, which
takes it out of the way of the removal at once.  What is still mounted after that
stops the task instead of letting the removal happen, naming the mounts and the
processes holding them, because that is a machine somebody has to look at.

The script's first argument is the directory the build worked in - ~a on a
machine that runs the task.  The artefacts are not touched: the scratch paths
are ~a."
  (format #f "#!/bin/sh
# ====== Heks-Linux: what an interrupted build left ======
#
# auto-generated, DO NOT EDIT!  Edit (maak) instead.

set -eu

command -v findmnt >/dev/null 2>&1 || {
    echo 'findmnt is missing: check what is mounted under ~a by hand' >&2
    exit 1
}
base=\"$(readlink -f \"$1\" 2>/dev/null || true)\"
[ -n \"$base\" ] || {
    echo '~a is not here: there is nothing to clean'
    exit 0
}

# Every mount at or below the description, in the table's order.
mounted() {
    findmnt --list --noheadings --output TARGET 2>/dev/null |
        grep -F \"$base/\" || true
}

mounted | sort -r | while read -r target; do
    [ -n \"$target\" ] || continue
    mountpoint -q \"$target\" || continue
    echo \"unmounting $target\"
    umount -R \"$target\" 2>/dev/null ||
        umount -R -l \"$target\" 2>/dev/null ||
        echo \"could not unmount $target: it is busy\"
done

left=\"$(mounted)\"
if [ -n \"$left\" ]; then
    echo \"still mounted under $base:\" >&2
    printf '  %s\\n' $left >&2
    # What is running in there: a chroot is a process with its cwd inside, and a
    # build that was interrupted leaves one.  `fuser -m' names every process
    # holding the filesystem the mount is a bind of - on a bind of /dev that is
    # every process on the machine, which is a list nobody can act on.
    for pid in /proc/[0-9]*; do
        cwd=\"$(readlink \"$pid/cwd\" 2>/dev/null || true)\"
        case \"$cwd\" in
            \"$base\"|\"$base\"/*)
                echo \"  ${pid#/proc/} is running in $cwd\" >&2 ;;
        esac
    done
    echo 'stop what is using them, then run maak image-clean again' >&2
    exit 1
fi

rm -rf --one-file-system ~a
echo '~a: the scratch space is gone, the artefacts are kept'"
          image-description-dir image-description-dir
          (string-join image-scratch-paths " ")
          image-description-dir))

(define (image-clean)
  "Remove what an interrupted build left in `dist/image'.

The mounts come off first and deepest first, because the work directory can
still have the host's /proc, /sys and /dev bound into it: `rm -rf' of a tree with
a bind mount inside it deletes the filesystem on the other end.  A mount a
process still has open is detached lazily rather than stopping the clean-up, and
what is still mounted after that stops the task before anything is removed.
@code{image-clean-script} is the program; the artefacts - the rootfs tarball and
the ISO - are not touched, and a build that finishes takes its own mounts with it
because it runs in a mount namespace of its own.

Everything here needs root: the mounts belong to the build, which ran through
sudo."
  (run (list "sh" "-c" (image-clean-script) "heks-image-clean"
             image-description-dir)
       #:sudo? #t
       #:verbose? #t))

;;; The renderer runs with a cache of its own.  Guile looks for a compiled
;;; module before the source beside it, and a checkout keeps the mtime a file
;;; had when it was first written: a `image.scm.go' left in the shared cache by
;;; an earlier run can render last release's scripts - which is how a
;;; `build-iso.sh' without `ROOTDIR' reached a build and left void-mklive's
;;; directory inside the `tmp' the same script deletes.  A fresh directory for
;;; this run is what makes the source the only thing the renderer reads.
(define (fresh-guile-cache)
  "Return an environment alist that gives one Guile run a cache of its own."
  (let ((cache (mkdtemp "/tmp/heks-guile-XXXXXX")))
    (list (cons "XDG_CACHE_HOME" cache)
          (cons "GUILE_LOAD_COMPILED_PATH" cache))))

(define* (render-image-description cmd-parts)
  "Run @var{cmd-parts} with a cache of this run's own, and remove it after."
  (let ((env (fresh-guile-cache)))
    (dynamic-wind
      (lambda () #f)
      (lambda ()
        (time-machine-manifest-shell cmd-parts
                                     #:env env
                                     #:verbose? #t))
      (lambda ()
        (delete-file-recursively (cdr (assoc "XDG_CACHE_HOME" env))
                                 #:verbose? #f)))))

(define (image-render)
  "Render the image build into `dist/image'.

No root, no network, no build: the package list, the configuration phase, the
two scripts that drive void-mklive and the payload they copy into the image,
written where they can be read, diffed and checked.  That is what a change to
the image has to be reviewable as, before a build that costs a couple of hours
and a dozen gigabytes.

The renderer runs with a cache of its own so a `.go' left by an earlier run
cannot render last release's `build-iso.sh'."
  (render-image-description
   (list "guile" "-L" "./src" "-c"
         (~
          "'((@(heks-linux image) install-image-config) #:dir \"~a\")'"
          image-description-dir))))

(define (image-check)
  "Check the rendered build without building it, and without trusting its text.

The two scripts a person runs are launchers now: `build-rootfs.sh` and
`build-iso.sh` find an interpreter and hand over to @code{(heks-linux image
build)}, so what is checked is the program they run - the module is loaded out of
the rendered payload, which is the path the launcher's own @env{HEKS_GUILE} line
reads, and a missing dependency is a red check rather than a build that stops in
its first second.  The same is true of the medium's own programs: the window, the
renderer, the bar's system menu and the snapshot program.

What is still shell is parsed by the shell that will run it: `config.sh', which
runs inside the target, the services' run scripts and the setup script.  There
the mistake is a template quoted one level wrong, and `bash -n' is the check that
catches it without a build.

What none of it can say is whether Void has a package - only an install can - so
the list is checked for its shape, not its contents.  No root."
  (image-render)
  (for-each (lambda (script)
              (run (list "bash" "-n" (string-append image-description-dir "/" script))
                   #:verbose? #t))
            (list "config.sh"
                  "root/usr/local/lib/heks-linux/heks-setup"
                  "root/etc/grub.d/40_custom"
                  "root/etc/sv/heks-snapshot/run"
                  "root/etc/sv/heks-snapshot/log/run"
                  "live/etc/sv/heks-installer/run"
                  "live/etc/sv/heks-live-gui/run"))
  ;; The programs that are Scheme are checked the way they fail instead: their
  ;; modules are loaded from the payload the medium carries, which is what their
  ;; launchers do at startup.  `(heks-linux image build)' is the build itself -
  ;; a launcher in a `bash -n' list is a check that says a line of bash is spelled
  ;; right and nothing about whether the build behind it loads.
  (run (list "guile" "--no-auto-compile"
             "-L" (format #f "~a/root/usr/local/lib/heks-linux/src" image-description-dir)
             "-c" (string-append "(use-modules (heks-linux image build)"
                                 " (heks-linux live-menu)"
                                 " (heks-linux render)"
                                 " (heks-linux system-menu)"
                                 " (heks-linux snapshot)"
                                 " (heks-linux installer))"))
       #:verbose? #t)
  (unless (file-exists? (string-append image-description-dir "/packages.txt"))
    (error "the rendered build has no package list")))

;;; ====== The Debian medium ======
;;;
;;; The second-class image: Debian's own live-build, Debian's own installer, and
;;; this tree's packages and payload on top of them.  It is a description in
;;; `dist/image-debian' and an ISO built from it, and the reason it is a task of
;;; its own rather than an argument to `maak image' is that the two builds share
;;; nothing but the payload: void-mklive and live-build are different tools with
;;; different trees, and a task that switched between them would be two tasks
;;; pretending to be one.

(define debian-image-description-dir
  "dist/image-debian")

(define (file-tree-foreign-owner? uid path)
  "Return @code{#t} when @var{path} or anything below it is not owned by @var{uid}.

The walk does not follow symlinks: a link into root's own tree is a link, not a
file this account has to remove."
  (let ((info (catch 'system-error (lambda () (lstat path)) (lambda arguments #f))))
    (and info
      (or (not (= uid (stat:uid info)))
        (and (eq? 'directory (stat:type info))
          (any (lambda (name)
                 (file-tree-foreign-owner? uid (format #f "~a/~a" path name)))
               (scandir path
                        (lambda (name)
                          (not (member name '("." "..")))))))))))

(define (image-debian-claim-render-trees!)
  "Hand the Debian description's renderer trees back to this account when root's.

live-build runs as root and writes in @file{auto/} and @file{config/}.  A build
that stopped before handing them back leaves files this account cannot remove,
and the next render is an `rm' refused before the build has begun; claiming the
trees here means re-running the task is enough to recover."
  (let ((trees (filter file-exists?
                       (map (lambda (name)
                              (format #f "~a/~a" debian-image-description-dir name))
                            '("auto" "config")))))
    (when (any (lambda (tree) (file-tree-foreign-owner? (getuid) tree)) trees)
      (log-info "==> root: the description's auto/ and config/ are root's; handing them back")
      (run (append (list "chown" "-R"
                         (format #f "~a:~a" (getuid) (getgid)))
                   trees)
           #:sudo? #t
           #:verbose? #t))))

(define (image-debian-render)
  "Render the Debian medium's live-build description into `dist/image-debian'.

No root, no network, no build: live-build's configuration, the package list the
apt backend declares, and the payload - `heks-setup', `heks-render', the
quickstart and the wrapper that prints it - written where they can be read,
diffed and checked.  `lb build' is what turns that into an ISO, and this task is
what makes the description reviewable before it does."
  (render-image-description
   (list "guile" "-L" "./src" "-c"
         (~
          "'((@ (heks-linux image debian) install-debian-image-config) #:dir \"~a\")'"
          debian-image-description-dir))))

(define (debian-tool-here? program)
  "Return @code{#t} when @var{program} is on this machine's PATH.

The two tools the Debian medium needs are Debian's own - live-build builds the
ISO and @command{dpkg-buildpackage} builds the collection's .deb files - so a
machine that is not Debian answers @code{#f} for both, and each is asked for by
name rather than assumed."
  (zero? (system* "sh" "-c" (format #f "command -v ~a >/dev/null 2>&1" program))))

(define (debian-build-script)
  "Return the rendered script that builds the medium on this machine.

live-build here builds the description directly; a machine that does not have it
runs the same build in a Debian container, which is what
@file{build-iso-container.sh} is."
  (if (debian-tool-here? "lb")
    "build-iso.sh"
    "build-iso-container.sh"))

(define (build-collection-debs!)
  "Build the collection's .deb files when this machine can build them.

@command{dpkg-buildpackage} is Debian's, and a machine that is not Debian carries
none of it.  The medium is buildable without the packages - it is the medium a
tree that never ran `maak deb-build' ships - so the build says which state it is
in and builds the ISO rather than stopping over three packages the installed
machine can fetch."
  (unless (and (collection-debs-built?) (collection-debs-current?))
    (if (debian-tool-here? "dpkg-buildpackage")
      (deb-build)
      (log-info (~
                 "no dpkg-buildpackage on this machine: the collection's .deb
files are not built, and the medium carries them the way one built before `maak
deb-build' ran does - one download more on the machine it installs.  `maak
deb-build' on a Debian machine fills dist/deb, and the next build of this medium
carries what it finds there.")))))

(define (image-debian-check)
  "Check the rendered Debian build without building it.

Both build scripts are launchers of @code{(heks-linux image debian-build)} now -
`build-iso.sh' where live-build is, `build-iso-container.sh' where it is not - so
the module is loaded out of the rendered payload, which is the path the launcher
reads and what its container runs, and the package list has to exist: those are
the mistakes that cost a build, a program that does not load and a build with
nothing to install.  `auto/config' is still live-build's own shell file, and it is
the one thing here the shell parses.  What it cannot say is whether Debian has a
package; only `lb build' can."
  (image-debian-render)
  (run (list "sh" "-n" (format #f "~a/auto/config" debian-image-description-dir))
       #:verbose? #t)
  (run (list "guile" "--no-auto-compile"
             "-L" (format #f "~a/config/includes.chroot/usr/local/lib/heks-linux/src"
                          debian-image-description-dir)
             "-c" "(use-modules (heks-linux image debian-build))")
       #:verbose? #t)
  (unless (file-exists?
           (format #f "~a/config/package-lists/heks.list.chroot"
                   debian-image-description-dir))
    (error "the rendered build has no package list")))

;;; ====== The build machine's doctor ======
;;;
;;; A build asks its machine's questions one at a time, in the middle of it:
;;; `image-build-space-adequate?' when the disk fills, `image-build-tooling-installed?'
;;; twenty minutes in, the mount namespace when the first bind mount fails.  Each
;;; question is cheap and none of them needs root, so they are all asked first,
;;; as data, and a machine missing one is refused in the first second with the
;;; answer rather than the symptom.
;;;
;;; Each question answers one of three things: ok, missing, or unknown.  Unknown
;;; is the important one - a probe that answers "yes" because it could not ask is
;;; the failure this seam is about, so a `df' that printed nothing is unknown and
;;; not adequate.

(define (image-doctor-available-gigabytes directory)
  "Return the gigabytes free beside @var{directory}, or @code{#f} when df cannot say.

A `df' that fails or prints no number is not a yes: the caller reports the
question as unknown rather than adequate."
  (catch #t
         (lambda ()
           (let* ((port (open-pipe* OPEN_READ "df" "-BG" "--output=avail" directory))
                  (lines (let loop ((line (read-line port)) (lines '()))
                           (if (eof-object? line)
                             (reverse lines)
                             (loop (read-line port) (cons line lines)))))
                  (status (close-pipe port))
                  (digits (list->string
                           (filter char-numeric?
                                   (string->list (string-join lines " "))))))
             (and (zero? status)
               (not (string-null? digits))
               (string->number digits))))
         (lambda arguments #f)))

(define* (image-doctor-space-status
          #:key (directory ".") (gigabytes image-minimum-free-gigabytes)
          (free (image-doctor-available-gigabytes directory)))
  "Return @code{(STATUS . DETAIL)} for the free-space question."
  (cond
    [(not free)
     (cons 'unknown (format #f "df could not read the space beside ~a" directory))]
    [(< free gigabytes)
     (cons 'missing
           (format #f "~a GB free: a build needs about ~a GB" free gigabytes))]
    [else (cons 'ok (format #f "~a GB free" free))]))

(define* (image-doctor-command-status program #:optional (path (getenv "PATH")))
  "Return @code{(STATUS . DETAIL)} for whether @var{program} is on @var{path}."
  (cond
    [(not (and path (not (string-null? path))))
     (cons 'unknown "PATH is unset, so nothing can be looked up")]
    [(command-on-path? program path)
     (cons 'ok (format #f "~a is on PATH" program))]
    [else (cons 'missing (format #f "~a is not on PATH" program))]))

(define (image-doctor-mounts-status)
  "Return @code{(STATUS . DETAIL)} for mounts a dead build left behind."
  (cond
    [(image-leftover-mounts? image-description-dir)
     (cons 'missing
           (format #f "filesystems are still mounted under ~a" image-description-dir))]
    [(image-leftover-mounts? debian-image-description-dir)
     (cons 'missing
           (format #f "filesystems are still mounted under ~a"
                   debian-image-description-dir))]
    [else (cons 'ok "no build left filesystems mounted")]))

(define (image-doctor-void-mklive-status)
  "Return @code{(STATUS . DETAIL)} for void-mklive's scripts."
  (if (image-build-tooling-installed?)
    (cons 'ok "void-mklive is in dist/image/void-mklive")
    (cons 'missing "the void-mklive scripts are not in dist/image/void-mklive")))

;; The void-packages checkout `maak xbps-build' reads, beside the build.
(define image-doctor-void-checkout-dir "dist/void-packages")

(define (image-doctor-xbps-src-status)
  "Return @code{(STATUS . DETAIL)} for the void-packages checkout's xbps-src."
  (if (file-exists?
       (format #f "~a/xbps-src" image-doctor-void-checkout-dir))
    (cons 'ok (format #f "xbps-src is in ~a" image-doctor-void-checkout-dir))
    (cons 'missing
          (format #f "xbps-src is not in ~a" image-doctor-void-checkout-dir))))

(define (image-doctor-caches-status)
  "Return @code{(STATUS . DETAIL)} for the caches the build writes under `dist'."
  (let* ((dir (if (file-exists? "dist") "dist" "."))
         (writable? (catch #t
                           (lambda () (access? dir W_OK))
                           (lambda arguments #f))))
    (cond
      [(not writable?)
       (cons 'missing
             (format #f "~a is not writable: the build keeps its caches there" dir))]
      [(and (collection-packages-built?) (collection-packages-current?))
       (cons 'ok "the build caches are writable and the collection is current")]
      [else
        (cons 'ok
              (format #f "~a is writable: maak xbps-build builds the collection first"
                      dir))])))

(define (image-doctor-root-status)
  "Return @code{(STATUS . DETAIL)} for the account the build needs root with."
  (if (elevation-asks?)
    (let* ((command (string-trim-both (elevation-command)))
           (lookup (image-doctor-command-status command)))
      (if (eq? 'ok (car lookup))
        (cons 'ok (format #f "~a will ask for the password once" command))
        (cons 'missing (format #f "no ~a on PATH to ask for root" command))))
    (cons 'ok "root needs no password here")))

(define (image-doctor-live-build-status)
  "Return @code{(STATUS . DETAIL)} for the Debian medium's builder."
  (cond
    [(debian-tool-here? "lb") (cons 'ok "live-build is installed")]
    [(debian-tool-here? "podman") (cons 'ok "the Debian medium builds in podman")]
    [(debian-tool-here? "docker") (cons 'ok "the Debian medium builds in docker")]
    [else (cons 'missing "live-build, podman or docker is not here")]))

(define (image-doctor-checks)
  "Return the build machine's questions, in the order they are asked, as data.

Each row is @code{(NAME MEDIA ADVICE PROBE)}: @var{NAME} is what the report calls
it, @var{MEDIA} is @code{common}, @code{void} or @code{debian}, @var{ADVICE} says
where the missing piece comes from, and @var{PROBE} is a thunk answering
@code{(STATUS . DETAIL)} with status @code{ok}, @code{missing} or @code{unknown}."
  (list
   (list 'space 'common
         (string-append "free space beside the checkout: a build holds the"
                        " chroot, the unpacked image and the ISO at once")
         (lambda () (image-doctor-space-status)))
   (list 'unshare 'common
         (string-append "util-linux's unshare: a build runs in a mount namespace"
                        " of its own so a dead build cannot leave /dev mounted")
         (lambda () (image-doctor-command-status "unshare")))
   (list 'store 'common
         "Guix: the pinned render shell and the installer the image carries come from it"
         (lambda () (image-doctor-command-status "guix")))
   (list 'mounts 'common
         "run maak image-clean to detach what a dead build left mounted"
         image-doctor-mounts-status)
   (list 'void-mklive 'void
         "git clone https://github.com/void-linux/void-mklive dist/image/void-mklive"
         image-doctor-void-mklive-status)
   (list 'xbps-src 'void
         "git clone --depth 1 https://github.com/void-linux/void-packages dist/void-packages"
         image-doctor-xbps-src-status)
   (list 'caches 'common
         "the checkout's dist directory, where the build keeps its caches"
         image-doctor-caches-status)
   (list 'root 'common
         "install sudo or doas, or set MAAK_ELEVATE to the one to use"
         image-doctor-root-status)
   (list 'live-build 'debian
         "sudo apt-get install live-build on Debian, or podman or docker anywhere else"
         image-doctor-live-build-status)))

(define* (image-doctor-report #:key (media 'all) (checks (image-doctor-checks)))
  "Return @code{(READY? ROW ...)} for the questions @var{media} needs asked.

@var{media} is @code{all}, @code{void} or @code{debian}: a @code{common} question
is always asked, a medium's own only when that medium is the one being built.  A
row is @code{(NAME STATUS DETAIL ADVICE)} and @var{READY?} is @code{#t} only
when every row answered @code{ok} - an @code{unknown} is not a yes."
  (let* ((wanted (filter (lambda (check)
                           (or (eq? 'common (cadr check))
                             (eq? 'all media)
                             (eq? media (cadr check))))
                         checks))
         (rows (map (lambda (check)
                      (let* ((answer ((cadddr check)))
                             (status (car answer))
                             (detail (cdr answer)))
                        (list (car check) status detail (caddr check))))
                    wanted)))
    (cons (every (lambda (row) (eq? 'ok (cadr row))) rows) rows)))

(define (image-doctor-lines report)
  "Return the report @var{report}'s rows as lines of text, in order."
  (map (lambda (row)
         (let ((name (car row)) (status (cadr row))
               (detail (caddr row)) (advice (cadddr row)))
           (if (eq? 'ok status)
             (format #f "~a ~a: ~a" status name detail)
             (format #f "~a ~a: ~a~%    ~a" status name detail advice))))
       (cdr report)))

(define* (image-doctor-required! #:key (media 'all) (checks (image-doctor-checks)))
  "Refuse to start a build while a question @var{media} needs is unanswered.

The message names every unanswered question with its answer and where the piece
comes from, so the failure is the question rather than the build's first stage."
  (let* ((report (image-doctor-report #:media media #:checks checks))
         (unanswered (filter (lambda (row) (not (eq? 'ok (cadr row))))
                             (cdr report))))
    (unless (null? unanswered)
      (error (string-join
              (map (lambda (row)
                     (format #f "~a: ~a (~a)"
                             (car row) (caddr row) (cadddr row)))
                   unanswered)
              "; ")))))

(define (image-doctor . args)
  "Ask the build machine's questions before a build, and change nothing.

The questions and what each missing answer costs are in `image-doctor-checks`;
a machine missing one is told which and where it comes from, and a question that
could not be asked is reported unknown rather than yes.  Run it with no argument
for both media, or `maak image-doctor -- void' / `debian' for one."
  (let* ((media (cond
                  [(null? args) 'all]
                  [(member (car args) '("all" "void" "debian"))
                   (string->symbol (car args))]
                  [else (error (format #f
                                       "maak image-doctor: unknown medium ~a"
                                       (car args)))]))
         (report (image-doctor-report #:media media)))
    (for-each (lambda (line) (display line) (newline))
              (image-doctor-lines report))
    (if (car report)
      (begin (display "the build machine is ready\n") #t)
      (error (format #f "the build machine is not ready: ~a"
                     (string-join
                      (map (lambda (row) (symbol->string (car row)))
                           (filter (lambda (row) (not (eq? 'ok (cadr row))))
                                   (cdr report)))
                      " "))))))

(define (image-debian)
  "Build the Debian live medium, `dist/image-debian/heks-linux-<version>-debian-<arch>.iso'.

live-build is Debian's own tool: it debootstraps a chroot, mounts filesystems
inside it and runs the package manager there, so a build with no root stops at
its first mount.  The check runs first - this tree's own description, parsed -
and then the build runs through sudo.  A description a failed build left to root
is handed back before the render, so re-running the task is enough to recover.

The middle of it is the part to know before starting: it downloads a Debian
release's worth of packages, writes a chroot of a couple of gigabytes beside the
description, and takes as long as the mirror does.  The ISO lands next to the
description with its SHA-256 beside it, named after the tag the checkout is at,
so a file's name says which release it is - the same rule the Void artefacts
follow.

It is the second-class medium, and the difference is worth saying here as well
as in the docs: there is no wizard of this tree's on it and no runit service
drawing it.  Debian's installer puts Debian on the disk, and `heks-setup' - on
the medium, and in the docs - installs the stores and renders the desktop
afterwards.

The collection's `.deb` files are built first when `dist/deb` is empty or older
than the version its changelog names, for the same reason `maak image' builds the
Void ones: a medium that carries no bar, no dock and no runner - or last
release's runner - is a machine whose own runner is the wrong one.  A machine
that is not Debian cannot build them, and the medium is still built: it is the
medium a tree that never ran `maak deb-build' ships, and the task says so.

Where it runs is asked, not assumed.  On Debian, which has live-build, the
rendered description is built here, through sudo.  Everywhere else - a Guix
machine, a Void one - it is built in a Debian container with podman or docker,
which is the same description, the same `build-iso.sh' and the same artefact in
the same directory: live-build is Debian's tool, and a container is Debian.

Root, and once: the build script runs through `with-elevation-asked', so a machine
that wants a password is asked for it before the `.deb' files are built rather
than after them, and is not asked again however long live-build takes."
  ;; The cheap checks first, so a build this machine cannot start is refused in
  ;; the first seconds rather than after an hour of building packages - and the
  ;; password comes after them, so it is asked for a build that will happen.
  (image-doctor-required! #:media 'debian)
  (image-debian-claim-render-trees!)
  (image-debian-check)
  ;; The thunk is everything slow: the collection's packages, and then
  ;; live-build.  Root is asked for before either, and kept until the last one.
  (with-elevation-asked
    (lambda ()
      (build-collection-debs!)
      (run (list "bash"
                 (format #f "~a/~a" debian-image-description-dir
                         (debian-build-script)))
           #:sudo? #t
           #:verbose? #t))
    #:what "maak image-debian"))

(define (images)
  "Build both mediums at once: Void's rootfs and ISO, and Debian's ISO.

The two share nothing but the machine: `void-mklive` and `live-build` are
different tools, they write into `dist/image` and `dist/image-debian`, and each
takes a mount namespace of its own.  So the hour each spends compiling GNU Emacs
is one hour here rather than two - the cores are split between them and the wall
clock is the longer of the two builds.

The preparation is *not* overlapped: every check either build refuses to start
without - the collection's packages current, void-mklive present, an engine that
can run the Debian build, no mounts a dead build left behind, and room for two
builds rather than one - is asked first, for both.  A build that stops after an
hour because the other one's tool was missing is the failure this task exists
not to have.

Both builds want root, and one root shell runs both, so a machine whose `sudo`
stops for a password stops once rather than twice - and it stops in the first
second of the task, before the preparation, not two hours later with the
terminal scrolling: see `with-elevation-asked'.

What it cannot do is make the two artefacts agree about the tree they came from:
they are built from the same checkout, so they do, and each names its own
`<version>` from `git describe` the way `maak image` and `maak image-debian` do."
  ;; The checks, sequential and for both media, and all of them cheap: a build
  ;; either one refuses to start without is refused here, in the first seconds,
  ;; rather than an hour into the other one - and the password is asked for after
  ;; them, for a build that will happen.
  (image-doctor-required! #:media 'all)
  (unless (image-build-space-adequate? "."
                                       #:gigabytes (* 2 image-minimum-free-gigabytes))
    (error (~ "two image builds at once need about ~a GB free beside the checkout"
              (* 2 image-minimum-free-gigabytes))))
  ;; One root shell, two builds, and the exit status of both - and, before it,
  ;; the two preparations that make the packages the media carry.
  (with-elevation-asked
    (lambda ()
      (unless (and (collection-packages-built?) (collection-packages-current?))
        (xbps-build))
      (image-render)
      (build-collection-debs!)
      (image-debian-claim-render-trees!)
      (image-debian-check)
      (run (list "sh" "-c"
                 (format #f "void=\"bash ~a/~a && bash ~a/~a\"; debian=\"bash ~a/~a\"
sh -c \"$void\" & v=$!
sh -c \"$debian\" & d=$!
fail=0
wait \"$v\" || fail=1
wait \"$d\" || fail=1
[ \"$fail\" -eq 0 ] || {
    echo 'a medium did not build: the log beside it says which' >&2
    exit 1
}
echo 'both media: the artefacts are in dist/image and dist/image-debian'"
                         image-description-dir "build-rootfs.sh"
                         image-description-dir "build-iso.sh"
                         debian-image-description-dir (debian-build-script)))
           #:sudo? #t
           #:verbose? #t))
    #:what "maak images"))

(define (install-image-tools)
  "Install this tree's rendered heks commands onto the machine running them.

`heks-setup', `heks-render', `heks-install' and `heks-snapshot' travel in the
image's payload, and `heks-session' - the program a session is started through -
travels in it too, so a machine receives them when a medium installs it - which
puts every fix to one of them behind a new ISO, a rebuild and a reinstall, while
the machine that needs the fix is the one already installed and the one nobody
wants to install again.  This renders the payload from the checkout and copies
the four where the payload puts them, so the fix is on that machine and
`sudo heks-setup USER' finishes the job there.

Root, and no build: `image-render' writes into `dist/image' and stops, and
nothing here touches the image's own scripts.  It is the same two `install'
lines the payload's rootfs runs, so a machine updated this way and one installed
from a medium carry the same files."
  (image-render)
  (for-each
   (lambda (tool)
     (let ((rendered (format #f "~a/root/usr/local/lib/heks-linux/~a"
                             image-description-dir tool)))
       (run (list "install" "-D" "-m" "755" rendered
                  (format #f "/usr/local/lib/heks-linux/~a" tool))
            #:sudo? #t)
       (run (list "install" "-m" "755" rendered
                  (format #f "/usr/local/bin/~a" tool))
            #:sudo? #t)))
   (list "heks-render" "heks-install" "heks-setup" "heks-snapshot"))
  ;; And the program a session is started through, which the payload keeps where
  ;; a program goes rather than beside the scripts: without it a machine this
  ;; task has just updated keeps starting its sessions the old way, with a PATH
  ;; that has none of the account's own programs on it.
  (run (list "install" "-D" "-m" "755"
             (format #f "~a/root/usr/local/bin/heks-session" image-description-dir)
             "/usr/local/bin/heks-session")
       #:sudo? #t))

;;; ====== The collection's Void packages ======
;;;
;;; The collection's programs and maak are Void packages in their own trees, and
;;; `packaging/void/' holds the copies this repository builds - one checkout
;;; rather than three repositories at whatever commit they happen to be on.  A
;;; template is a file, and the only thing a copy needs is its checksum, which
;;; names the archive of the version above it.
;;;
;;; xbps-src is Void's build system: a void-packages checkout, a masterdir
;;; bootstrapped once, and one template per package.  It is not a package this
;;; tree depends on, the way void-mklive is not.

(define xbps-templates-dir
  "packaging/void")

;;; Where the built packages land.  Under `dist/', which git ignores: a package
;;; is an artefact, not a source file.
(define xbps-repository-dir
  "dist/xbps")

(define deb-repository-dir
  "dist/deb")

(define deb-templates-dir
  "packaging/debian")

(define (template-field template field)
  "Return FIELD's value from a Void template, or `#f' when it has none.

A template's fields are one per line, `name=value', below the comment block that
ends the header."
  (and (file-exists? template)
    (call-with-input-file template
                          (lambda (port)
                            (let loop ()
                              (let ((line (read-line port)))
                                (cond [(eof-object? line) #f]
                                      [(string-prefix? (string-append field "=") line)
                                       (substring line (1+ (string-length field)))]
                                      [else (loop)])))))))

(define (xbps-template-packages)
  "Return the packages `packaging/void/' holds a template for."
  (if (file-exists? xbps-templates-dir)
    (sort (scandir xbps-templates-dir
                   (lambda (name)
                     (and (not (member name '("." "..")))
                       (file-exists? (format #f "~a/~a/template"
                                             xbps-templates-dir name)))))
          string<?)
    '()))

(define (xbps-package-built? package version revision)
  "Return @code{#t} when `dist/xbps' holds PACKAGE at VERSION_REVISION.

A built package is named `name-version_revision.arch.xbps', which is the whole
comparison: the file name carries what the template asked for."
  (and version revision
    (file-exists? xbps-repository-dir)
    (pair? (scandir xbps-repository-dir
                    (lambda (name)
                      (string-prefix? (format #f "~a-~a_~a." package version revision)
                                      name))))))

(define (collection-packages-current?)
  "Return @code{#t} when `dist/xbps' holds the version every template names.

A template's version is bumped when its program changes, and the medium carries
whatever was built last, so a package built before a bump is a different program
from the one the image is meant to carry."
  (every (lambda (package)
           (let ((template (format #f "~a/~a/template" xbps-templates-dir package)))
             (xbps-package-built? package
                                  (template-field template "version")
                                  (template-field template "revision"))))
         (xbps-template-packages)))

(define (xbps-build . names)
  "Build the collection's Void packages into `dist/xbps'.

The templates in `packaging/void/' - every program in
`collection-desktop-names', the Guile libraries they need and maak - are
copied into the void-packages checkout at `dist/void-packages', a masterdir is
bootstrapped the first time, and `xbps-src pkg' builds them.  What comes out is
copied to `dist/xbps', which is what `maak install-collection' installs and where
`maak image' looks: an image built after this task carries the shell, the dock,
the keyboard window and the task runner on the medium, and in the system the
medium installs, instead of fetching them from a store once the disk is written.
The directory is replaced rather than added to, so a package the collection no
longer builds - whelk, when the desktop moved to the collection - is not one a
medium built here carries, whatever an older build left behind.

A package whose archive is already in `dist/xbps' for the release its template
names is not built again: the collection is thirty packages, a change to one of
them used to rebuild thirty, and `hostdir/ccache' is on so the C objects every
package compiled are shared with the ones built after it.

@var{names} builds only those packages - `maak xbps-build balkr' after a bump of
the bar alone - and a name that is not a package in `packaging/void' is an error
rather than a build that quietly did nothing.

The build itself is @code{(heks-linux packages collection)}'s @code{build-xbps}:
the steps are argv a case can read, not a rendered shell script.  This task is
what asks for it, in the pinned shell, and what a pipeline runs."
  (time-machine-render-shell
   (list "guile" "--no-auto-compile" "-L" "./src" "-c"
         (format #f "((@ (heks-linux packages collection) build-xbps) #:names '~s)"
                 (map (lambda (name)
                        (if (symbol? name) (symbol->string name) name))
                      names)))
   #:verbose? #t))

(define (collection-packages-built?)
  "Return @code{#t} when `maak xbps-build' left packages in `dist/xbps'."
  (and (file-exists? xbps-repository-dir)
    (pair? (scandir xbps-repository-dir
                    (lambda (name)
                      (string-suffix? ".xbps" name))))))

(define (deb-template-packages)
  "Return the packages `packaging/debian/' holds a changelog for."
  (if (file-exists? deb-templates-dir)
    (sort (scandir deb-templates-dir
                   (lambda (name)
                     (and (not (member name '("." "..")))
                       (file-exists? (format #f "~a/~a/debian/changelog"
                                             deb-templates-dir name)))))
          string<?)
    '()))

(define (deb-changelog-version package)
  "Return the version PACKAGE's Debian changelog names, or `#f'.

Its first line is `name (version) distribution; urgency=...', and the token in
parentheses is the upstream version and the packaging revision together -
`1.6.1-1' - which is also the string in the .deb's file name.  Splitting on
whitespace is enough: the format is dpkg's, not this task's."
  (let ((changelog (format #f "~a/~a/debian/changelog" deb-templates-dir package)))
    (and (file-exists? changelog)
      (call-with-input-file changelog
                            (lambda (port)
                              (let* ((line (read-line port))
                                     (parts (and line (string-split line #\space))))
                                (and parts
                                  (let ((token (cadr parts)))
                                    (substring token 1 (1- (string-length token)))))))))))

(define (collection-debs-built?)
  "Return @code{#t} when `maak deb-build' left packages in `dist/deb'."
  (and (file-exists? deb-repository-dir)
    (pair? (scandir deb-repository-dir
                    (lambda (name)
                      (string-suffix? ".deb" name))))))

(define (collection-debs-current?)
  "Return @code{#t} when `dist/deb' holds the version every changelog names."
  (every (lambda (package)
           (let ((version (deb-changelog-version package)))
             (and version
               (file-exists? deb-repository-dir)
               (pair? (scandir deb-repository-dir
                               (lambda (name)
                                 (string-prefix? (format #f "~a_~a_" package version)
                                                 name)))))))
         (deb-template-packages)))

(define (image)
  "Build the Heks-Linux images with void-mklive.

Two artefacts: `dist/image/heks-linux-<version>-rootfs.<arch>.tar.xz', an
installed system that unpacks onto a partition, and
`dist/image/heks-linux-<version>-live.<arch>.iso', the live medium the desktop
is looked at from and installed from.  Each is written with its SHA-256 beside it
- `<artefact>.sha256', which `sha256sum -c' reads - so what is handed over is
what can be checked.  `<version>` is the tag the checkout is at,
read with `git describe' when the build is rendered, so a file's name says which
release it is - `5.6.1' on the tag, `5.6.1-4-gabc1234' four commits after it, and
`-dirty' when the tree had uncommitted changes.  A checkout with no git or no tags
falls back on the number in `(heks-linux image)', and the installer looks for the
tarball by the same name, so the two cannot disagree.
void-mklive mounts filesystems and chroots
into its own build, so this runs on the host through sudo, after the build has
been rendered in the pinned shell.  The password, on a machine that wants one, is
asked once at the start of the build and the answer is renewed until its last
command - see `with-elevation-asked'; the two builds are an hour apart and either
of them asking again would be the prompt nobody is looking at.

What it does to the machine it runs on is the part worth knowing before starting
it: the rendered scripts take a mount namespace of their own, so a build that is
killed takes its mounts with it, keep every temporary file beside the build
rather than in /tmp - which is a tmpfs, and a tmpfs is RAM - and run the
compressor at the lowest priority.  A build that was killed anyway may still
have left mounts behind, and the preflight here refuses to start on top of them
rather than delete the host's /dev: `maak image-clean' is what clears that.

What the build does inside the image is the point of it: `config.sh' installs the
three commands that finish the job on the machine - `heks-setup' builds the two
stores and renders the desktop there - and refuses to pack an image whose paths
and commands are not all there.

The collection's own packages are the one input this task makes rather than asks
for: `dist/xbps` empty means no bar, no dock and no runner on the medium and in
the system it installs, so `maak xbps-build` runs first when it is - and when it
holds an older version than `packaging/void/' names, because a medium carrying
last release's runner is the same failure with a symptom harder to see.  A tree
with no void-packages checkout is told how to make one instead of packing a
machine that cannot run `maak install-collection' - the runner is one of the four."
  ;; The checks first, all of them cheap: a tree with no void-mklive, mounts left
  ;; by a dead build, or a disk without room is refused in the first seconds
  ;; rather than after the packages or the rendering - and the password is asked
  ;; for after them, for a build that will happen.
  (image-doctor-required! #:media 'void)
  (with-elevation-asked
    (lambda ()
      ;; The thunk is everything slow: the collection's packages when they are not
      ;; built or not current, the render, and the two void-mklive builds an hour
      ;; apart.  Root is asked for before any of it and kept until the last.
      (unless (and (collection-packages-built?) (collection-packages-current?))
        (xbps-build))
      (image-render)
      (run (list "bash" (string-append image-description-dir "/build-rootfs.sh"))
           #:sudo? #t
           #:verbose? #t)
      (run (list "bash" (string-append image-description-dir "/build-iso.sh"))
           #:sudo? #t
           #:verbose? #t))
    #:what "maak image"))

(define (install-nix-packages)
  "Install the Nix packages the distribution does not carry.

These are development tools, not the desktop: the language servers, the Rust
components a toolchain only grows on request, the database shells and the rest of
the list in `src/heks-linux/packages/nix.scm`.  Nothing a session draws with is
here - the collection's programs and Lambdock are packages this repository
builds for the
machine's own manager (`maak install-collection') - so a machine without Nix
still has a desktop, and Nix is the addition a developer wants rather than a
requirement.

They are installed with `nix profile install .#<attribute>': the flake at the
root, whose lock pins nixpkgs, so it is the same build on every machine.  A
package the profile already holds is skipped, so the task is safe to re-run - one
that came from the `flake:nixpkgs' registry is installed again, because the
registry pins nothing and a machine that has been installing through it would
never see flake.lock.  `maak update-nix' upgrades what it installed.

Per-machine additions live in `$XDG_CONFIG_HOME/heks-linux/nix-settings.scm'."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     "'((@(heks-linux packages nix) install-nix-packages))'")
                               #:verbose? #t))

(define (update-nix)
  "Update Nix packages.
The profile this configuration installs into is the one `nix profile' manages,
and both tasks that fill it install from the flake at the root, so an upgrade
re-reads flake.lock and moves the packages to the revision a checkout of this
repository now pins.  `nix-env' has no say over that profile - asked to upgrade
one, it answers that the profile is incompatible with it - and nothing this
configuration installs uses it any more, so it is not called.

A failure is allowed because a machine without Nix has nothing to upgrade, and
`maak update' runs this with the other package managers."
  (run (nix-argv "profile" "upgrade" "--all")
       #:allow-failure? #t)
  (gc-nix))

(define (gc-nix)
  "Garbage collect Nix.
Old profile generations go first: `nix store gc' cannot free what a generation
still points at, so a profile that keeps every version it ever had keeps the
whole store alive.  The current generation and anything from the last month are
kept, which is what a rollback needs."
  (run (nix-argv "profile" "wipe-history" "--older-than" "30d")
       #:verbose? #t)
  (run (list "nix-store" "--gc")
       #:verbose? #t))

(define (install-snapshots)
  "Install `heks-snapshot' and the schedule that takes one a day.

A machine installed from the medium this tree builds carries both already: the
configuration phase copies the program into `/usr/local/bin' and links the
service the way Void links one.  A machine whose three subvolumes were made by
hand - the encrypted recipe in `docs/installation.org', or a Debian disk
converted to them, which `docs/snapshots.org' walks through - had the layout and
nothing that took a snapshot of it.  This is the missing half.

What it installs is rendered first, into `dist/snapshots', by the module that
knows which init system this is: `bin/heks-snapshot' becomes the program in
`/usr/local/bin', and `etc/' holds the loop service under runit or the oneshot
unit and its timer under systemd, with the link that starts whichever it is.  The
link is what the manager reads, so nothing here calls `systemctl' or `sv': the
same two copies install it on both targets, and what would be installed can be
read before it is.  A schedule installed this way starts at the next boot, which
is when the first snapshot would be taken anyway.

`maak gc-snapshots' is the cleanup on its own, and `maak install-image-tools'
copies the same program onto a machine whose layout is already there."
  (run-heks-expression "'((@ (heks-linux snapshots) render-snapshots))'")
  (run (list "install" "-D" "-m" "755" "dist/snapshots/bin/heks-snapshot"
             "/usr/local/bin/heks-snapshot")
       #:sudo? #t
       #:verbose? #t)
  (run (list "cp" "-a" "dist/snapshots/etc/." "/etc/")
       #:sudo? #t
       #:verbose? #t)
  ;; The layout is the one thing this task cannot install: the three subvolumes
  ;; are made when the disk is.  Saying so here is what keeps a machine from
  ;; believing it has snapshots because the service is there.
  (unless (zero? (status:exit-val (system* "mountpoint" "-q" "/.snapshots")))
    (format (current-error-port)
            "warning: /.snapshots is not a mounted subvolume, so every snapshot \
will fail until this machine has the layout - docs/snapshots.org~%")))

(define (install-upgrade)
  "Install `heks-upgrade' and the schedule that upgrades this machine once a day.

The two halves it runs are separate because two accounts do the work: the
schedule installed here is root's - the distribution's upgrade and the archives
this tree built - and the account's half (the pins, Guix, Nix, Flatpak and the
collection's build) is a line the session runs at login, once a day.  A machine
installed from the medium this tree builds carries both already.

What is installed is rendered first, into `dist/upgrade': `bin/heks-upgrade' is
the program, and `etc/' holds the loop service under runit or the oneshot unit and
its timer under systemd, with the link that starts whichever it is.  Nothing here
calls `systemctl' or `sv': the same two copies install it on both targets, and a
schedule that would be installed by asking the manager to enable it would need a
command the manager may not have yet.

A machine that would rather upgrade by hand sets `(upgrade-enabled? #f)' in
~/.config/heks-linux/upgrade-settings.scm before running this: the program is
still installed, and no schedule is."
  (run-heks-expression "'((@ (heks-linux upgrade) render-upgrade))'")
  (run (list "install" "-D" "-m" "755" "dist/upgrade/bin/heks-upgrade"
             "/usr/local/bin/heks-upgrade")
       #:sudo? #t
       #:verbose? #t)
  (when (file-exists? "dist/upgrade/etc")
    (run (list "cp" "-a" "dist/upgrade/etc/." "/etc/")
         #:sudo? #t
         #:verbose? #t)))

(define (gc-snapshots)
  "Delete the oldest BTRFS snapshots of the root subvolume.

The installed system takes one a day and cleans up after itself, so this is the
same cleanup by hand: for a machine whose snapshot service is off, one that has
been away from its service, or one whose last few days deserve to be thrown away
on purpose.  The program is `heks-snapshot' - installed by the medium this tree
builds, and on the machine that installed itself with it - and it takes root,
because a snapshot belongs to the filesystem.

It is not part of `maak update': an update is not what a snapshot is for here, and
a task that deleted somebody's history as a side effect of something else would
be the wrong shape."
  (run (list "heks-snapshot" "cleanup")
       #:sudo? #t
       #:verbose? #t))

(define (pulled-guix)
  "The guix that `guix pull' installed, which is the one that knows the channels.
On a foreign distribution /usr/local/bin/guix comes first on PATH and belongs to
the installer, so it carries only the default channels: `guix install lambdock'
there answers ``unknown package'' even after `maak guix-pull'.  The pulled
binary lives at ~/.config/guix/current and is what this returns; a machine where
no pull has happened yet falls back to whatever PATH finds."
  (let ((pulled (~ "~a/.config/guix/current/bin/guix" home)))
    (if (file-exists? pulled) pulled "guix")))

(define (install-tela-icons)
  "Install the Tela icon theme, every colour and brightness variant.

The palettes derive their icon theme from their own accent and their light or
dark classification, so all 45 variants have to be present, not only the one
the current palette names.  Tela is not packaged by either distribution or by Guix, so the
task checks it out at the release tag declared in `src/heks-linux/icons.scm'
and runs the upstream installer into ~/.local/share/icons - the directory GTK
searches before the profile, and the one the image build checks.

Tela is the only icon theme this desktop wears and
Adwaita - which arrives with GTK - is the only cursor set, so a stale copy
shadowing the installed set is what keeps the switch from happening."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     "'((@(heks-linux icons) install-tela-icons))'")
                               #:verbose? #t))

(define (install-icon-files)
  "Install icon packs.
Tela icons, every colour and brightness.  The cursors are Adwaita's, which GTK
is already told to use, so this task installs no cursor set."
  (install-tela-icons))

(define (install-wallpaper-files)
  "Install the wallpaper collection.

The pictures are a checkout rather than a rendering, so the task is a fetch: a
machine that already has it - the medium carries it, and so does a machine that
ran this once - keeps it.  Re-cloning would spend half a gigabyte to arrive at
the same files, and the run that matters is the first, which may have no network
at all.  A machine that wants the collection again deletes
@file{~/.config/digital-art-dreams} and runs this."
  (mkdir-p (~ "~a/.local/bin" home))
  (let ((dest (~ "~a/.config/digital-art-dreams" home)))
    (if (file-exists? (~ "~a/.git" dest))
      (log-info (~ "the wallpaper collection is already at ~a" dest))
      (git-clone "https://github.com/jjba23/digital-art-dreams.git"
                 #:directory dest))))

(define (install-wallpapers)
  "Retire the wallpaper programs this tree used to install.

The background is Skýla's now: it draws it, rotates it, and answers
@command{next}, @command{random} and @command{set PATH} itself.  What a machine
that upgraded keeps is what has to go - the engine before it (a
@command{random-wallpaper} timer around a script that started swaybg), this
tree's own front end @command{heks-wallpaper}, and the candidate list beside it.
Each one is a second program that would decide what the background is."
  (mkdir-p (~ "~a/.config/systemd/user/" home))
  (run (list "systemctl" "--user" "disable" "--now" "random-wallpaper.timer")
       #:allow-failure? #t)
  (run (list "rm" "-f"
             (~ "~a/.local/bin/user-script-set-random-wallpaper" home)
             (~ "~a/.config/systemd/user/random-wallpaper.service" home)
             (~ "~a/.config/systemd/user/random-wallpaper.timer" home))
       #:allow-failure? #t)
  (run-heks-install-config-script 'wallpaper))

(define (install-emacs-bridge)
  "Install bridge to Emacs configuration files."
  (mkdir-p (~ "~a/.emacs.d" home))
  (run-heks-install-config-script 'heks-linux-to-emacs-bridge
                                  #:mod 'bridges))

(define (install-layer-shell)
  "Build gtk4-layer-shell 1.2 into /usr/local, where Debian 13 stops short.

  Debian trixie carries 1.0.4, and this desktop links against more: @command{loka}
  needs the session-lock entry points 1.2 added, and @command{balkr} is killed by
  wlroots 0.18 when 1.0.4 sends a layer surface a height of -1.  The recipe is
  `~/.local/bin/heks-layer-shell-build', which stays on the machine so
  `maak install-layer-shell' again is a rebuild rather than a reinstall.  It ends
  by reading `pkg-config --modversion', because a library built into /usr/local is
  the one thing dpkg cannot confirm."
  (run-heks-expression
   "'((@ (heks-linux layer-shell) layer-shell-action) \"build\")'"))

(define (ask-emacs action)
  "Run @var{action} against the Emacs built from master.

The build, the rebuild and the reinstall are one script, rendered by
`(heks-linux emacs)' and installed at `~/.local/bin/heks-emacs-build': this asks
it for the action and is done.  A build is twenty minutes of compiler and one
password, so nothing here is silent about it."
  (run-heks-expression
   (format #f "'((@ (heks-linux emacs) emacs-action) \"~a\")'" action)))

(define (install-emacs)
  "Build GNU Emacs from its master branch and install it into /usr/local.

  The recipe is the desktop's: native compilation ahead of time, tree-sitter,
  the pure GTK build that talks to the compositor without Xwayland, and the
  libraries a modern session already has.  Dependencies, clone, autogen,
  configure, make, make install - the whole of it in
  `~/.local/bin/heks-emacs-build', which stays on the machine so `maak
  rebuild-emacs' is a fetch and a compile rather than this again."
  (ask-emacs "build"))

(define (rebuild-emacs)
  "Fetch master, recompile it and install it over the Emacs that is there.

  What a person runs a week later.  The tree the last build left behind is
  fetched from savannah and reset to master, cleaned, compiled and installed;
  the machine has no Emacs master missing when the build starts and the new one
  when it ends."
  (ask-emacs "rebuild"))

(define (reinstall-emacs)
  "Install the Emacs master that was already built, without compiling it.

  For the editor whose files were painted over - a distribution upgrade that
  wrote /usr/local, a home restored from a backup - where the build tree is
  still there and only the install half is missing."
  (ask-emacs "reinstall"))

(define (uninstall-emacs)
  "Remove the built Emacs, leaving the distribution's editor untouched.

  `make uninstall' from the tree it was installed from: /usr/local goes back to
  what it was, and `emacs' on PATH is whatever the machine had before, which is
  the rollback the build exists to keep possible."
  (ask-emacs "uninstall"))

(define (emacs-status)
  "Say which Emacs is on PATH, which version it calls itself, and from where.

  The three facts that answer \"is this the editor I built\": the program the
  shell finds, the version string it prints - master says 31.0.50 where a release
  says 30.2 - and the directory the build went into."
  (ask-emacs "status"))

(define (install-bash-bridge)
  "Install bridge to Bash configuration files."
  (run-heks-install-config-script 'heks-linux-to-bash-bridge
                                  #:mod 'bridges))

(define (install-shell-emacs)
  "Install and configure the shell and the editor this desktop is built around.

heks-bash carries the shell and heks-emacs the editor, and neither belongs to
this tree: what this task does is put an editor on the machine when there is none
- the distribution's, unless one was built from master - and run each project's
own install in its own checkout, in the order that leaves the editor's
configuration reading a shell that is already there.

The installer offers it, on by default, and `heks-setup' runs it, so a machine
that finished its setup at first boot has the same shell and editor as one that
finished during the install.  See @code{(heks-linux shell)}."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@ (heks-linux shell) install-shell-emacs))'")
   #:verbose? #t))

(define (install-containers-config)
  "Install Podman containers configuration files."
  (mkdir-p (~ "~a/.config/containers" home))
  (run-heks-install-config-script 'containers-registries
                                  #:mod 'containers)
  (run-heks-install-config-script 'containers-policy
                                  #:mod 'containers))

(define (install-distrobox)
  "Render the .deb box manifest and the heks-deb program.

The container itself is assembled by =heks-deb create=, not here: that pulls an
image and installs packages into it, which a reconfigure should not do behind
the user's back."
  (run-heks-install-config-script 'distrobox
                                  #:verbose? #t))

(define (default)
  "Default task to run, call program's help."
  (list-tasks))

;;; The files the formatter owns, as `find' spells them.  `dist', `reports' and
;;; `doc' hold what a build wrote -- an image's unpacked rootfs carries a copy of
;;; this very tree, and asking the formatter about that copy is asking it about
;;; an artefact: a tree that had once been built then failed its own formatting
;;; gate, which is a red pipeline for something nobody wrote.  `.git' holds
;;; objects, not files anybody edits.
(define formatted-file-find
  (string-append "find . -maxdepth 8 \\( -name dist -o -name reports -o -name doc "
                 "-o -name .git \\) -prune -o -name \"*.scm\" -type f -print0"))

(define has-formatted-already?
  #f)
(define (fmt)
  "Format every Scheme file with the formatter the channel pins.

`check-formatting' asks the same pinned `sift' the same question, so a tree this
task rewrites is a tree that gate accepts.  A `sift' from @env{PATH} is a
version nobody pinned, and formatting with it is a diff the gate then refuses:
the two tasks have to agree on which formatter the tree is formatted with, and
the pin is the one place they can agree."
  (unless has-formatted-already?
    (time-machine-manifest-shell
     (list "sh" "-c"
           (format #f "'set -eu\n~a | xargs -0 sift format --write'"
                   formatted-file-find))
     #:verbose? #t)
    (set! has-formatted-already? #t)))

(define (repl)
  "Development REPL."
  (time-machine-manifest-shell (list "guile" "-L" "./src" "-c"
                                     "'((@ (ares server) run-nrepl-server))'")))

(define* (install-home-config #:key locale?)
  "Render every dotfile a home reconfigure writes.

Every surface is rendered by one Guile process: the pinned manifest shell costs
more than any of the files it renders, and a reconfigure used to enter it
twenty-one times.  @code{render-configs} writes the GTK files first, applies the
dconf keys, and rewrites the surfaces that reload themselves last - which is what
makes the icons follow a palette.

@var{locale?} compiles the translation catalogues in that same process, before
the first file is written; @code{home-reconfigure} asks for it, because a
catalogue that arrives afterwards is a render in the wrong language."
  (render-configs (append theme-surfaces home-surfaces)
                  #:locale? locale?
                  #:verbose? #t)
  (reload-palette-surfaces))

(define (install-locale)
  "Compile the translation catalogues in `po/' for this user.

Each `po/<language>.po` becomes `~/.local/share/locale/<language>/LC_MESSAGES/heks-linux.mo`
- the layout gettext reads - so a render that runs afterwards writes the
project's own prose in the session's language.  `maak home-reconfigure` compiles
them inside its render, as the first thing that render does; this task is the
same compile on its own, and a machine that has no catalogue falls back on the
English msgids."
  (time-machine-manifest-shell
   (list "guile" "-L" "./src" "-c"
         "'((@ (heks-linux prelude) install-locale-catalogue))'")
   #:verbose? #t))

(define (home-reconfigure)
  "Complete home reconfigure."
  (setenv "SCRIBA_LOGGER" "color-console")
  ;; Compile first: the renderer reads the bytecode cache this fills, and the two
  ;; would race for it if they ran together.
  (compile)
  ;; The catalogue goes in before the surfaces do - the prose is translated when
  ;; it is rendered, so a session that wants Dutch needs the Dutch .mo on disk
  ;; first - and it goes in inside the render's own process, which is one
  ;; crossing instead of two.
  (install-home-config #:locale? #t)
  ;; The packages the module lists declare come from Nix, and a reconfigure is
  ;; where a machine notices one is missing - the capture tooling is the case
  ;; that matters: the two annotation editors are one per distribution, and
  ;; gifski is in neither repository.  The step is guarded twice, because a
  ;; reconfigure must not be lost to it: only run where Nix exists, and report a
  ;; failed install without failing the rest.
  (when (zero? (status:exit-val (system* "sh" "-c" "command -v nix")))
    (catch #t
           (lambda () (install-nix-packages))
           (lambda (key . args)
             (format (current-error-port)
                     "nix packages were not installed (~a); run maak install-nix-packages~%"
                     key))))
  (run (list "fyi" "-i" "emblem-success"
             "Succesfully completed home-reconfigure on heks-linux")
       #:allow-failure? #t))

(define (reconfigure)
  "Complete home reconfigure, under the short name.

`maak home-reconfigure' is the task's full name and what the documentation
calls it; `maak reconfigure' is what it is actually typed.  It is the same task,
not a second one: the alias is here so that the short name runs the reconfigure
instead of answering \"Unknown task\" - the runner loads every documented task
by its exact name and has no notion of the obvious abbreviation."
  (home-reconfigure))

(define (install-theme)
  "Re-render every palette-dependent configuration file.

This is the entry point behind the palette picker: after the palette is written
to ~/.config/heks-linux/local-settings.scm, this task regenerates the dotfiles
that embed colours.  Most surfaces watch their file and read it back on their
own - niri reloads its KDL, and each of the collection's programs watches its
own settings file and rebuilds when it changes - and the two that do not,
Waybar and mako, are signalled by
`reload-palette-surfaces', so a palette change lands in about a second and
nothing is restarted.

The GTK files are rendered first and their dconf keys applied straight away, so
the new icon theme is in place before the dock rebuilds its launchers - see
`render-configs'.  Emacs is the one exception: the palette switch loads
the new theme into the running daemon itself, because only that program knows
which Emacs theme the palette maps to."
  (setenv "SCRIBA_LOGGER" "color-console")
  (render-configs theme-surfaces
                  #:verbose? #t)
  ;; Waybar and mako keep what they started with; Niri, the collection's
  ;; programs and the dock watch their own file.  See `palette-reload-commands'.
  (reload-palette-surfaces)
  (run (list "fyi" "-i" "emblem-success" "Applied the new Heks Linux theme")
       #:allow-failure? #t))

(define (test)
  "Unit tests, run in a hermetic container."
  (delete-file-recursively "reports/lcov/coverage*"
                           #:verbose? #f
                           #:expand? #t)
  (delete-file-recursively "reports/html"
                           #:verbose? #f)
  ;; The scan is the tree's own `test' directory, not the whole checkout: the
  ;; runner collects every folder named `unit' under the directory it is given,
  ;; and `dist/' holds the sources a package build extracted - `maak xbps-build'
  ;; leaves scriba's own log specs in `dist/void-packages', and the suite then
  ;; ran them as if they were this tree's, twelve files of another project
  ;; failing for having no `spec' to call.
  ;; The suite reads sources rather than bytecode: the container's HOME is fresh,
  ;; so Guile finds no .go file there, and `GUILE_AUTO_COMPILE=0' keeps it from
  ;; writing one.  A worker that cannot write bytecode cannot hand another worker
  ;; a half-written cache entry - the failure that made a spec pass alone and
  ;; fail in the suite.
  ;;
  ;; The file-descriptor limit is raised first because a run is every spec file at
  ;; once, as fibers in one process: each one waiting on a command - and this suite
  ;; waits on a great many - holds the pipe it reads, two descriptors a spec.  The
  ;; run peaks at 1243 of them, measured on a tree of 83 spec files, and a machine
  ;; whose soft limit is 1024 - what a container or a daemon hands a job - ran out
  ;; before the suite was half done: "pipe: Too many open files".  `ulimit -S'
  ;; raises the soft limit - the hard one is the machine's to set - so a job with a
  ;; 1024 soft limit and a hard limit above it gets 4096, and a machine that cannot
  ;; raise it runs the suite as it did before.
  (time-machine-manifest-container-shell
   (list "sh" "-c"
         (string-append
          "'ulimit -S -n 4096 2>/dev/null || true\n"
          "VERITAS_SCAN_DIR=./test GUILE_AUTO_COMPILE=0 exec guile "
          "-L ./src -L ./test -L . "
          "-c \"((@ (veritas runner) run-tests))\"'"))
   #:verbose? #t)
  (coverage-report))

(define (spec-name? name)
  "Return whether @var{name} can be the name of a spec under @file{test/veritas/unit}.

The name is read as a file path and as part of a Guile expression, so it is
checked as a word: letters, digits and dashes, and nothing that could climb out
of the directory or close the expression it sits in."
  (and (string? name)
    (> (string-length name) 0)
    (every (lambda (character)
             (or (char-alphabetic? character)
               (char-numeric? character)
               (char=? character #\-)))
           (string->list name))))

(define (spec-names)
  "Return every spec file under @file{test/veritas/unit}, as names to type.

The name is the file's own, suffix and all: the spec is the module
@code{(veritas unit docs-spec)}, so a name that dropped @code{-spec} would name
no module."
  (map (lambda (file)
         (string-drop-right file (string-length ".scm")))
       (scandir "test/veritas/unit"
                (lambda (file)
                  (string-suffix? "-spec.scm" file)))))

(define* (test-spec name)
  "Run one spec from @file{test/veritas/unit} in the pinned environment.

`maak test' runs all forty files, and `maak ci' is what a pipeline asks; this is
the other question -- what does the file I just changed say -- and it is asked
of the same pinned toolchain, because a `guile' from @env{PATH} with a local
`veritas' is a different suite that rejects the keywords the specs use.  The
environment is `ci''s: a private cache and compiled-module directory, so a
`.go' left by an earlier run under another version of the runner cannot be the
code that is tested, and `GUILE_AUTO_COMPILE=0' so this run writes none for
another to read.

The name is the file's own: `test-spec docs-spec'."
  (let ((path (format #f "test/veritas/unit/~a.scm" name)))
    (unless (and (spec-name? name) (file-exists? path))
      (error (~ "no spec called ~a. The names are: ~a"
                name
                (string-join (spec-names) ", "))))
    (time-machine-manifest-container-shell
     (list "sh" "-c"
           (format #f
                   "'cache=$(mktemp -d)
XDG_CACHE_HOME=$cache GUILE_LOAD_COMPILED_PATH=$cache \
GUILE_AUTO_COMPILE=0 \
guile -L ./src -L ./test -L . -c \"((@ (veritas unit ~a) spec))\"'"
                   name))
     #:container? #f
     #:verbose? #t)))

(define (check-formatting)
  "Fail when a Scheme file is not the way the formatter would write it.

`sift format --write' is what `maak fmt' runs, and a task that rewrites the tree
it is judging cannot fail on a file that was not formatted: it formats it.  This
is the other question, and the one a gate can ask -- `sift check' -- with the
formatter from the pinned manifest, so the rule and the checker are the version
the channel pins rather than whatever `sift' happens to be on PATH."
  (time-machine-manifest-shell
   (list "sh" "-c"
         (format #f "'set -eu\n~a | xargs -0 sift check'"
                 formatted-file-find))
   #:verbose? #t))

;;; The warning budget is a ratchet: these are the warning-level findings the
;;; tree held when the gate landed, and the numbers may only go down.  A budget
;;; per rule stops a finding paid off in one rule from being spent on a new one
;;; in another, and the sum is the total the tree may carry, so a rule this
;;; table does not name has a budget of zero.
;;;
;;; Every one of them is zero now: the backlog was paid off, one rule at a time,
;;; and a new finding is a red pipeline on the commit that adds it.  The table
;;; stays because the gate reads it, and because a rule the linter grows
;;; tomorrow lands in the "not named here" case with a budget of zero.
(define lint-warning-budget
  '((line-length . 0)
    (negated-if . 0)
    (naming-convention . 0)))

(define (lint)
  "Fail when the tree carries any warning-level lint finding.

`sift lint --severity warning' is the question: the errors and warnings worth a
red pipeline, with the informational suggestions left out.  @code{lint-warning-budget}
is the backlog the gate landed with - every entry zero, because the backlog is
paid off - so a finding is a red pipeline on the commit that adds it, and a rule
the table does not name has a budget of zero too.

The two findings that are not defects are marked in the source with sift's own
suppression comment: `G_` is the name the extraction tool looks for, and a
translator's msgid stays on one line so gettext sees the sentence whole.

The count is taken from sift's own output rather than from its exit status:
`xargs' turns a finding and a crash into the same status, and a gate that a
broken linter can satisfy is not a gate.  A run with no summary line, or with
error-level findings, fails whatever the counts say."
  (let* ((rules (string-join (map (compose symbol->string car)
                                  lint-warning-budget)
                             " "))
         (budgets (string-join
                   (map (lambda (entry)
                          (format #f "    ~a) budget=~a ;;"
                                  (car entry) (cdr entry)))
                        lint-warning-budget)
                   "\n"))
         (total (apply + (map cdr lint-warning-budget)))
         (script
          (string-join
           (list "set -eu"
                 "findings=$(mktemp)"
                 (string-append
                  (format #f "~a | xargs -0 sift lint --severity warning"
                          formatted-file-find)
                  " > \"$findings\" 2>&1 || true")
                 "total=$(grep -c \": warning:\" \"$findings\" || true)"
                 "errors=$(grep -c \": error:\" \"$findings\" || true)"
                 "fail=0"
                 (format #f "for rule in ~a; do" rules)
                 "  count=$(grep -c \"warning: \\[$rule\\]\" \"$findings\" || true)"
                 "  case \"$rule\" in"
                 budgets
                 "  esac"
                 "  if [ \"$count\" -gt \"$budget\" ]; then"
                 "    echo \"sift lint: $rule: $count warnings, budget is $budget\" >&2"
                 "    fail=1"
                 "  fi"
                 "done"
                 (format #f "if [ \"$total\" -gt ~a ]; then" total)
                 (string-append
                  "  echo \"sift lint: $total warning-level findings, "
                  (format #f "budget is ~a\" >&2" total))
                 "  fail=1"
                 "fi"
                 "if [ \"$errors\" -gt 0 ]; then"
                 "  echo \"sift lint: $errors error-level findings\" >&2"
                 "  fail=1"
                 "fi"
                 "if ! grep -q \"checked\" \"$findings\"; then"
                 "  echo \"sift lint: the linter did not report on the tree\" >&2"
                 "  head -n 5 \"$findings\" >&2"
                 "  fail=1"
                 "fi"
                 "rm -f \"$findings\""
                 "if [ \"$fail\" -eq 0 ]; then"
                 (string-append
                  "  echo \"sift lint: $total warning-level findings, "
                  (format #f "within the budget of ~a\"" total))
                 "fi"
                 "exit $fail")
           "\n")))
    (time-machine-manifest-shell
     (list "sh" "-c" (format #f "'~a'" script))
     #:verbose? #t)))

(define (ci)
  "Ask the five questions a pipeline asks: formatted, linted, compiling,
passing, and documented.

`maak test' wraps the suite in `guix shell --container', which is what makes it
hermetic on a machine -- and what makes it impossible where the run is already
sandboxed.  A Byggsteg job is itself a container, a second user namespace cannot
be created inside the first, and every pipeline run of this configuration failed
in `call-with-container' before the first test ran because of it.

So this task asks the same questions with the container left to the
caller: `sift check' over the tree, the warning budget, a compile of every
module, and the suite without the wrapper (with a private HOME, so what the
container was protecting still holds).  The suite runs from source in a cache of
its own - `GUILE_AUTO_COMPILE=0' and an empty compiled path - so no worker reads
or writes a `.go' file another worker could be halfway through.  Coverage is not
reported here: nothing in a pipeline reads it, and `genhtml' failing on a machine
that has no lcov is not a fact about the tests.

The fifth question is the reference, and it is asked because nothing else asks
it.  `maak docs' loads every module through dokgen, which refuses a name that is
exported and not defined -- an export left behind by a refactor stops the build
rather than quietly dropping a module from the published page.  It is built
here and published by `deploy', which is the job the pipeline runs next: the
gates come first, so the copy is of a tree that passed, and the build that
fails is the one that never reaches the site.

The formatter is asked first and is the pinned one: the tree was formatted with
it once, in a `style:' commit of its own, so the answer is a fact about the
change under test rather than a diff nobody has applied.  The lint check follows
it, with the same pinned `sift': its budget is the backlog the tree carries, so
a new warning is a red pipeline rather than a number nobody watches."
  (check-formatting)
  (lint)
  (compile)
  ;; The suite runs with a cache of its own.  Guile looks for a compiled module
  ;; before the source beside it, and a clone that is checked out again and again
  ;; keeps the mtime a file had when it was first written: a `palette.scm.go' left
  ;; in the shared cache by an earlier run then beats the `palette.scm' in the
  ;; tree, and the pipeline tests code nobody pushed.  A fresh directory for this
  ;; run is what makes the sources the only thing under test.
  ;;
  ;; `VERITAS_SCAN_DIR' is `./test' for `maak test''s reason: a folder named
  ;; `unit' anywhere under the scan directory is collected, and `dist/' holds the
  ;; package sources a build extracted.
  (time-machine-manifest-container-shell
   (list "sh" "-c"
         (string-append
          ;; The descriptor limit first: see `test'.  A pipeline job is a container
          ;; with a soft limit of 1024, and this suite opens a pipe per command it
          ;; runs - every spec file at once.
          "'ulimit -S -n 4096 2>/dev/null || true\ncache=$(mktemp -d)\n"
          "VERITAS_SCAN_DIR=./test XDG_CACHE_HOME=$cache "
          "GUILE_LOAD_COMPILED_PATH=$cache GUILE_AUTO_COMPILE=0 guile "
          "-L ./src -L ./test -L . "
          "-c \"((@ (veritas runner) run-tests))\"'"))
   #:container? #f
   #:verbose? #t)
  ;; Last, because it is the slowest answer and the least urgent: a tree that
  ;; does not compile has already said so above.
  (docs))

;;; ====== Updating, pins and the read-only views ======
;;;
;;; The four managers and their table are `(heks-linux update)'s; the pins are
;;; `(heks-linux pins)'s.  These tasks run the same code the session's
;;; `heks-update' and `heks-pins' commands run, so a task and a keybinding cannot
;;; disagree about what "up to date" means, and there is one table to read
;;; instead of four reports to scroll back through.

(define (run-heks-command module arguments)
  "Run one heks command from the checkout, in the pinned manifest shell.

The module is named rather than the installed launcher: a task that installed
its own launcher would fail on the machine that does not have it yet, and this
is the task that installs it."
  (time-machine-manifest-shell
   (append (list "guile" "--no-auto-compile" "-L" "./src" "-c"
                 (format #f "'((@ (heks-linux ~a) main) (command-line))'" module))
           arguments)
   #:verbose? #t))

(define (run-heks-expression expression)
  "Evaluate @var{expression} inside the pinned manifest shell."
  (time-machine-manifest-shell
   (list "guile" "--no-auto-compile" "-L" "./src" "-c" expression)
   #:verbose? #t))

(define (update)
  "Update every package manager at once, as one table.

The managers run concurrently and report as they finish: four sequential
updaters spend most of their time waiting on four networks, and waiting on four
networks at once is what makes an update feel like one command rather than four."
  (run-heks-command "update" '()))

(define (check-updates)
  "Report what has an update available, without installing any of it."
  (run-heks-command "update" '("--check")))

(define (pins)
  "Report every pin the tree holds: channels, flake inputs, Maven versions, manifests."
  (run-heks-command "pins" '()))

(define (versions)
  "Print the version catalog beside what the two recipes say.

The catalog is @file{src/heks-linux/versions.scm}: one line per release the tree
builds against.  The table shows it next to the Void template's @code{version=}
and the Debian changelog's first line, which are the copies a build reads."
  (run-heks-expression
   "'((@ (heks-linux packages collection) report-collection-versions))'"))

(define (versions-check)
  "Report where the catalog and the recipes disagree, and exit non-zero when they do.

Read-only and network-free: the check is the catalog against the two files that
copy it, and a tree that has drifted is a build that would install two releases."
  (run-heks-expression
   "'((@ (heks-linux packages collection) check-collection-versions))'"))

(define (versions-update . args)
  "Move one package to a release: the catalog, the template and its changelog.

@code{maak versions-update -- auga-lens 0.3.0}.  The name and the version are the
two arguments after @code{--}, and a call without both is refused before anything
is fetched.  The checksum is measured from the archive the template's
@code{distfiles} names for that release, so the bump needs the network and writes
nothing when the archive cannot be fetched.  The Debian changelog entry it writes
says only that the release moved: the sentence about what changed in it is a
person's."
  (let ((words (filter (lambda (argument)
                         (not (string-prefix? "--" argument)))
                       args)))
    (unless (= (length words) 2)
      (error (string-append "versions-update: name a package and a version:"
                            " maak versions-update -- NAME VERSION")))
    (run-heks-expression
     (format #f
             "'((@ (heks-linux packages collection) bump-collection-version!) ~s ~s)'"
             (first words) (second words)))))

(define (pins-check)
  "Ask each pin's own source what it offers now, changing nothing."
  (run-heks-command "pins" '("--check")))

(define (pins-update)
  "Move every pin to what its source offers now.

Guix channels, Maven versions and manifest pins are rewritten in place; Nix
inputs are handed to `nix flake update', which is the only writer that can move a
revision, a nar hash and a last-modified stamp together."
  (run-heks-command "pins" '("--update")))

(define (audit)
  "Render every surface into a scratch directory and diff it against the live tree.

Read-only: nothing is written, nothing is prompted for, and drift exits non-zero
so a pipeline can hold the answer."
  (run-heks-command "audit" '()))

(define (surfaces)
  "Print the generated surface manifest: surfaces, files, readers and keys."
  (run-heks-command "surface" '()))

(define (doctor)
  "Report each surface against this machine: files, reader programs, keys."
  (run-heks-command "surface" '("--doctor")))

(define (describe)
  "Print the machine-readable description of this desktop."
  (run-heks-command "describe" '()))

(define (system-reconfigure . arguments)
  "Provision this machine system-wide the way the tree declares, and only what it lacks.

Four kinds of state, all of them the mediums' own: the services a Void machine
links into runit's runlevel and the units a Debian machine enables; the groups the
administering account belongs in, per target, because Void's administrator is in
`wheel' and Debian's in `sudo'; the three files that make that membership and the
network mean something - sudo's drop-in, the polkit rule that stops asking the
administrator for a password, and the host firewall, written and loaded with
`nft -f' only when the machine's copy is not the tree's; the ids a rootless
container maps, which an account with no line in /etc/subuid and /etc/subgid is
given with `usermod --add-subuids'; and the tty1 getty parked so greetd owns the
console.  The lists and the text come from
`(heks-linux system)', which is where both image modules get them.

Idempotent and fast, in that order: every probe is a file, a directory listing or
one `id`, so a machine that already matches runs no command and asks for no
password, and one that has drifted runs only what it is missing.  Root is asked
once, before the first command, and only when there is one.  With @code{--dry-run}
the plan is printed and nothing is changed - the same argument `heks-system'
gives, passed through, so it is typed as @code{maak system-reconfigure --
--dry-run}.

What it does not touch is the machine's own policy beyond that ruleset: the
sysctl drop-in and the kernel command line.  A machine that changed its firewall
on purpose does not run this task, the same way it would not run one that
overwrote its own rules."
  (run-heks-command "system" arguments))

(define (profile)
  "Show the profile in force and the parameters it sets."
  (run-heks-command "profile-command" '("show")))

(define (users)
  "List the accounts this checkout declares, and the profile each wears.

The declaration is @file{users.scm}.  A user is a name, or a name with a profile
and the parameters that profile leaves open; see `maak users-check' for the
difference between a declared home and the tree."
  (run-heks-command "users" '("list")))

(define (users-check)
  "Render every declared user's home and report what would change.

Read-only, like `maak audit', and per account: each home is rendered in the
pinned manifest shell with that user's HOME, so the answer is the one an
`apply' would give without touching anyone's files."
  (run-heks-command "users" '("check")))

(define (install-heks-tools)
  "Install the `heks-*' launchers beside the dotfiles."
  (run-heks-expression "'((@ (heks-linux tools) install-heks-tools))'"))

(define (docs-keybindings)
  "Regenerate @file{docs/keybindings.org} from the keybinding table.

The page is a view, not a list: the table in @code{(heks-linux keybindings)} is
the one the two sessions are rendered from, so a chord that reaches a compositor
is a row of the manual, printed in the notation it is written in, and a group with
no heading here is a group the manual does not have."
  (run-heks-expression
   "'((@ (heks-linux keybindings) write-keybindings-doc))'"))

(define (docs-surfaces)
  "Regenerate @file{docs/surfaces.org} from the modules.

The page is a view, not a list: the table is measured by rendering every surface
into a scratch directory, and the key column is joined against the compositors'
own binding tables.  A page edited by hand would be the fourth list this change
was meant to remove."
  (run-heks-expression
   "'((@ (heks-linux surface) write-surfaces-doc))'"))

(define (install-labwc)
  "Write the LabWC session's configuration."
  (run-heks-expression "'((@ (heks-linux labwc) install-labwc-config))'"))

(define (install-kotlin-lsp)
  "Install Kotlin Language Server (by JetBrains)"
  (let* ((release "262.9593.0")
         (download-dest (~ "~a/Downloads/kotlin-lsp-latest.tar.gz" home))
         (extract-dest (~ "~a/Downloads/kotlin-lsp-latest" home))
         (bin-dest (~ "~a/.local/bin/intellij-server" home))
         (server (~ "~a/kotlin-server-~a/bin/intellij-server" extract-dest
                    release)))
    (delete-file-recursively download-dest)
    (delete-file-recursively extract-dest)
    (delete-file-recursively bin-dest)
    (curl-download (~
                    (string-append "https://download-cdn.jetbrains.com/language-server/"
                                   "kotlin-server/~a/kotlin-server-~a.tar.gz")
                    release release)
                   #:output download-dest
                   #:verbose? #t)
    (mkdir-p extract-dest)
    (tar-extract download-dest
                 #:directory extract-dest
                 #:verbose? #t)
    (chmod-file "755" server)
    (ln-s server bin-dest
          #:force? #f)))

(define (validate)
  "Check the formatting, compile and test.

The formatting is *checked* rather than applied: a task whose job is to say
whether the tree is ready is not the task that should be rewriting it, and
`maak fmt' is the one that writes."
  (check-formatting)
  (lint)
  (compile)
  (test))

(define (coverage-report)
  "Make test coverage report."
  ;; A glob and a silenced command: the shell expands the .info files and the
  ;; report's chatter is not the report.  A failure is not a failure either --
  ;; the tests have already run and said what they had to say.
  (run (list "genhtml" "reports/lcov/*.info" "--output-directory"
             "reports/html")
       #:expand? #t
       #:dev-null? #t
       #:allow-failure? #t))

;;; Where the reference is published.  jointhefreeworld.org serves
;;; /srv/http/jointhefreeworld.org/api-docs/<name>/ as
;;; https://jointhefreeworld.org/api-docs/<name>/, which is the link the README
;;; opens and the bar's right click follows; the server has nothing to be told
;;; when a project is added, so publishing a reference is putting its directory
;;; there.
(define (api-docs-directory)
  "Return the directory the published reference is read from."
  (~ "~a/api-docs/~a" deploy-api-docs-dir project-name))

(define (deploy)
  "Publish the API reference and the website to the web directory.

`maak docs' builds the reference and can put it nowhere a reader reaches; this
is the copy that makes
https://jointhefreeworld.org/api-docs/heks-linux/index.html - the link at the
top of the README, and the bar's right click - the page dokgen just wrote
rather than whatever was there when somebody last remembered to copy it.
`maak website' is the same move for the prose: the manual is read at
https://jointhefreeworld.org/heks-linux/, from the pages under `docs/` that the
suite already checks.

CI runs it on every push to trunk, in the job that follows the gates, and that
job lands on the machine that serves the site: a Byggsteg job runs its tasks
where the daemon runs, which is where /srv/http is, so the copy is the
publication rather than a write into a container that is thrown away.

Each directory is emptied first, so a module that was renamed does not leave a
page on the server beside the one that replaced it, and the reference's build is
removed afterwards: what the tree keeps is the source."
  (docs)
  (log-info "publishing doc/api-dist to ~a" (api-docs-directory))
  ;; The parent is made rather than assumed: `cp' creates the directory it is
  ;; given, but not the path above it, and the first project published to a
  ;; server would be the one that fails on the ordering of somebody else's
  ;; deploy.
  (mkdir-p (dirname (api-docs-directory)))
  (delete-file-recursively (api-docs-directory))
  (cp "doc/api-dist" (api-docs-directory))
  (delete-file-recursively "doc")
  (website)
  (log-info "publishing dist/site to ~a" deploy-website-dir)
  (mkdir-p (dirname deploy-website-dir))
  (delete-file-recursively deploy-website-dir)
  (cp "dist/site" deploy-website-dir))

(define (website . args)
  "Render the manual as a website into `dist/site'.

The manual is the pages under `docs/`, the README, the release notes and the
packaging page; this renders each of them to HTML with OrgWebAlchemy, inside a
hygguile frame painted with Olive CSS, beside one stylesheet and the images and
the diagrams the pages draw.  A link between two Org pages becomes the link
between the two pages it points at, an anchor survives the move, and a src block
is a src block - `docs/website.org` is the page that explains the whole of it
and https://jointhefreeworld.org/heks-linux/ is where it is published.

@var{args} go to the renderer, so `maak website -- --output /tmp/site' writes
the site somewhere else; with none, it goes to `dist/site'.

It runs in the development manifest shell, like `maak docs', because it wants
guile-orgwebalchemy, guile-hygguile and guile-olive-css - libraries no machine
rendering its own home needs."
  (run-heks-command "website"
                    (if (null? args) '("--output" "dist/site") args)))

;;; ====== Cutting a release ======
;;;
;;; This tree's version is its tag: there is no version file to bump, so a
;;; release is not a number rewritten in three places.  What it is, is the notes
;;; in NEWS.org - the heading is the release's title and the section under it is
;;; the body - and the questions a tree about to become a release has to answer:
;;; are the notes written, is the gate green, is this the commit the tag should
;;; name.  Everything after that is a command.

(define release-repository
  "https://github.com/jjba23/heks-linux")

(define (release-version-shape? version)
  "Return @code{#t} when @var{version} is a three-part version number.

@example
(release-version-shape? \"11.22.0\")
@result{} #t
@end example"
  (and (string? version)
    (if (string-match "^[0-9]+\\.[0-9]+\\.[0-9]+$" version) #t #f)))

(define (release-notes-from text version)
  "Return @code{(TITLE . SECTION)} for @var{version} in the notes @var{text}.

@var{title} is what the heading calls the release - everything after the dash -
and @var{section} is everything under it up to the next heading, which is the
text a release body carries.  @code{#f} when the notes do not mention
@var{version}: a tag with no notes is a release nobody can read afterwards."
  (let ((heading (~ "* ~a — " version)))
    (let loop ((lines (string-split text #\newline))
               (title #f)
               (section '()))
      (cond
        [(null? lines)
         (and title (cons title (string-trim-both
                                 (string-join (reverse section) "\n"))))]
        [title
          (if (string-prefix? "* " (car lines))
            (cons title (string-trim-both
                         (string-join (reverse section) "\n")))
            (loop (cdr lines) title (cons (car lines) section)))]
        [(string-prefix? heading (car lines))
         (loop (cdr lines)
               (string-trim-both (substring (car lines) (string-length heading)))
               section)]
        [else (loop (cdr lines) #f section)]))))

(define (release-markdown-links line version)
  "Return @var{line} with its Org links written as Markdown links.

A @code{file:} link becomes a link into the tree the tag names, because that is
what a reader of the release can open; a URL stays the URL it was."
  (regexp-substitute/global
   #f
   "\\[\\[([^][]+)\\](\\[([^]]*)\\])?\\]"
   line
   'pre
   (lambda (match)
     (let ((target (match:substring match 1))
           (text (or (match:substring match 3) (match:substring match 1))))
       (cond
         [(string-prefix? "http" target) (~ "[~a](~a)" text target)]
         [(string-prefix? "file:" target)
          (~ "[~a](~a/blob/v~a/~a)" text release-repository version
             (substring target 5))]
         [else text])))
   'post))

(define (release-markdown section version)
  "Return @var{section}, a release from the notes, as the Markdown it reads in.

The notes are Org: a @code{**} subheading is a Markdown @code{##}, an Org link is
a Markdown link, and the line that says when the release was made is dropped -
GitHub puts the date on the release itself."
  (let ((lines (remove (lambda (line) (string-prefix? "Released " line))
                       (string-split section #\newline))))
    (string-trim-both
     (regexp-substitute/global
      #f
      "\n\n\n+"
      (string-join (map (lambda (line)
                          (if (string-prefix? "** " line)
                            (string-append "## " (substring line 3))
                            (release-markdown-links line version)))
                        lines)
                   "\n")
      'pre
      "\n\n"
      'post))))

(define (release-artifacts version directories)
  "Return the files built for @var{version} in @var{directories}.

@var{directories} are where the two builds write: @file{dist/image} for the Void
ISO and the rootfs and @file{dist/image-debian} for the Debian medium.  A file is
this release's when the build named it with the version it carries -
@code{heks-linux-<version>-live.x86_64.iso}, its @code{.sha256}, the rootfs and
its checksum, the Debian ISO - so a directory holding last release's medium
beside this one's answers the question on its own.

A directory that was never built answers nothing, which is not an error: a
release cut before the medium was baked carries the notes."
  (let ((prefix (~ "heks-linux-~a-" version)))
    (sort (append-map
           (lambda (directory)
             (if (file-exists? directory)
               (filter-map
                (lambda (name)
                  (let ((path (~ "~a/~a" directory name)))
                    (and (string-prefix? prefix name)
                      (any (lambda (ext) (string-suffix? ext name))
                           '(".iso" ".tar.xz" ".sha256" ".asc"))
                      path)))
                (scandir directory))
               '()))
           directories)
          string<?)))

;; GitHub caps one release asset at 2 GiB, and this tree's live ISO is 7.5 GiB:
;; "attach the medium" cannot mean the medium.  The task attaches what fits and
;; names what does not - a file that large is a mirror's job, and `maak image`
;; builds it from the tag in one command either way.
(define release-asset-limit
  (* 2 1024 1024 1024))

(define (release-attachable? path)
  "Return @code{#t} when @var{path} is small enough to be a GitHub release asset."
  (<= (stat:size (stat path)) release-asset-limit))

(define release-gpg-key (getenv "HEKS_RELEASE_GPG_KEY"))

(define (release-sign-artifacts artifacts)
  "Sign each checksum of @var{artifacts} when this machine has a key for it.

The digest beside a medium is written by the build that wrote the medium, so it
travels through the same hands; a detached signature over it is the only part of
a download that answers where the file came from.  The key is named by
@env{HEKS_RELEASE_GPG_KEY}, because a machine's default key is an accident.

Returns the signatures made.  A machine with no key named signs nothing and says
so — an unsigned release is a release with one fewer answer, not a failed one."
  (if (or (not release-gpg-key) (string=? release-gpg-key ""))
    (begin
      (log-info "no HEKS_RELEASE_GPG_KEY: the checksums are published unsigned")
      '())
    (filter-map (lambda (artifact)
                  (and (string-suffix? ".sha256" artifact)
                    (let ((signature (~ "~a.asc" artifact)))
                      (run (list "gpg" "--batch" "--yes"
                                 "--local-user" release-gpg-key
                                 "--armor" "--detach-sign"
                                 "--output" signature artifact)
                           #:verbose? #t)
                      signature)))
                artifacts)))

(define (release-body-file body)
  "Write @var{body} to a temporary file and return its name.

@code{mkstemp!} fills the template in place, so the template has to be a mutable
string: a literal is read-only in this Guile, and the first release this task cut
died here after the tag was already pushed."
  (let* ((port (mkstemp! (string-copy "/tmp/heks-release-XXXXXX")))
         (path (port-filename port)))
    (display body port)
    (close-port port)
    path))

(define (release-publish tag version title body artifacts)
  "Open the GitHub release for @var{tag}, with @var{body} as its notes.

The body is the release's section of @file{NEWS.org}, written to a temporary file
and handed over as a file: an argument list is what `run' takes, and a note that
is a thousand words long is a file.  @var{artifacts} are the media built for this
version, and `gh release create' takes them as arguments beside the tag."
  (let ((path (release-body-file body)))
    (run (append (list "gh" "release" "create" tag)
                 artifacts
                 (list "--title" (~ "~a — ~a" version title)
                       "--notes-file" path))
         #:verbose? #t)
    (delete-file path)))

(define (release-artifact-directories)
  "Return the directories the two media builds write their artefacts into."
  '("dist/image" "dist/image-debian"))

(define* (release version . flags)
  "Cut and publish release @var{version} from this tree.

@var{version} is @code{X.Y.Z}, and its notes are in @file{NEWS.org} already: the
heading is the release's title and the section under it is the body the tag and
the GitHub release carry.  A version the notes do not mention is refused rather
than invented.

The order is the one a person would take by hand, with the checks in front of
the steps that cannot be taken back:

- the tree is clean, and this commit is the one that will be tagged;
- @code{maak validate} is green: the format, the lint, the compile and the suite;
- the annotated tag @code{vX.Y.Z} is made, carrying the notes;
- @code{trunk} and the tag are pushed;
- the GitHub release is opened with the notes as its body, and the pipeline that
  push starts publishes the website and the API reference.

@code{--dry-run} prints the title, the body and what it would run, and touches
nothing.

@example
maak release 11.22.0
maak release 11.22.0 -- --dry-run
@end example"
  (let ((tag (~ "v~a" version))
        (dry-run? (and (member "--dry-run" flags) #t)))
    (unless (release-version-shape? version)
      (error (~ "release: ~a is not a version number, which is X.Y.Z" version)))
    (let* ((found (release-notes-from (slurp "NEWS.org") version))
           (title (and found (car found)))
           (body (and found (release-markdown (cdr found) version)))
           (artifacts (release-artifacts version (release-artifact-directories))))
      (unless found
        (error (~ "release: NEWS.org has nothing under `* ~a — ...'; write the notes first"
                  version)))
      (when (git-dirty?)
        (error "release: the tree has changes in it; commit them or stash them first"))
      (when (member tag (git-tags))
        (error (~ "release: ~a is already a tag" tag)))
      (if dry-run?
        (begin
          (format #t "~a — ~a~%~%~a~%~%" version title body)
          (format #t "would run: maak validate, git tag -a ~a, git push origin trunk, ~%~
                      git push origin ~a, gh release create ~a with ~a artefact(s)~%"
                  tag tag tag (length (filter release-attachable? artifacts)))
          (for-each (lambda (artifact)
                      (format #t "  ~a~%" artifact))
                    (filter release-attachable? artifacts))
          (for-each (lambda (artifact)
                      (format #t "  ~a is over GitHub's 2 GiB asset limit: a mirror's job~%"
                              artifact))
                    (remove release-attachable? artifacts)))
        (begin
          (validate)
          (let* ((signatures (release-sign-artifacts artifacts))
                 (all (append artifacts signatures))
                 (attached (filter release-attachable? all)))
            (for-each (lambda (artifact)
                        (format #t "release: ~a is over the 2 GiB asset limit: ~%~
                                    nothing is attached for it - a mirror carries it~%"
                                artifact))
                      (remove release-attachable? all))
            (git-tag tag #:message (~ "~a — ~a\n\n~a" version title body))
            (git (list "push" "origin" "trunk"))
            (git (list "push" "origin" tag))
            (release-publish tag version title body attached)))))))

(define (docs)
  "Generate technical API documentation, and render it as HTML.

Dokgen reads the modules rather than their text, so every exported procedure
that has a docstring is in the reference.  Beside the Texinfo it writes the
stylesheet and the script the page is read with, and a directory of diagrams
for the docstrings that carry one; Texinfo copies neither, so both are put
beside the page that points at them."
  (delete-file-recursively "doc")
  ;; Two calls rather than one `&&' chain, so the renderer only runs where the
  ;; generator succeeded and fails where it happens.
  (time-machine-manifest-shell (list "dokgen" "api"
                                     "--destination" "doc/api"
                                     (~ "./src/~a" project-name))
                               #:verbose? #t)
  (mkdir-p "doc/api-dist")
  (time-machine-manifest-shell (list "texi2any"
                                     "-v"
                                     "--html"
                                     "--no-split"
                                     (~ "--css-ref=~a" api-docs-css-url)
                                     "-I"
                                     "doc/api"
                                     "-c"
                                     (shell-quote
                                      (string-append
                                       "EXTRA_HEAD="
                                       "<link rel=\"stylesheet\" href=\"dokgen.css\">"
                                       "<script src=\"dokgen.js\" defer></script>"))
                                     "-o"
                                     "doc/api-dist/index.html"
                                     "./doc/api/index.texi")
                               #:verbose? #t)
  ;; `dokgen' writes the stylesheet, the script, the bundled Mermaid and the
  ;; chapter's index beside the Texinfo, and `texi2any' copies none of them, so
  ;; the names are read off the directory rather than listed here.
  (for-each (lambda (name)
              (cp (~ "doc/api/~a" name) "doc/api-dist"
                  #:force? #t #:verbose? #t))
            (scandir "doc/api" (lambda (name) (string-prefix? "dokgen" name))))
  (when (file-exists? "doc/api/diagrams")
    (cp "doc/api/diagrams" "doc/api-dist" #:force? #t #:verbose? #t)))

;;; ====== The README's diagrams ======

;;; A diagram is committed twice: the mermaid source under resources/diagrams
;;; and the SVG rendered beside it, so reading a page needs no renderer.
;;; Rendering is a task of its own because the renderer is a JavaScript tool
;;; the pinned manifest shell does not carry; it is found on $PATH, which is
;;; where `npm install --global @mermaid-js/mermaid-cli' puts it.

;;; The look is one file rather than nine headers.  Every diagram is drawn in the
;;; terminal's own palette - near-black ground, phosphor green ink, one monospace
;;; face - because a diagram in a manual about a tiling desktop should look like
;;; the thing it describes.  Changing the look is an edit to `theme.json' and one
;;; `maak diagrams', which is why the source files carry no styling of their own.
(define diagram-theme
  (in-vicinity "resources/diagrams" "theme.json"))

;;; The ground the theme is drawn on.  mmdc sets the page background separately
;;; from the diagram's, so the two are named here and in `theme.json' and must
;;; agree: an SVG left on a transparent page is green ink on somebody's white
;;; README and nothing at all on a dark one.
(define diagram-background
  "#050807")

(define (diagrams)
  "Render every mermaid source under resources/diagrams to the SVG beside it."
  (for-each
   (lambda (name)
     (let* ((source (in-vicinity "resources/diagrams" name))
            (image (string-append (string-drop-right source 4) ".svg")))
       (run (list "mmdc" "-i" source "-o" image
                  "--configFile" diagram-theme
                  "--backgroundColor" diagram-background)
            #:verbose? #t)))
   (scandir "resources/diagrams"
            (lambda (name)
              (and (not (member name '("." "..")))
                (string-suffix? ".mmd" name))))))

;;; ====== The Codeberg backup ======

;;; Everything below writes under `dist/', which git already ignores: a copy of a
;;; forge is an artefact that lives beside the source, not in it.
(define codeberg-backup-dir
  "dist/codeberg")

;;; The accounts to copy, as (KIND . OWNER) pairs.  KIND is the API segment that
;;; lists the repositories, because a user's forge is asked at /users/OWNER/repos
;;; and an organization's at /orgs/OWNER/repos -- two endpoints with one shape.
(define codeberg-accounts
  '((users . "jjba23") (orgs . "jjba23-project-graveyard")))

;;; Repositories asked for per API page.  Forgejo caps a page at 50, so this is
;;; that cap rather than a preference: asking for more is answered with 50 and a
;;; page count that does not add up.
(define codeberg-page-limit
  50)

;;; How many repositories are copied at once.  A clone spends nearly all of its
;;; time waiting on the forge, so the useful number is a small multiple of what a
;;; disk wants rather than one job per core: the hundred-odd repositories here
;;; arrive in minutes instead of the quarter of an hour they take one after
;;; another, and the console still reads as a list of what was copied.
(define codeberg-copy-workers
  8)

;;; How many times one repository is tried before it is reported as missing.  The
;;; failure a clone runs into is rarely about the repository: the transport
;;; answers with a reset connection, an early EOF or a pack that never arrived,
;;; and the same command a moment later succeeds -- five of the hundred and
;;; seventeen here failed exactly once each on the first run of this task, and
;;; eight simultaneous transfers are the likely reason.  A clone that dies leaves
;;; nothing behind, so a retry starts from a clean directory.
(define codeberg-copy-attempts
  3)

(define (codeberg-token)
  "Return the token to read the API with, or #f when none is exported.

Without a token the API answers with the public repositories only, which is a
copy of what anyone can already clone.  Exporting CODEBERG_TOKEN is what makes
the copy complete for an account that also has private ones.  The token is read
from the environment and written nowhere: not into a clone's @file{.git/config}
-- which would end up inside the archive this task writes -- and not into a
printed command line, because a dry run omits it instead of showing it."
  (let ((token (getenv "CODEBERG_TOKEN")))
    (and token
      (not (string=? "" token)) token)))

(define (codeberg-credentials!)
  "Point this process's git at CODEBERG_TOKEN, when one is exported.

git takes @code{http.extraHeader} from the @code{GIT_CONFIG_*} environment, so a
private repository clones over exactly the https URL the API published.  The
alternative -- a token in the URL -- is recorded in the clone's remote and would
be archived along with it, and the alternative to that, a token on the command
line, is a token in every log of the run."
  (let ((token (codeberg-token)))
    (when token
      (setenv "GIT_CONFIG_COUNT" "1")
      (setenv "GIT_CONFIG_KEY_0" "http.extraHeader")
      (setenv "GIT_CONFIG_VALUE_0"
              (~ "Authorization: token ~a" token)))))

(define (codeberg-api-url kind owner page)
  "Return the API URL that lists PAGE of OWNER's repositories."
  (~ "https://codeberg.org/api/v1/~a/~a/repos?limit=~a&page=~a" kind owner
     codeberg-page-limit page))

(define (codeberg-repository-page kind owner page)
  "Return PAGE of OWNER's repositories, as JSON objects.

A page is a JSON array, which guile-json hands over as a vector.  An empty body
is what a dry run gets, since the request is printed rather than made; anything
that is not an array ends the listing the same way, because `curl-text' already
raised for the answers that are errors."
  (let* ((token (codeberg-token))
         (headers (if (and token
                        (not (dry-run?)))
                    (list (~ "Authorization: token ~a" token))
                    '()))
         (body (curl-text (codeberg-api-url kind owner page)
                          #:headers headers
                          #:timeout 60
                          #:retry 3))
         (value (if (string=? ""
                              (string-trim-both body))
                  '()
                  (codeberg-json->scm body))))
    (if (vector? value)
      (vector->list value)
      '())))

(define (codeberg-json->scm text)
  "Parse @var{text}, one page of the API's answer, as JSON.

guile-json is in the development manifest, not in the profile that `maak'
itself runs from, so it is loaded here instead of imported at the top of this
file.  An import there is what broke every task on a machine without it:
`maak' loads this file before it runs anything, so a missing module took
`maak home-reconfigure' down with it.  Loading it where it is used keeps the
cost, and the failure, inside the one task that needs it."
  (let ((module (resolve-module '(json)
                                #:ensure #f)))
    (unless module
      (error (string-append
              "The Codeberg backup needs guile-json, which the manifest shell provides; "
              "run it inside `guix time-machine --channels=channels.scm -- shell -m "
              "manifest.scm'")))
    ((module-ref module
                 'json->scm)
     (open-input-string text))))

(define (codeberg-repository-row repository)
  "Return REPOSITORY as an (OWNER NAME CLONE-URL) row.

The owner comes from the full name rather than from the nested owner object,
because it is the segment the copy is filed under and the two agree:
@code{jjba23/wolk-jjba} is a row that clones into @code{jjba23/wolk-jjba}."
  (let* ((full-name (assoc-ref repository "full_name"))
         (parts (string-split full-name #\/)))
    (list (car parts)
          (or (assoc-ref repository "name")
            (cadr parts))
          (assoc-ref repository "clone_url"))))

(define (codeberg-repository-rows kind owner)
  "Return every repository of OWNER as rows, following the pages of the API.

How many there are travels in a header this task does not read, so pages are
asked for until one comes back short: the two accounts behind this file are 60
and 57 repositories, four requests, and the second request of each is the one
that answers with less than a full page."
  (let loop
    ((page 1)
     (rows '()))
    (let* ((repositories (codeberg-repository-page kind owner page))
           (rows (append rows
                         (map codeberg-repository-row repositories))))
      (if (< (length repositories) codeberg-page-limit) rows
        (loop (+ page 1) rows)))))

(define (codeberg-copy-argv row root)
  "Return the command that copies ROW's repository into ROOT.

A repository that is already there is fetched instead of cloned again, so a
second run on the same day brings that day's copy up to date rather than moving
gigabytes it already has.  `--prune` is what makes the copy notice a branch
deleted upstream, `--tags` brings the tags along with the commits, and `--all`
reaches every remote a checkout has, not only the origin a clone made.

Both commands are quiet, and that is what makes the copy safe to run beside
itself: eight `git clone' progress bars drawn on one terminal are not progress,
they are a blur, so the pool that runs these says which repository landed
instead (see `codeberg-copy-repositories').  A failure still speaks -- git
reports that on standard error whether or not it was asked to be quiet.

The destination's directory is made here, before the command is started: a
clone creates the repository directory itself but not the account above it, and
`mkdir -p' over a directory that is already there would spend a line of the log
saying so."
  (let* ((owner (car row))
         (name (cadr row))
         (url (caddr row))
         (destination (~ "~a/~a/~a" root owner name)))
    (if (file-exists? (~ "~a/.git" destination))
      (git-argv (list "fetch" "--quiet" "--all" "--prune" "--tags")
                #:directory destination)
      (begin
        (unless (file-exists? (dirname destination))
          (mkdir-p (dirname destination)))
        (list "git" "clone" "--quiet" url destination)))))

(define (codeberg-copy-repositories rows root)
  "Copy ROWS into ROOT, `codeberg-copy-workers' of them at a time.

The copies are maak jobs and not Guile threads.  Every `git' is a child process,
and Guile documents forking from a process that other threads are running in as
unspecified -- it says so once per fork, and the race it is warning about is the
kind that shows up as one clone in a hundred hanging forever.  A job is forked
and reaped by the task itself, so the parallelism lives in the children and the
Scheme side stays single-threaded.

One queue rather than a slice of the list per worker: the repositories behind
this file run from a few kilobytes to half a gigabyte, and a slice hands one
worker every large repository while another finishes in seconds.  The loop below
starts a copy whenever a slot is free and then asks each running job whether it
has landed, which costs one `waitpid' per job every few hundred milliseconds and
is the price of not having a thread that can be woken by its own child.

Failures are values here rather than exceptions: a job's exit code is read when
it is reaped, so a repository the forge refuses to hand over cannot stop the
other hundred.  One that fails is tried again, `codeberg-copy-attempts' times in
all, before it is reported -- the errors a clone actually meets are transport
errors, and they pass as quickly as they arrive.  What is still missing then
comes back sorted by name, so the report at the end of the task names the same
repositories in the same order whatever order they finished in.

The queue holds `(ROW . ATTEMPT)' pairs rather than rows: a row that is tried
again carries the number of the try with it, which is the whole difference
between a retry and a loop that never ends."
  (let ((total (length rows)))
    (let loop
      ((pending (map (lambda (row)
                       (cons row 1)) rows))
       (running '())
       (failed '())
       (done 0))
      (cond
        [(and (null? pending)
           (null? running))
         (sort failed
               (lambda (a b)
                 (string<? (~ "~a/~a"
                              (car a)
                              (cadr a))
                           (~ "~a/~a"
                              (car b)
                              (cadr b)))))]
        [(and (pair? pending)
           (< (length running) codeberg-copy-workers))
         (let* ((item (car pending))
                (row (car item))
                (attempt (cdr item))
                (job (run (codeberg-copy-argv row root)
                          #:async? #t)))
           (if (job? job)
             (begin
               (log-info "  copying ~a/~a"
                         (car row)
                         (cadr row))
               (loop (cdr pending)
                     (cons (list row job attempt) running) failed done))
             ;; A dry run prints the command and hands back #t rather than a
             ;; job: there is nothing to wait for, so the slot frees at once.
             (loop (cdr pending) running failed
                   (+ done 1))))]
        [else (let ((landed (find (compose job-done? cadr) running)))
                (if landed
                  (let* ((row (car landed))
                         (attempt (caddr landed))
                         (copied? (wait-job (cadr landed))))
                    (cond
                      [copied? (log-info "  [~a/~a] copied ~a/~a"
                                         (+ done 1) total
                                         (car row)
                                         (cadr row))
                        (loop pending
                              (delq landed running) failed
                              (+ done 1))]
                      [(< attempt codeberg-copy-attempts)
                       (log-info "  retrying ~a/~a (attempt ~a of ~a)"
                                 (car row)
                                 (cadr row)
                                 (+ attempt 1) codeberg-copy-attempts)
                       ;; To the back of the queue, not the front: what a failed
                       ;; clone needs is a moment, and the rows still waiting are
                       ;; that moment -- retrying at once against a forge that is
                       ;; refusing connections spends every attempt in a second.
                       (loop (append pending
                                     (list (cons row
                                                 (+ attempt 1))))
                             (delq landed running) failed done)]
                      [else (log-info "  [~a/~a] FAILED ~a/~a"
                                      (+ done 1) total
                                      (car row)
                                      (cadr row))
                        (loop pending
                              (delq landed running)
                              (cons row failed)
                              (+ done 1))]))
                  (begin
                    (usleep 200000)
                    (loop pending running failed done))))]))))

(define (backup-codeberg)
  "Copy every repository of the Codeberg accounts and pack the copy into a tarball.

The accounts are `codeberg-accounts' -- a personal forge and the organization
its archived projects were moved to -- and the API is what names their
repositories, so a repository created since the last run is in the next backup
without this file being edited.

One directory per day: `dist/codeberg/<day>/<owner>/<name>' holds full clones,
every branch and every tag of them, and `dist/codeberg/codeberg-backup-<day>.tar.gz'
is that whole tree packed into one file.  The tarball carries the day as its
top-level directory, so unpacking two of them side by side cannot merge one
day's copy into another's, and it is written beside the tree rather than into
it, which is what tar needs to read the tree without growing the file it is
reading.

The copies run `codeberg-copy-workers' at a time, claiming repositories from a
queue of their own, so the half-gigabyte repository is copied beside a hundred
small ones instead of in front of them, and every repository that lands is
logged with its count as it does.

A repository that could not be copied does not stop the run: the archive is
written from what did arrive and the task then fails, naming what is missing, so
the copy is never quietly short of a repository.  Each repository is tried
`codeberg-copy-attempts' times first, because what goes wrong is the network
rather than the repository.  Export CODEBERG_TOKEN to include private
repositories; without it the API answers with the public ones, and every clone
is a full one, so a run that is interrupted is resumed by the fetch the next run
does rather than from the first repository again."
  (codeberg-credentials!)
  (let* ((day (strftime "%Y-%m-%d"
                        (localtime (current-time))))
         (root (~ "~a/~a" codeberg-backup-dir day))
         (archive (~ "~a/codeberg-backup-~a.tar.gz" codeberg-backup-dir day))
         (rows (append-map (lambda (account)
                             (codeberg-repository-rows (car account)
                                                       (cdr account)))
                           codeberg-accounts)))
    (cond
      [(null? rows)
       ;; A dry run prints the API request and reads no answer, so the only
       ;; thing it can honestly say is that there is nothing to iterate over.
       (if (dry-run?)
         (log-info
          "The repositories are only known at run time: nothing to copy or pack in a dry run.")
         (raise-maak-error "Codeberg named no repositories to copy"
                           #:hint (string-append
                                   "Check the network, and CODEBERG_TOKEN when the"
                                   " repositories are private.")))]
      [else (mkdir-p root)
        (log-info "Copying ~a repositories into ~a with ~a at a time"
                  (length rows) root
                  (min codeberg-copy-workers
                       (length rows)))
        (let ((failed (codeberg-copy-repositories rows root)))
          (log-info "Packing the copy into ~a" archive)
          (tar-create archive
                      (list day)
                      #:directory codeberg-backup-dir)
          (if (null? failed)
            (log-info "Copied and packed all ~a repositories"
                      (length rows))
            (raise-maak-error (~
                               "~a of ~a repositories could not be copied"
                               (length failed)
                               (length rows))
                              #:hint (~
                                      "~a was written without them: ~a"
                                      archive
                                      (string-join (map (lambda (row)
                                                          (~ "~a/~a"
                                                             (car row)
                                                             (cadr row)))
                                                        failed) ", ")))))])))

;;; ====== Agent skills ======

;;; AGENTS.md is generated, never edited by hand.  The section has two halves:
;;; the data below, which is this project's, and the task itself, which is not.
;;; Another repository copies the whole section and replaces the data - the
;;; header, the pinned skills (repository, commit, path, licence) and the
;;; practices - and `maak agents' writes its own AGENTS.md.  Regeneration is
;;; deterministic: the same pins and the same text produce the same file, byte
;;; for byte, and it needs nothing but curl.  The skill URLs assume GitHub, so a
;;; skill hosted elsewhere needs a URL of its own.

(define ponytail-commit
  "96608e078b2d5ea607c5c3b8b5a54d1c1fba6846")

(define tdd-commit
  "22f0b463e7a5e579904dd6211a520321035526f7")

;;; Name, repository, commit, the path the repository keeps the skill at and the
;;; licence.  A skill arrives whole: trimming it means scanning for headings, and
;;; such a scan cannot tell a heading from a `##' line inside a code fence.
(define agent-skills
  (list (list "ponytail"
              "DietrichGebert/ponytail"
              ponytail-commit
              "skills/ponytail/SKILL.md"
              "MIT")
        (list "test-driven-development"
              "obra/superpowers"
              tdd-commit
              "skills/test-driven-development/SKILL.md"
              "MIT")))

(define agent-skills-dir
  "reports/agent-skills")

(define agents-header
  "# AGENTS.md

Generated by `maak agents` from the pinned skills and the practices in
`maak.scm`; edit that task, never this file.  The pins and the text are the whole
input, so regenerating gives the same document.  The repository's own rules win
over general advice, and the narrowest rule here wins over the broadest.
")

;;; Practices this project keeps.  They are short on purpose: a rule a reader
;;; checks in a second is a rule that gets followed.  The pinned skills are the
;;; long form of the same habits.
(define agent-practices
  (list
   "## Documentation

- Every user-visible change reaches the documentation: the page that owns the
  feature, the manual page for a flag or an environment variable, and the
  release notes under the unreleased heading.
- Keep the table of contents in step with the headings.  A section with no entry
  is a section nobody finds.
- The guide is Org: one `*` heading per page, `**` for sections, `#+TITLE` and
  `#+EMAIL` at the top, a `CUSTOM_ID` on anything linked from elsewhere, and
  `file:` links between pages.
- Explain why and when, never what: the code already says what.  A docstring's
  first line works as a summary on its own.
- Spell an identifier the way the code spells it - the exact name, not a
  description of it.
- An example must run as written, copied from a real invocation.
- No promises about the future and no changelog in the guide; history lives in
  the release notes.
"
   "## Security

- No secrets in the tree.  Tokens, keys and passwords arrive through the
  environment, and no recipe, workflow or example embeds one.
- Validate at the edge: anything from a file, a report, a path or a subprocess
  is untrusted until it has been checked.
- Never build a shell string out of data.  Tasks pass argument lists, and Guile
  calls `(system \"program\" \"arg\")` or `open-pipe*`, never a command
  assembled with `string-append`.
- Do not `eval` or `read` input you did not write; parse with `(json)` or a
  reader built for the format.
- Escape what leaves the process: a name that came from input is escaped when
  it is written to XML, HTML or a data file.
- Fail closed.  A file that cannot be read is an error, not an empty result.
- Input never chooses the path of a written file; writes stay inside the
  directory reserved for them.
- A dependency is a security decision: it must be needed, MIT compatible and
  pinned.
- Report a vulnerability privately, not in a public issue.
"
   "## Performance

- Measure first.  A before and after belongs in the benchmark, and a speedup
  claimed without a number is not a speedup.
- Prefer not doing the work: cache it, skip it, batch it, or delete the call,
  before making the call faster.
- Then the algorithm, then the data structure (hash table, vector), then the
  micro-optimisation.  In that order, for that reason.
- Guile specifics: keep module resolution and long `assoc` chains out of loops,
  use `#:declarative?` modules and compiled `.go` files at startup, and reach
  for `statprof` instead of guessing where the time goes.
- A shortcut that buys speed costs clarity; it gets a measurement and a
  `shortcut:` comment saying what it costs and when to revisit it.
- Coverage instrumentation is slow by design: iterate without it, and measure
  before finishing.
"
   "## Architecture decisions

- A decision that is expensive to reverse gets a short record: the context, the
  decision, the consequences, and the alternatives that lost.  A small decision
  belongs in the commit body instead.
- Two paragraphs beat a design document; record the choice while it is still a
  choice, not after it has become a fact.
- An accepted record is not rewritten.  Supersede it with a new one and link the
  two directions.
- The record lives next to its subject: the documentation for anything a user
  would notice, the release notes for the release-level result.
- Changes to the public API, a file format, the pipeline or the licence get this
  treatment at a minimum in the commit body.
"
   "## Semantic versioning

- The project follows SemVer 2.0.0 for its public API: the exported functions,
  the CLI flags and environment variables, and the shape of its file formats.
- A breaking change bumps MAJOR, a new feature MINOR, a fix PATCH.  A new export
  is MINOR; removing or changing one is MAJOR.
- One version string, named everywhere it appears: the source, the build
  recipes, the manual page and the packaging.
- A release is a dated release-notes section, an annotated `vX.Y.Z` tag on the
  release commit, and a packaging checksum updated afterwards from the published
  archive.
"
   "## Conventional commits

- `type(scope): summary`, imperative, lower case, no full stop, about seventy
  characters.
- Types in use: `feat`, `fix`, `perf`, `refactor`, `test`, `docs`, `build`, `ci`,
  `chore`.  A `!` after the type or a `BREAKING CHANGE:` footer marks a MAJOR
  change, and says what breaks.
- The subject says what changed.  The body says why, and what was rejected.
- One logical change per commit: a refactor and a fix travel apart, so either
  can be reverted alone.
- Run the full validation task before committing, and never commit a red suite
  without saying so in the message.
- Reference the issue in the footer - `Closes #12` - not in the subject.
"
   "## Functional programming and immutability

- Pure functions in the core, effects at the edges.  Whatever touches the file
  system or the clock sits at the edge; the core does not.
- Prefer `let` and new values to `set!`.  Build results with `map`, `filter`,
  `fold` and named `let`, not with index loops that push into a list.
- A record is a value: construct a new one instead of mutating a shared one, and
  pass configuration as arguments or parameters rather than as globals.
- Handle an exception at the boundary: catch it there, turn it into a result
  record, and let the caller decide what it means.
- A function that both computes and prints is two functions.
- Temporary effects - a changed directory, a bound environment variable - go
  through `dynamic-wind`.
- Prefer the expression style: `if` and `cond` that return a value, not a branch
  that assigns one.
"
   "## Do not reinvent the wheel

- Guile's standard library first: `(ice-9 ...)` for the runtime, `(srfi srfi-1)`
  for lists, `(srfi srfi-9)` for records, `(srfi srfi-13)` for strings, `(json)`
  for JSON.  The project already depends on all of them.
- Then this codebase: read the existing modules before writing a helper, and use
  the one that is nearly right instead of adding a second one.
- A new dependency needs a reason the standard library cannot meet, a licence
  the project can carry, and a paragraph in the commit body.
- Prefer deleting a special case to writing code that handles it.
- The best diff removes lines and keeps the behaviour; the second best is a
  small diff that is obvious a year later.
"))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path
                        (lambda (port)
                          (let loop ((lines '())
                                     (line (read-line port)))
                            (if (eof-object? line)
                              (string-concatenate-reverse lines)
                              (loop (cons (string-append line "\n") lines)
                                    (read-line port)))))))

(define (fetch-skill name repository commit path)
  "Download one skill pinned at @var{commit}, into the reports tree.

  Returns the skill's text."
  (let ((target (~ "~a/~a.md" agent-skills-dir name))
        (url (~ "https://raw.githubusercontent.com/~a/~a/~a"
                repository commit path)))
    (run (list "curl" "--fail" "--silent" "--show-error" "--location"
               "--output" target url)
         #:verbose? #t)
    (slurp target)))

(define (agents)
  "Regenerate AGENTS.md from the pinned skills and the practices."
  (run (list "mkdir" "-p" agent-skills-dir))
  ;; Every download happens before the file is opened, so a fetch that fails
  ;; leaves the previous AGENTS.md in place rather than a half-written one.
  (let ((skills (map (lambda (skill)
                       (append skill
                               (list (fetch-skill (list-ref skill 0)
                                                  (list-ref skill 1)
                                                  (list-ref skill 2)
                                                  (list-ref skill 3)))))
                     agent-skills)))
    (call-with-output-file "AGENTS.md"
                           (lambda (port)
                             (display agents-header port)
                             (for-each (lambda (skill)
                                         (format port
                                                 "~%## ~a~%~%`~a` at `~a`, `~a`, ~a licensed.~%"
                                                 (list-ref skill 0)
                                                 (list-ref skill 1)
                                                 (list-ref skill 2)
                                                 (list-ref skill 3)
                                                 (list-ref skill 4))
                                         (newline port)
                                         (display (list-ref skill 5) port))
                                       skills)
                             (for-each (lambda (practice)
                                         (newline port)
                                         (display practice port))
                                       agent-practices)))))
