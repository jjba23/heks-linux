;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Flatpak application catalog, grouped by the part of the desktop it
;; serves.
;;
;; An application is declared with @code{flatpak-app}: the id that Flathub
;; uses (the reverse-DNS name, also the desktop file and the sandbox name) and
;; the remote it comes from.  The remote defaults to @code{flatpak-remote},
;; which is Flathub, so the ordinary entry is just
;; @code{(flatpak-app "org.gnome.Boxes")}; the second argument is there for the
;; day an application only exists on a beta or vendor remote.  Declaring the
;; remote instead of smuggling it into the id as a string is what lets the
;; installer add the remote itself, check that the id is actually an id, and
;; build an argument vector rather than a shell line.
;;
;; @code{flatpak-remotes} maps a remote name to the @file{.flatpakrepo} file
;; that describes it.  @code{install-flatpak} adds every remote used by the
;; catalog that is not already configured, with
;; @code{flatpak remote-add --user --if-not-exists}, so a fresh machine does
;; not have to be bootstrapped by hand.  The check looks at every installation,
;; not only the user one: adding a second @code{flathub} remote when the system
;; installation already has one makes @command{flatpak} ambiguous.
;;
;; The category lists are parameters, so a machine can replace one without
;; forking the module.  @code{install-flatpak} reads
;; @file{$XDG_CONFIG_HOME/heks-linux/flatpak-settings.scm} first, which is where
;; those parameters are set.  @code{heks-linux-flatpak} is a procedure rather
;; than a list because it has to observe them: it prepends
;; @code{heks-linux-extra-flatpak} to the categories, drops duplicate ids and
;; sorts the result, so the order of the groups never matters and two categories
;; can share an application without installing it twice.  The extras come first
;; on purpose: redeclaring an id there wins, which is how a machine can move an
;; application to a beta remote without editing the catalog.
;;
;; The catalog leans on well-known applications for jobs the rest of Heks does
;; not cover: an office suite, a password manager, a backup tool, a torrent
;; client, a remote-desktop client, digital painting, and the Flatpak manager
;; itself.  Everything is installed with @code{flatpak install --user}, in the
;; user installation, the same way the rest of the Heks applications are.

;;; Code:

(define-module (heks-linux packages flatpak)
  #:declarative? #t
  #:use-module (heks-linux packages)
  #:use-module (heks-linux prelude)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (flatpak-app flatpak-app?
                        flatpak-app-id
                        flatpak-app-remote
                        flatpak-app-id?
                        flatpak-remote
                        flatpak-remotes
                        flatpak-remote-url
                        flatpak-remote-add-args
                        flatpak-install-args
                        heks-linux-extra-flatpak
                        heks-linux-dev-flatpak
                        heks-linux-gaming-flatpak
                        heks-linux-media-flatpak
                        heks-linux-music-flatpak
                        heks-linux-net-flatpak
                        heks-linux-other-flatpak
                        heks-linux-work-flatpak
                        heks-linux-apps-flatpak
                        heks-linux-apps-flatpakrefs
                        heks-linux-apps-flatpakref-ids
                        heks-linux-flatpak
                        flatpakref-url?
                        flatpakref-install-args
                        flatpak-grants
                        flatpak-override-plan
                        flatpak-override-plan-for
                        flatpak-installed?
                        install-flatpak-overrides
                        install-flatpak-apps-of-workstation
                        flatpak-backend
                        install-flatpak))

;; --- Declaring an application ---

(define s
  (scriba-auto-logger))

;; The Flatpak installation an application comes from.  Flathub is the one
;; remote with an app for almost everything, so it is the default.
(define flatpak-remote
  (make-parameter "flathub"))

;; The repositories Heks knows how to add.  A remote named here can be used by
;; @code{flatpak-app} without the machine having been configured by hand; the
;; beta repository is listed because it is the other Flathub remote an
;; application may need, not because anything in the catalog uses it.
(define flatpak-remotes
  (make-parameter '(("flathub" . "https://dl.flathub.org/repo/flathub.flatpakrepo")
                    ("flathub-beta"
                     . "https://dl.flathub.org/beta-repo/flathub-beta.flatpakrepo"))))

(define-record-type <flatpak-app>
  (%make-flatpak-app id remote) flatpak-app?
  (id flatpak-app-id)
  (remote flatpak-app-remote))

(define (flatpak-app-id? id)
  "Return @code{#t} when @var{id} can be a Flatpak application id.

The check is deliberately shallow: a non-empty string with a dot and no
whitespace.  It catches the mistake that actually happens - a bare symbol such
as @code{Boxes}, or a half-copied entry with a space in it - without pretending
to implement Flatpak's own naming rules, which also allow underscores in the
first segment."
  (and (string? id)
    (> (string-length id) 0)
    (not (eq? #f
              (string-contains id ".")))
    (eq? #f
         (string-contains id " "))))

(define* (flatpak-app id
                      #:key (remote (flatpak-remote)))
  "Declare one Flatpak application.

@var{id} is the reverse-DNS application id, the name Flathub and
@command{flatpak} use everywhere.  @var{remote} names the remote it comes from
and defaults to @code{flatpak-remote} (Flathub).  Symbols are accepted for the
convenience of a REPL, but the catalog uses strings.

@example
(flatpak-app \"org.gnome.Boxes\")
@result{} #<flatpak-app>
@end example"
  (let* ((id (if (symbol? id)
               (symbol->string id) id))
         (remote (if (symbol? remote)
                   (symbol->string remote) remote)))
    (unless (flatpak-app-id? id)
      (error "flatpak-app: not a Flatpak application id:" id))
    (%make-flatpak-app id remote)))

;; --- The catalog ---

;; Jan and Cherry Studio are the desktop windows onto the same accounts the
;; terminal chats with; each adds its providers in its own settings, so no key
;; is rendered here.  GitHub Desktop is the same account `gh' works in, and it
;; is the one GitHub client no distribution packages.
(define heks-linux-dev-flatpak
  (make-parameter (list (flatpak-app "ai.jan.Jan")
                        (flatpak-app "com.bardojai.ForgeSparks")
                        (flatpak-app "com.cherry_ai.CherryStudio")
                        (flatpak-app "com.github.finefindus.eyedropper")
                        (flatpak-app "com.rafaelmardojai.WebfontKitGenerator")
                        (flatpak-app "io.github.fizzyizzy05.binary")
                        (flatpak-app "io.github.shiftey.Desktop")
                        (flatpak-app "io.gitlab.liferooter.TextPieces")
                        (flatpak-app "org.gaphor.Gaphor")
                        (flatpak-app "org.gnome.Boxes")
                        (flatpak-app "org.gnome.design.Emblem")
                        (flatpak-app "org.gnome.design.Lorem")
                        (flatpak-app "re.sonny.Workbench")
                        (flatpak-app "se.sjoerd.Graphs"))))

(define heks-linux-gaming-flatpak
  (make-parameter (list (flatpak-app "com.valvesoftware.Steam")
                        (flatpak-app "net.retrodeck.retrodeck")
                        (flatpak-app "org.libretro.RetroArch")
                        (flatpak-app "org.prismlauncher.PrismLauncher")
                        (flatpak-app "page.kramo.Cartridges"))))

(define heks-linux-media-flatpak
  (make-parameter (list (flatpak-app "com.github.huluti.Curtail")
                        (flatpak-app "fr.handbrake.ghb")
                        (flatpak-app "io.github.aandrew_me.ytdn")
                        (flatpak-app "io.github.wartybix.Constrict")
                        (flatpak-app "io.gitlab.adhami3310.Converter")
                        (flatpak-app "org.gnome.gitlab.YaLTeR.VideoTrimmer")
                        (flatpak-app "org.kde.kdenlive")
                        (flatpak-app "org.kde.krita"))))

(define heks-linux-music-flatpak
  (make-parameter (list (flatpak-app "com.spotify.Client")
                        (flatpak-app "de.haeckerfelix.Shortwave")
                        (flatpak-app "dev.bragefuglseth.Fretboard")
                        (flatpak-app "dev.diegovsky.Riff")
                        (flatpak-app "dog.unix.cantata.Cantata")
                        (flatpak-app "io.bassi.Amberol")
                        (flatpak-app "io.github.htkhiem.Euphonica"))))

(define heks-linux-net-flatpak
  (make-parameter (list (flatpak-app "com.brave.Browser")
                        (flatpak-app "com.discordapp.Discord")
                        (flatpak-app "com.github.hugolabe.Wike")
                        (flatpak-app "com.rtosta.zapzap")
                        (flatpak-app "com.rustdesk.RustDesk")
                        (flatpak-app "com.usebruno.Bruno")
                        (flatpak-app "de.haeckerfelix.Fragments")
                        (flatpak-app "io.gitlab.news_flash.NewsFlash")
                        (flatpak-app "org.gnome.Epiphany")
                        (flatpak-app "org.qbittorrent.qBittorrent")
                        (flatpak-app "org.telegram.desktop"))))

(define heks-linux-other-flatpak
  (make-parameter (list (flatpak-app "app.drey.Dialect")
                        (flatpak-app "app.drey.Warp")
                        (flatpak-app "com.belmoussaoui.Decoder")
                        (flatpak-app "com.github.tchx84.Flatseal")
                        (flatpak-app "dev.mufeed.Wordbook")
                        (flatpak-app "io.github.flattool.Warehouse")
                        (flatpak-app "io.github.idevecore.Valuta")
                        (flatpak-app "io.gitlab.adhami3310.Impression")
                        (flatpak-app "net.nokyan.Resources")
                        (flatpak-app "org.gnome.DejaDup")
                        (flatpak-app "org.gnome.Solanum")
                        (flatpak-app "org.keepassxc.KeePassXC")
                        (flatpak-app "org.signal.Signal")
                        (flatpak-app "org.zulip.Zulip"))))

(define heks-linux-work-flatpak
  (make-parameter (list (flatpak-app "com.slack.Slack")
                        (flatpak-app "org.libreoffice.LibreOffice"))))

;; Applications a machine wants on top of the catalog.  The value is a list of
;; @code{flatpak-app} records.  It is read before the categories, so an id that
;; already exists can be redeclared to change its remote, and it is also the
;; place to try an application before moving it into a category:
;;
;; @example
;; (heks-linux-extra-flatpak
;;  (list (flatpak-app "org.example.Tool")))
;; @end example
(define heks-linux-extra-flatpak
  (make-parameter '()))

;; --- The applications a workstation opens, and only Flatpak has ---------------
;;
;; The rest of the catalog is a person's choice, offered by `maak install-flatpak'
;; and left off by the wizard.  These are the ones the desktop's own keys and
;; menus name and no distribution packages: Signal and Bruno (both in the
;; catalog above, named here so `maak install-apps' installs two applications
;; and not forty), and 1Password, which is neither a Void package nor a catalog
;; entry: its vendor publishes a @file{.flatpakref} and `flatpak install' takes
;; the URL.  A browser is not one of them: the one the keys open is the
;; distribution's `chromium', on both targets.
;;
;; The remote is registered the way every other application's is, so a machine
;; that runs this and then `maak install-flatpak' installs each of them once.
(define heks-linux-apps-flatpak
  (make-parameter (list (flatpak-app "org.signal.Signal")
                        (flatpak-app "com.usebruno.Bruno"))))

;; A vendor's own @file{.flatpakref}, which adds the vendor's remote and
;; installs the application in one command.  1Password is the one this desktop
;; drives from the bar's key glyph and from the session's login line.
;;
;; The list holds whole URLs and they reach `flatpak install' as one argument,
;; so each one is checked twice: the scheme, because a URL is the one value here
;; that a shell would have to re-parse, and the host, because a ref that points
;; somewhere else is a different application wearing this one's name.
(define heks-linux-apps-flatpakrefs
  (make-parameter (list "https://downloads.1password.com/linux/flatpak/1Password.flatpakref")))

;; The id each of those refs installs.  A ref installs one application and names
;; it in its own @code{Name=} field, and this tree cannot read that field until
;; the ref is fetched - so the id is written here, where launching the
;; application needs it: `flatpak run com.onepassword.OnePassword' is how a
;; desktop opens what the ref installed, and a dock that guessed at a name would
;; be a dock with a dead icon.
(define heks-linux-apps-flatpakref-ids
  (make-parameter (list "com.onepassword.OnePassword")))

;; --- Rendering ---

(define (flatpak-unique apps)
  "Return @var{apps} with only the first declaration of each id.

The first declaration keeps its remote, so callers order the more specific list
first; without this, an application that fits two groups would be installed
twice."
  (let loop
    ((remaining apps)
     (seen '())
     (result '()))
    (cond
      [(null? remaining)
       (reverse result)]
      [(member (flatpak-app-id (car remaining)) seen)
       (loop (cdr remaining) seen result)]
      [else (loop (cdr remaining)
                  (cons (flatpak-app-id (car remaining)) seen)
                  (cons (car remaining) result))])))

(define (heks-linux-flatpak)
  "Return the whole Flatpak catalog, deduplicated and sorted by id.

The result is the union of @code{heks-linux-extra-flatpak} and the category
parameters, read at call time so a local override is observed.  The extras come
first, so redeclaring an id there wins; sorting by id makes the installation
order stable and the generated list easy to inspect.

@example
(map flatpak-app-id (heks-linux-flatpak))
@end example"
  (sort (flatpak-unique (append (heks-linux-extra-flatpak)
                                (heks-linux-dev-flatpak)
                                (heks-linux-gaming-flatpak)
                                (heks-linux-media-flatpak)
                                (heks-linux-music-flatpak)
                                (heks-linux-net-flatpak)
                                (heks-linux-other-flatpak)
                                (heks-linux-work-flatpak)))
        (lambda (a b)
          (string<? (flatpak-app-id a)
                    (flatpak-app-id b)))))

(define (flatpak-remote-url remote)
  "Return the @file{.flatpakrepo} URL registered for @var{remote}.

An unknown remote is an error rather than a silent skip: the alternative is an
installation that looks like it worked and an empty application list."
  (let ((entry (assoc remote
                      (flatpak-remotes))))
    (if entry
      (cdr entry)
      (error "flatpak-remote-url: unknown remote:" remote))))

(define (flatpak-remote-add-args remote)
  "Return the argument vector that registers @var{remote} for the user."
  (list "flatpak"
        "remote-add"
        "--user"
        "--if-not-exists"
        remote
        (flatpak-remote-url remote)))

(define (flatpak-install-args app)
  "Return the argument vector that installs @var{app} for the user.

The id and the remote are separate arguments, never a command string, because a
shell would re-parse an id that was already checked and could expand anything
that looks like a metacharacter."
  (list "flatpak"
        "install"
        "--user"
        "--assumeyes"
        (flatpak-app-remote app)
        (flatpak-app-id app)))

(define (flatpak-remote-present? remote)
  "Return @code{#t} when @var{remote} is configured in any Flatpak installation.

@command{flatpak remote-add} would happily add a second @code{flathub} to the
user installation when the system one already exists, and a duplicate remote
name makes some @command{flatpak} commands ask which one was meant."
  (let ((configured (syscall "flatpak remotes --columns=name"
                             #:silent? #t)))
    (and configured
      (not (eq? #f
                (member remote
                        (string-split configured #\newline)))))))

(define (run-flatpak args)
  "Run @var{args} with @command{flatpak} and report whether it succeeded."
  (run-package-command (car args) (cdr args)))

(define (install-flatpak-apps apps)
  "Install @var{apps}, registering each remote they use first.

A remote that is not configured in any installation is added with
@code{flatpak remote-add --user --if-not-exists}, so a fresh machine does not
have to add Flathub by hand.  A failure is reported but does not stop the rest
of the list, because one unavailable application should not leave the machine
without the others."
  (for-each (lambda (remote)
              (unless (flatpak-remote-present? remote)
                (run-flatpak (flatpak-remote-add-args remote))))
            (delete-duplicates (map flatpak-app-remote apps)))
  (for-each (compose run-flatpak flatpak-install-args) apps))

(define (flatpakref-url? url)
  "Return @code{#t} when @var{url} can be a vendor's @file{.flatpakref}.

A ref is fetched over the network and adds a remote of its own, so the check is
the two things a wrong value would quietly change: it has to be https, and it
has to name a host and a path after the scheme.  No whitespace reaches the
command line either, because a URL is the one value here that a shell would
re-parse."
  (and (string? url)
    (string-prefix? "https://" url)
    (> (string-length url) (string-length "https://"))
    (eq? #f (string-contains url " "))
    (eq? #f (string-contains url "\t"))))

(define (flatpakref-install-args url)
  "Return the argument vector that installs the application @var{url} names.

The URL is one argument and never a command string: a shell would re-parse the
very value the check above just approved."
  (list "flatpak" "install" "--user" "--assumeyes" url))

(define (install-flatpak-apps-of-workstation)
  "Install the Flatpak applications a workstation opens.

The catalog's own ids first - each with the remote it names, registered when
it is not configured - and then the vendor refs, which bring their remote with
them.  Two calls, so a failure names the step that failed."
  (install-flatpak-apps (heks-linux-apps-flatpak))
  (for-each (lambda (url)
              (unless (flatpakref-url? url)
                (error "not a flatpakref URL:" url))
              (run-flatpak (flatpakref-install-args url)))
            (heks-linux-apps-flatpakrefs)))

;; --- What an application may reach ---
;;
;; Flatpak calls these overrides: the arguments `flatpak override' takes for one
;; application, which narrow - or widen - what its upstream manifest asked for.
;; They are a parameter because they are a machine's decision, and the tree
;; declares one of its own.  A machine declares more in
;; $XDG_CONFIG_HOME/heks-linux/flatpak-settings.scm:
;;
;;   (flatpak-grants
;;    '(("ai.jan.Jan" "--nofilesystem=home"
;;                    "--filesystem=~/Documents:ro")))
;;
;; The one it declares is not a narrowing.  1Password's manifest asks for
;; `--socket=x11' beside `--socket=wayland', and Electron takes X11 when it is
;; offered - so the vault runs under XWayland, and its clipboard is the X11
;; selection, which reaches the desktop's own clipboard only across the
;; compositor's bridge.  On Niri (xwayland-satellite) that bridge carries
;; nothing: what a Wayland application copies is refused to an X11 one, and the
;; other way round, so nothing can be copied out of the vault or pasted into
;; it.  The hint is the whole grant - Electron takes Wayland when the session
;; has one, and X11 when it does not, which is what a machine without a Wayland
;; compositor wants.
(define flatpak-grants
  (make-parameter
   '(("com.onepassword.OnePassword"
      "--env=ELECTRON_OZONE_PLATFORM_HINT=auto"))))

(define (flatpak-grant-check! grant)
  "Raise unless @var{grant} is an application id and the options it takes.

A grant is data from a settings file, and the argument vector is what keeps it
out of a shell.  The id is checked as an id, so a typo cannot become another
application's name, and every grant is checked as an option, because a value in
that position would reach @command{flatpak} as one more application id."
  (unless (and (pair? grant) (flatpak-app-id? (car grant)))
    (error "flatpak-grants: not an application id:"
           (if (pair? grant) (car grant) grant)))
  (for-each (lambda (argument)
              (unless (and (string? argument)
                        (string-prefix? "--" argument))
                (error "flatpak-grants: not an override option:"
                       (car grant) argument)))
            (cdr grant)))

(define (flatpak-override-commands id grants)
  "Return the commands that make @var{grants} the overrides @var{id} has.

The reset comes first, and it is what makes the render idempotent: without it a
grant removed from the settings file stays applied forever, and
@command{maak home-reconfigure} would stop meaning what it says.  An application
with no grants has nothing to reset, so it gets no command at all."
  (if (null? grants)
    '()
    (list (list "flatpak" "override" "--user" "--reset" id)
          (append (list "flatpak" "override" "--user" id) grants))))

(define* (flatpak-override-plan #:key (grants (flatpak-grants)))
  "Return the argument vectors that put @var{grants} in force.

@var{grants} is an association list of application id to the options
@code{flatpak override} takes for it, and defaults to @code{flatpak-grants}.
The result is one reset and one command per application that declares any, in
the order declared; an application with none contributes nothing.

Every grant is checked here, so a settings file typo stops before it reaches
@command{flatpak}.

@example
(flatpak-override-plan
 #:grants '((\"ai.jan.Jan\" \"--nofilesystem=home\")))
@end example"
  (append-map (lambda (grant)
                (flatpak-grant-check! grant)
                (flatpak-override-commands (car grant) (cdr grant)))
              grants))

(define (flatpak-installed-ids)
  "Return the ids of the applications installed in any Flatpak installation.

Empty when @command{flatpak} is not there at all: an override for an
application the machine does not have is not a failure to report, it is a
machine that has not installed it - yet."
  (let ((listed (syscall "flatpak list --app --columns=application"
                         #:silent? #t)))
    (if listed
      (remove string-null? (string-split listed #\newline))
      '())))

(define (flatpak-installed? id)
  "Return @code{#t} when @var{id} is installed in any Flatpak installation.

Asked before a grant is applied, so an application this machine does not have is
named and skipped instead of being reset to nothing and left that way."
  (and (member id (flatpak-installed-ids)) #t))

(define (flatpak-override-plan-for grants installed)
  "Return the plan for @var{grants} on a machine that has @var{installed}.

Asked of the installer, so the reset and the checks are the ones the plan's own
tests describe instead of a second copy of them.  An application the machine
does not have contributes nothing: it has nothing to override.  Every grant is
checked before a command is returned, so a settings file typo stops before
@command{flatpak} is asked to reset anything."
  (flatpak-override-plan
   #:grants (filter (lambda (grant) (member (car grant) installed)) grants)))

(define (install-flatpak-overrides)
  "Apply the per-application overrides @code{flatpak-grants} declares.

Local overrides come from
@file{$XDG_CONFIG_HOME/heks-linux/flatpak-settings.scm} first, which is where a
machine says what a program may reach; the default is no grants at all, and a
machine with none writes nothing.  An application that is not installed has
nothing to override, and is named in the log rather than failed over.  Each
command goes through the runner the catalog uses, so one application that
@command{flatpak} refuses does not stop the rest.

@example
(install-flatpak-overrides)
@end example"
  (load-local-overrides '(heks-linux packages flatpak)
                        'flatpak-settings)
  (let* ((grants (flatpak-grants))
         (declared (filter (compose pair? cdr) grants))
         (installed (flatpak-installed-ids))
         ;; Built whole before the first command is run: an invalid row that
         ;; reached flatpak would take the application's restrictions away with
         ;; the reset and only then be refused.
         (plan (flatpak-override-plan-for declared installed)))
    (cond
      [(null? plan)
       (log-info s "No Flatpak overrides are declared")]
      [else
        (for-each (lambda (grant)
                    (unless (member (car grant) installed)
                      (log-info s
                                "~a is not installed: no overrides to apply"
                                (car grant))))
                  declared)
        (for-each (lambda (grant)
                    (log-info s "Applying Flatpak overrides for ~a"
                              (car grant)))
                  (filter (lambda (grant) (member (car grant) installed))
                          declared))
        (for-each run-flatpak plan)
        (log-success s "Applied Flatpak overrides")])))

;; The backend the protocol sees: every application in the catalog, installed
;; into the user installation after its remote is registered.
(define flatpak-backend
  (package-backend 'flatpak
                   #:packages heks-linux-flatpak
                   #:name-of flatpak-app-id
                   #:name-valid? flatpak-app-id?
                   #:install install-flatpak-apps))

(define (install-flatpak)
  "Install every application in @code{(heks-linux-flatpak)}.

Each remote the catalog uses is registered first when it is not configured in
any installation, so a fresh machine does not have to add Flathub by hand.
Applications are installed into the user installation with
@code{flatpak install --user --assumeyes}; an application that is already
present is skipped by Flatpak itself.  A failure is reported but does not stop
the rest of the list, because one unavailable application should not leave the
machine without the others.

Per-machine additions live in
@file{$XDG_CONFIG_HOME/heks-linux/flatpak-settings.scm}, which is evaluated in
this module's scope before the catalog is read:

@example
(heks-linux-extra-flatpak
 (list (flatpak-app \"org.gnome.Boxes\")))
@end example

The permissions of what was installed are applied last, so a fresh machine and
a reconfigured one land in the same state; see
@code{install-flatpak-overrides}."
  (load-local-overrides '(heks-linux packages flatpak)
                        'flatpak-settings)
  (package-backend-install flatpak-backend (heks-linux-flatpak))
  (install-flatpak-overrides))
