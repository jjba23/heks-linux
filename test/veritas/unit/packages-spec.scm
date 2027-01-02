;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the package backend protocol in @code{(heks-linux packages)}
;; and for the two backends that implement it.
;;
;; A backend is a name, the packages it declares, a way to read a package's
;; name, a check on that name, and an installer.  What the suite can prove is
;; that shape: that a name is refused before it can reach a command line, that
;; the set is sorted and duplicate-free, and that every backend answers the
;; same questions.  What it cannot prove is that a name is a package the
;; distribution actually has - only installing it says that, which is why the
;; installers take argument vectors and report their own failures.

;;; Code:

(define-module (veritas unit packages-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages collection)
  #:use-module (heks-linux platform)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux packages flatpak)
  #:use-module (heks-linux packages nix)
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (pipeline-dependency-names)
  "Return the names @file{ci/debian-build-dependencies.sh} prints, sorted.

The script is the Debian workflow's reader of the same control files, run here so
the two readings cannot drift without the suite saying so."
  (let ((port (open-pipe* OPEN_READ "sh" "ci/debian-build-dependencies.sh")))
    (let loop ((names '()) (line (read-line port)))
      (if (eof-object? line)
        (begin (close-pipe port) (sort names string<?))
        (loop (cons line names) (read-line port))))))

(define backends
  (list xbps-backend apt-backend flatpak-backend nix-backend))

;; A backend whose package values are the names themselves, so the protocol's
;; name check can be asked about a malformed name directly.
(define names-backend
  (package-backend 'names
                   #:packages (lambda () '("ok"))
                   #:name-of identity
                   #:name-valid? package-name?
                   #:install (lambda (packages) packages)))

(define (backend-names backend)
  "Return the names @var{backend} declares, as the installer sees them."
  (map (lambda (package)
         (package-backend-package-name backend package))
       (package-backend-packages backend)))

(define (sorted? names)
  (or (null? names)
    (every string<=? names (cdr names))))

(define (contains? names name)
  (not (eq? #f (member name names))))

(define (protocol-cases)
  (suite "The Backend Protocol"
    (test "Every Backend Answers The Same Questions"
      (assert-true (every package-backend? backends)
        #:name
        "Each backend is a backend")
      (assert-true (every (compose symbol? package-backend-name) backends)
        #:name "Each backend has a symbolic name")
      (assert-true (every (lambda (backend)
                            (not (null? (package-backend-packages backend))))
                          backends)
        #:name "Each backend declares packages")
      (assert-true (procedure? package-backend-install)
        #:name "The protocol hands the list to a backend's installer")
      (assert-error (lambda ()
                      (package-backend 'incomplete
                                       #:packages (lambda () '())))
        #:name "A backend missing a field is refused"))
    (test "A Name Is Read The Way The Backend Spells It"
      (assert-equal #:expect "7zip"
        #:got (package-backend-package-name xbps-backend "7zip")
        #:name "An xbps name is returned as written")
      (assert-equal #:expect "org.gnome.Boxes"
        #:got (package-backend-package-name
               flatpak-backend
               (flatpak-app "org.gnome.Boxes"))
        #:name "A Flatpak name is its id")
      (assert-equal #:expect "nil"
        #:got (package-backend-package-name
               nix-backend
               (nix-package "nil"))
        #:name "A Nix name is its attribute"))))

(define (declaration-cases)
  (suite "Declarations"
    (test "Every Declared Package Passes Its Backend"
      (assert-true (every (lambda (backend)
                            (every (lambda (package)
                                     (package-backend-valid-package?
                                      backend
                                      package))
                                   (package-backend-packages backend)))
                          backends)
        #:name
        "Every backend should accept the names it declares"))
    (test "Each Set Is Sorted And Duplicate-Free"
      (assert-true (every (lambda (backend)
                            (let ((names (backend-names backend)))
                              (and (sorted? names)
                                (equal? (length names)
                                        (length (delete-duplicates names))))))
                          backends)
        #:name
        "Every backend's list should be sorted, with no name twice"))
    (test "A Malformed Name Is Refused"
      ;; An xbps name is its package value, so the protocol can be asked
      ;; directly; Flatpak and Nix refuse a malformed name at construction, so
      ;; their predicates are asked instead.
      (assert-equal #:expect #f
        #:got (package-backend-valid-package? names-backend "-O2")
        #:name "A name may not look like an option")
      (assert-equal #:expect #f
        #:got (package-backend-valid-package? names-backend "two words")
        #:name "A name has no whitespace")
      (assert-equal #:expect #f
        #:got (flatpak-app-id? "Boxes")
        #:name "A Flatpak id is reverse-DNS")
      (assert-equal #:expect #f
        #:got (nix-attribute? "nixpkgs#nil")
        #:name "A Nix attribute has no installable prefix"))))

(define (argument-cases)
  (suite "Argument Vectors"
    (test "Each Installer Builds An Argument Vector"
      ;; Package names are data, so they are never put in a shell string: this
      ;; is the vector `system*' is handed, and a name that looked like an
      ;; option would be refused before it got here.  Void's manager is the one
      ;; the tree is built on.
      (assert-equal #:expect
        '("sudo" "xbps-install" "-S" "--yes" "7zip" "niri")
        #:got (xbps-install-args '("7zip" niri))
        #:name
        "The Void installer passes the names as separate arguments")
      ;; Debian's manager is asked the same question.  `--no-install-recommends'
      ;; is not taste: apt installs a recommends list that on Debian is most of a
      ;; desktop, and this tree is explicit about every program it wants.
      (assert-equal #:expect
        '("sudo" "apt-get" "install" "--yes" "--no-install-recommends"
          "7zip" "niri")
        #:got (apt-install-args '("7zip" niri))
        #:name
        "The Debian installer passes the names as separate arguments")
      (assert-equal #:expect
        '("flatpak" "install" "--user" "--assumeyes"
          "flathub" "org.gnome.Boxes")
        #:got (flatpak-install-args
               (flatpak-app "org.gnome.Boxes"))
        #:name "A Flatpak install is an argument vector too")
      (assert-equal #:expect ".#nil"
        #:got (nix-installable (nix-package "nil"))
        #:name "A Nix installable is one string, built in one place"))
    (test "The Sorted Set Is Shared"
      (assert-equal #:expect '("a" "b" "c")
        #:got (map (lambda (package)
                     (package-backend-package-name
                      xbps-backend
                      package))
                   (package-sorted-set
                    (list "c" 'b "a" "b")
                    (lambda (package)
                      (if (symbol? package)
                        (symbol->string package)
                        package))))
        #:name
        "A set is deduplicated by name and sorted by name"))))

;;; The Void list is the distribution's whole contribution to a machine, so what
;;; it carries is worth asserting by name: the capture stack the screenshot menu
;;; drives, the serif the session renders prose in, and the recorder Void does
;;; not package.
(define (void-list-cases)
  (suite "The Void List"
    (test "The capture stack is installed by the distribution"
      (let ((names (backend-names xbps-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the xbps list")))
                  '("grim" "slurp" "satty" "wf-recorder" "ffmpeg"))))
    (test "The serif the session renders prose in is a Void package"
      (assert-true (contains? (backend-names xbps-backend)
                              "font-adobe-source-serif-pro")
        #:name "Source Serif 4 is font-adobe-source-serif-pro"))
    (test "The login prompt is installed by the distribution"
      (let ((names (backend-names xbps-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the xbps list")))
                  '("greetd" "tuigreet"))))
    (test "Both sessions the prompt offers are installed"
      ;; The prompt lists the sessions this tree renders, and each one is a
      ;; compositor: niri for the scrollable one, labwc for the floating one.
      (let ((names (backend-names xbps-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the xbps list")))
                  '("niri" "labwc"))))
    (test "The compositors have something to draw with"
      ;; A compositor is not the whole of what draws a screen.  EGL arrives in
      ;; three pieces and Void hands a machine one of them: labwc's wlroots
      ;; depends on libEGL, which is libglvnd, the loader - and niri links
      ;; nothing and opens a loader at runtime.  `mesa' is the implementation
      ;; behind the loader and `mesa-dri' is the drivers behind that, and mesa
      ;; does not depend on mesa-dri, so both have to be named here.  A machine
      ;; with neither is a session that starts and exits with `unable to create
      ;; renderer'; mesa-dri is also the only software renderer a machine whose
      ;; GPU is not driven has.
      (let ((names (backend-names xbps-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the xbps list")))
                  '("mesa" "mesa-dri"))))
    (test "The machine's logs have a daemon to write to"
      ;; Void ships no syslog daemon, and every service Void ships writes through
      ;; vlogger, which is syslog(3): without one the lines are discarded, and
      ;; what reaches the console is the kernel's own printk - over the login
      ;; prompt.  `socklog-void' is the syslog, the per-facility configuration
      ;; and the group under /var/log/socklog, all three of which the tree names.
      (assert-true (contains? (backend-names xbps-backend) "socklog-void")
        #:name "socklog-void is in the list the backend installs"))
    (test "The Guix installer's two commands are installed by the distribution"
      ;; `heks-setup' runs guix-install.sh, which downloads with wget and refuses
      ;; to start without gpg; gpg is also what decrypts the ECA key.
      (let ((names (backend-names xbps-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the xbps list")))
                  '("wget" "gnupg"))))
    (test "A recorder Void does not package is not asked for"
      (assert-true (not (contains? (backend-names xbps-backend)
                                   "wl-screenrec"))
        #:name
        "The fallback is chosen by the capture module, not declared here"))
    (test "Void's non-free repository is enabled by default"
      ;; microcode, the firmware a wireless card needs, and the drivers whose
      ;; licence keeps them out of main: `void-repo-nonfree' is the package that
      ;; adds the repository to xbps's configuration, so naming it here is what
      ;; makes the tree one that can install them.
      (assert-true (contains? (backend-names xbps-backend) "void-repo-nonfree")
        #:name "The repository package is in the list the backend installs"))
    (test "The pager the quickstart opens is installed by the distribution"
      ;; heks-help is `exec less <quickstart>', and a Void base carries no pager:
      ;; without it the one command a lost person is told to type answers
      ;; "command not found".
      (assert-true (contains? (backend-names xbps-backend) "less")
        #:name "less is in the xbps list"))
    (test "The console's own monitor and editors are installed"
      ;; btop and emacs are the desktop's; htop and mg are what a person reaches
      ;; for on a console the desktop is not running on - an install in
      ;; progress, a recovery shell - and ed is the one editor every machine
      ;; has.  mg is the Emacs in a terminal: emacs' keys, no window, no daemon.
      (let ((names (backend-names xbps-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the xbps list")))
                  '("htop" "mg" "ed"))))))

(define (nix-list-cases)
  (suite "The Nix List"
    (test "The Desktop's Programs Are Not On It"
      ;; The invariant this release introduced: if the desktop draws with it, it
      ;; is a package of the machine's own manager - the collection's programs
      ;; come from `maak install-collection', and a Nix profile is what
      ;; a developer adds, not what a session needs.  A regression here is a
      ;; desktop that does not draw on a machine without a store.
      (let ((names (backend-names nix-backend)))
        (for-each (lambda (name)
                    (assert-true (not (contains? names name))
                      #:name (string-append name " is not a Nix package")))
                  '("auga-lens" "balkr" "gagn" "gna" "hittir" "kveld" "loka"
                    "skyla" "lambdock"))))
    (test "What Is Left Is Development Tooling"
      ;; Not an empty list - the language servers and the .dmg readers are what
      ;; Nix is for here - but nothing a session starts.
      (let ((names (backend-names nix-backend)))
        (assert-true (contains? names "nil")
          #:name "The Nix language server is still a Nix package")
        (assert-true (contains? names "marksman")
          #:name "And the Markdown one")
        (assert-true (not (contains? names "satty"))
          #:name "But satty is a distribution package on the target that has one")))))

;;; Debian is the second target, and its package names are its own: a list
;;; copied from Void installs nothing there, because apt stops on the first name
;;; it cannot resolve.  So the names this tree asks Debian for are asserted where
;;; they differ, and the ones Debian does not carry are asserted absent.
(define (debian-list-cases)
  (suite "The Debian List"
    (test "The spellings Debian uses are the ones the list carries"
      (let ((names (backend-names apt-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the apt list")))
                  ;; The session, its login prompt and its compositor.  Niri is
                  ;; deliberately absent: Debian 13 carries no Niri at all, and
                  ;; the tiling session is built from its own repository.
                  '("labwc" "greetd" "tuigreet" "kitty"))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the apt list")))
                  ;; The names Debian spells differently from Void: the policy
                  ;; kit is polkitd, the network manager is network-manager, the
                  ;; fd binary is packaged as fd-find, the driver set is
                  ;; libgl1-mesa-dri, and the toolchains carry their own names.
                  '("polkitd" "network-manager" "fd-find" "libgl1-mesa-dri"
                    "guile-3.0" "ninja-build" "rustc" "nix-bin"))))
    (test "The commands the session shares are installed by Debian"
      ;; What the same tree asks Void for by another name: the capture stack,
      ;; the terminal, the clipboard and the portals.  The editor is not among
      ;; them: `emacs' is built from master by `maak install-emacs', on both
      ;; targets, so neither package list names it.
      (let ((names (backend-names apt-backend)))
        (for-each (lambda (name)
                    (assert-true (contains? names name)
                      #:name (string-append name " is in the apt list")))
                  '("grim" "slurp" "swappy" "wf-recorder" "ffmpeg"
                    "wl-clipboard" "xdg-desktop-portal-gtk" "pipewire"
                    "wireplumber" "mpv" "cava"))
        (assert-true (not (contains? names "emacs"))
          #:name "And the editor is not, because this tree builds it")))
    (test "The list does not ask Debian for what it does not carry"
      ;; `rmpc', `wbg' and `socklog-void' are a Void package, a Void package and
      ;; a Void package: apt stops the whole install on one name it cannot
      ;; resolve, so a name Debian does not have is a name that belongs in the
      ;; documentation rather than in this list.  `niri', `xwayland-satellite',
      ;; `satty' and `fonts-nerd-symbols' are the four Debian 13 does not carry
      ;; at all - each is built from its own source, and the Debian page says
      ;; how.  `systemd' is not asked for either - a desktop does not install its
      ;; init - and `void-repo-nonfree' would be asking Debian for Void's
      ;; repository.
      (let ((names (backend-names apt-backend)))
        (for-each (lambda (name)
                    (assert-true (not (contains? names name))
                      #:name (string-append name " is not in the apt list")))
                  '("rmpc" "wbg" "socklog-void" "systemd" "void-repo-nonfree"
                    "void-repo-multilib" "xbps" "elogind" "niri"
                    "xwayland-satellite" "satty" "fonts-nerd-symbols"))))
    (test "Every Debian name has the shape apt accepts"
      ;; The protocol's shape check is what stops an option or a shell word from
      ;; reaching apt's command line; this is the same check, asked of the list
      ;; this tree hands it.
      (assert-equal #:expect '()
        #:got (remove (lambda (package)
                        (package-backend-valid-package? apt-backend package))
                      (package-backend-packages apt-backend))
        #:name "No Debian name is an option or two words"))
    (test "The tools the packaging needs are installed too"
      ;; A build dependency of the collection's own packaging is not a desktop
      ;; package - it is what `maak deb-build' needs before it can build one - so
      ;; it stays out of `heks-linux-apt' and `maak install-apt' installs it all
      ;; the same.  The list is read from the control files rather than kept
      ;; here, which is what stops a new `Build-Depends' from being a build that
      ;; stops on a machine that ran the documented steps.
      (let ((tools (map apt-package-name (heks-linux-debian-build-apt))))
        (for-each (lambda (dependency)
                    (assert-true (contains? tools dependency)
                      #:name (string-append dependency
                                            " is installed by install-apt")))
                  (debian-build-dependencies))
        (for-each (lambda (name)
                    (assert-true (contains? tools name)
                      #:name (string-append name " is installed by install-apt")))
                  ;; The two the batch itself invokes, which no control file can
                  ;; name: `dpkg-buildpackage' is dpkg-dev's, and `-rfakeroot' is
                  ;; fakeroot's.
                  '("dpkg-dev" "fakeroot"))
        (assert-equal #:expect '()
          #:got (remove (lambda (package)
                          (package-backend-valid-package? apt-backend package))
                        (heks-linux-debian-build-apt))
          #:name "And no build tool is an option or two words")))
    (test "The pipeline reads the control files the way this module does"
      ;; The Debian workflow is a shell script in a trixie container, where Guile
      ;; and this module's libraries are not installed, so it asks the question
      ;; its own way.  Two readers of one control file drift apart quietly and
      ;; the drift shows up as a build that stops on a name CI never checked, so
      ;; the suite runs the script and compares the answers.
      (assert-equal #:expect (sort (debian-build-dependencies) string<?)
        #:got (pipeline-dependency-names)
        #:name "ci/debian-build-dependencies.sh names the same packages"))))

;;; The global menu is the application's documented shortcuts, and a row of it is
;;; a chord typed into the focused window: a machine with no typing tool has a
;;; File menu with one row in it.  Both targets' lists name the package, and
;;; they spell it the same way.
(define (bar-menu-cases)
  (suite "The Bar's Menus"
    (test "The typing tool is installed by every distribution"
      (for-each (lambda (pair)
                  (assert-true (contains? (backend-names (car pair)) "wtype")
                    #:name (string-append "wtype is in the "
                                          (cdr pair)
                                          " list")))
                (list (cons xbps-backend "xbps")
                      (cons apt-backend "apt"))))))

;;; A clipboard manager without a typing tool, or a history without the
;;; clipboard it reads, is a feature that looks installed and does nothing.
;;; Every target names all five, and the image lists are read from the same
;;; backends, so one assertion keeps the installed machine and the medium in
;;; step.
(define (clipboard-cases)
  (suite "The Clipboard"
    (test "Every target installs the clipboard, its history and the typing tools"
      (for-each (lambda (name)
                  (for-each (lambda (pair)
                              (assert-true (contains? (backend-names (car pair)) name)
                                #:name (string-append name " is in the "
                                                      (cdr pair)
                                                      " list")))
                            (list (cons xbps-backend "xbps")
                                  (cons apt-backend "apt"))))
                '("wl-clipboard" "cliphist" "clipman" "wtype" "xdotool")))))

;;; The repository carries a `.envrc' that puts the pinned toolchain on PATH, and
;;; a file nothing reads is not an environment: the program that reads it has to
;;; be on the machine, on both targets and on the medium, which is why it lives in
;;; the command line set and not in the dev one.
(define (direnv-cases)
  (suite "The Directory Environment Loader"
    (test "Every target installs direnv"
      (for-each (lambda (pair)
                  (assert-true (contains? (backend-names (car pair)) "direnv")
                    #:name (string-append "direnv is in the "
                                          (cdr pair)
                                          " list")))
                (list (cons xbps-backend "xbps")
                      (cons apt-backend "apt"))))))

;;; The two programs this tree's own code names on a command line: the
;;; notification sender the bar's About tile, the palette picker's progress and
;;; the agent menu call, and the graphical elevation command behind every polkit
;;; prompt.  A machine without the first draws no notification and says nothing
;;; about why; a machine without the second has an agent to ask through and
;;; nothing to ask with.
(define (desktop-command-cases)
  (suite "The Session's Own Commands"
    (test "The notification sender is installed by both targets"
      (for-each (lambda (pair)
                  (assert-true (contains? (backend-names (car pair)) "fyi")
                    #:name (string-append "fyi is in the "
                                          (cdr pair)
                                          " list")))
                (list (cons xbps-backend "xbps")
                      (cons apt-backend "apt"))))
    (test "The graphical elevation command has a package on Debian"
      ;; Void's polkit package ships /usr/bin/pkexec; Debian 13 splits it out,
      ;; and the agent the session already installs is only the dialog.
      (assert-true (contains? (backend-names apt-backend) "pkexec")
        #:name "pkexec is in the apt list"))))

;; ===========================================
;; The Void build
;; ===========================================

(define (sccache-stub machine)
  "Create the pinned sccache inside @var{machine} and return its directory root.

A machine that built the collection before has the binary; a case must not go to
the network for it, so every build in this file parameterizes the cache directory
to this one stub.
"
  (let* ((root (machine-path machine "sccache-root"))
         (binary (format #f "~a/~a/x86_64/sccache" root
                         (collection-sccache-version))))
    (make-directories (dirname binary))
    (call-with-output-file binary
                           (lambda (port) (display "#!/bin/sh\nexit 0\n" port)))
    (chmod binary #o755)
    root))

(define* (void-build-machine name #:key (failing #f) (silent #f))
  "Return a machine standing in for a Void build of this collection.

The checkout, the output directory and a fake @file{xbps-src} are the machine's:
the build is a program that runs another program, so the only way to see what it
asked for is to record the argv it was given and read the archives it left
behind.
  "
  (let* ((machine (test-machine name))
         (checkout (machine-path machine "void-packages"))
         (stub (render-script! machine "xbps-src"
                               (format #f "#!~a
printf '%s\\n' \"$*\" >> ~a
if [ \"$1\" = binary-bootstrap ]; then
    mkdir -p masterdir
    exit 0
fi
~a
~a
template=\"srcpkgs/$2/template\"
version=$(sed -n 's/^version=//p' \"$template\")
revision=$(sed -n 's/^revision=//p' \"$template\")
mkdir -p hostdir/binpkgs
: > \"hostdir/binpkgs/$2-${version}_${revision}.x86_64.xbps\""
                                       (find-bash)
                                       (machine-path machine "xbps.log")
                                       (if failing
                                         (format #f "if [ \"$2\" = ~a ]; then exit 1; fi"
                                                 failing)
                                         ":")
                                       (if silent
                                         (format #f "if [ \"$2\" = ~a ]; then exit 0; fi"
                                                 silent)
                                         ":")))))
    (make-directories checkout)
    (make-directories (machine-path machine "xbps"))
    (rename-file stub (format #f "~a/xbps-src" checkout))
    ;; The pinned sccache stands in the checkout the way a machine that built
    ;; once has it: a build must not go to the network, and the tool itself is
    ;; not what these cases are about.
    (let ((sccache (format #f "~a/hostdir/tools/sccache" checkout)))
      (make-directories (dirname sccache))
      (call-with-output-file sccache
                             (lambda (port) (display "#!/bin/sh\nexit 0\n" port)))
      (chmod sccache #o755))
    machine))

(define (xbps-log machine)
  "Return the calls @var{machine}'s fake @command{xbps-src} recorded."
  (let ((path (machine-path machine "xbps.log")))
    (if (file-exists? path)
      (filter (lambda (line) (not (string-null? line)))
              (string-split (call-with-input-file path get-string-all) #\newline))
      '())))

(define (void-build-steps-cases)
  (suite "The Void Build Is Steps"
    ;; Sequential, and not for speed.  The cases below run `build-xbps', which
    ;; changes the process's directory into the checkout it is building in, and
    ;; its siblings read template paths relatively - so a case that ran beside
    ;; one of them read `packaging/void/<name>/template' from inside another
    ;; case's tree.  That is not a fiber-local effect, which is why the file's
    ;; own `#:concurrent? #f' at the top is not enough: it orders these suites,
    ;; and this flag is the one that orders the cases inside one.
    #:concurrent? #f
    (test "A Template Is Copied In Before Its Package Is Built"
      (parameterize ((collection-void-checkout "/tmp/void-build-steps"))
        (assert-equal #:expect
          (list (cons #f (list "install" "-d"
                               "/tmp/void-build-steps/srcpkgs/balkr"))
                (cons #f (list "cp" "packaging/void/balkr/template"
                               "/tmp/void-build-steps/srcpkgs/balkr/template")))
          #:got (xbps-copy-steps "balkr")
          #:name "The copy is `install -d' and `cp', one argv each")
        (assert-equal #:expect
          (cons "/tmp/void-build-steps" '("./xbps-src" "pkg" "balkr"))
          #:got (xbps-build-step "balkr")
          #:name "And the build is one `xbps-src pkg', in the checkout")
        (assert-equal #:expect 1
          #:got (length (xbps-bootstrap-steps))
          #:name "A checkout with no masterdir is bootstrapped once")))
    (test "The Checkout's Conf Carries The Mirror The Tree Names"
      ;; The chroot's packages come from the mirror `etc/conf' names, and the
      ;; tree names one value: a machine whose route to the project's own name
      ;; is slow sets `heks-linux-void-mirror' and the images and the build
      ;; fetch from the same place.  The line is replaced, not appended to.
      (let* ((machine (void-build-machine "void-build-mirror"))
             (checkout (machine-path machine "void-packages"))
             (conf (format #f "~a/etc/conf" checkout)))
        (make-directories (format #f "~a/etc" checkout))
        (call-with-output-file conf
                               (lambda (port)
                                 (display "XBPS_MIRROR=https://slow.example/current\n"
                                          port)))
        (parameterize ((collection-void-checkout checkout)
                       (heks-linux-void-mirror "https://fast.example/current"))
          ((@@ (heks-linux packages collection) xbps-ccache-conf!))
          (let ((text (call-with-input-file conf get-string-all)))
            (assert-true (and (string-contains text
                                               "XBPS_MIRROR=https://fast.example/current")
                           #t)
              #:name "The mirror the tree names is the one the build reads")
            (assert-equal #:expect 1
              #:got (length (filter (lambda (line)
                                      (string-prefix? "XBPS_MIRROR=" line))
                                    (string-split text #\newline)))
              #:name "And the assignment it replaced is gone rather than kept")
            (assert-true (and (string-contains text "XBPS_CCACHE=yes") #t)
              #:name "The shared cache is turned on beside it")))))

    (test "The Images Fetch From The Mirror The Tree Names"
      (parameterize ((heks-linux-void-mirror "https://fast.example/current"))
        (assert-equal #:expect "https://fast.example/current"
          #:got (xbps-repository)
          #:name "The repository an image installs from is the setting")
        (parameterize ((target-libc 'musl))
          (assert-equal #:expect "https://fast.example/current/musl"
            #:got (xbps-repository)
            #:name "And the musl tree is that path plus one segment"))))

    (test "A Checkout That Has A Masterdir Is Not Bootstrapped"
      (let* ((machine (void-build-machine "void-build-masterdir"))
             (checkout (machine-path machine "void-packages")))
        (make-directories (format #f "~a/masterdir" checkout))
        (parameterize ((collection-void-checkout checkout))
          (assert-equal #:expect '()
            #:got (xbps-bootstrap-steps)
            #:name "The second build starts with the packages"))))
    (test "The First Step Is The Bootstrap And Then One Build Per Package"
      (let* ((machine (void-build-machine "void-build-order"))
             (checkout (machine-path machine "void-packages"))
             (output (machine-path machine "xbps")))
        (parameterize ((collection-void-checkout checkout)
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (build-xbps)
          (assert-equal #:expect (cons "binary-bootstrap" (void-template-names))
            #:got (map (lambda (line)
                         (if (string-prefix? "pkg " line)
                           (substring line (string-length "pkg "))
                           line))
                       (xbps-log machine))
            #:name "Every template is copied, the masterdir made once, every package built")
          (assert-equal #:expect '()
            #:got (remove (lambda (name)
                            (let ((version (void-template-field name "version"))
                                  (revision (or (void-template-field name "revision")
                                              "1")))
                              (file-exists? (format #f "~a/~a-~a_~a.x86_64.xbps"
                                                    output
                                                    name
                                                    version
                                                    revision))))
                          (void-template-names))
            #:name "And the archive each template names is in dist/xbps"))))
    (test "The Output Is Replaced And Not Added To"
      (let* ((machine (void-build-machine "void-build-replace"))
             (checkout (machine-path machine "void-packages"))
             (output (machine-path machine "xbps"))
             (stale (format #f "~a/whelk-0.1_1.x86_64.xbps" output)))
        (call-with-output-file stale (lambda (port) (display "an old build" port)))
        (parameterize ((collection-void-checkout checkout)
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (build-xbps)
          (assert-true (not (file-exists? stale))
            #:name "A package the collection no longer builds is gone"))))
    (test "A Failure Keeps What Built And The Archive That Did Not"
      ;; One package's failure is not the batch's: what built is copied, and the
      ;; package that failed keeps the archive it had - an older release is still
      ;; a program that runs, and a set nobody can install is worse than an older
      ;; set.  The next run builds only what is left.
      (let* ((failing (car (void-template-names)))
             (machine (void-build-machine "void-build-failure" #:failing failing))
             (checkout (machine-path machine "void-packages"))
             (output (machine-path machine "xbps"))
             (kept (format #f "~a/~a-0.0.1_1.x86_64.xbps" output failing))
             (built (current-archive-name machine "balkr")))
        (call-with-output-file kept (lambda (port) (display "the last sift" port)))
        (parameterize ((collection-void-checkout checkout)
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (assert-equal #:expect 'failed
            #:got (catch #t
                         (lambda () (build-xbps) 'built)
                         (lambda (key . args) 'failed))
            #:name "A package that did not build fails the build")
          (assert-true (file-exists? kept)
            #:name "The package that failed keeps the archive it had")
          (assert-true (file-exists? (format #f "~a/~a" output built))
            #:name "And what did build is in the set, not thrown away")
          (assert-true (contains? (xbps-log machine)
                                  (format #f "pkg ~a" failing))
            #:name "The package that failed is the one that was asked for"))))
    (test "A Package That Leaves No Archive Fails The Collection"
      ;; The batch built everything and `dist/xbps' is about to be replaced: a
      ;; package with no archive is the one moment where the set would go out
      ;; with a program missing, so it stops here rather than being reported.
      (let* ((silent (car (void-template-names)))
             (machine (void-build-machine "void-build-silent" #:silent silent))
             (checkout (machine-path machine "void-packages"))
             (output (machine-path machine "xbps"))
             (kept (format #f "~a/balkr-0.0.1_1.x86_64.xbps" output)))
        (call-with-output-file kept (lambda (port) (display "the last good set" port)))
        (parameterize ((collection-void-checkout checkout)
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (assert-equal #:expect 'failed
            #:got (catch #t
                         (lambda () (build-xbps) 'built)
                         (lambda (key . args) 'failed))
            #:name "A package with nothing to collect fails the build")
          (assert-true (file-exists? kept)
            #:name "Before dist/xbps is emptied of the set that was there"))))
    (test "A Host With No Checkout Is Told Which One To Make"
      (parameterize ((collection-void-checkout
                      (machine-path (test-machine "void-build-missing")
                                    "no-void-packages")))
        (assert-equal #:expect 'failed
          #:got (catch #t
                       (lambda () (build-xbps) 'built)
                       (lambda (key . args) 'failed))
          #:name "The build refuses, rather than failing inside a build it cannot do")))))

(define (current-archive-name machine name)
  "Return the archive @var{name}'s template names, as the output directory holds it."
  (format #f "~a-~a_~a.x86_64.xbps"
          name
          (void-template-field name "version")
          (or (void-template-field name "revision") "1")))

(define* (void-incremental-machine name #:key (built '("balkr")))
  "Return a machine whose output directory already holds BUILT's archives.

A machine that has built the collection before is the interesting one: the build
is what must not happen again, so the fixture is an output directory with the
archives the templates name and a fake @command{xbps-src} that records what it was
asked for.
  "
  (let* ((machine (void-build-machine name))
         (output (machine-path machine "xbps")))
    (for-each (lambda (package)
                (call-with-output-file (format #f "~a/~a" output
                                               (current-archive-name machine package))
                                       (lambda (port) (display "the last build" port))))
              built)
    machine))

(define (sccache-cases)
  (suite "sccache, The Rust Objects Shared"
    #:concurrent? #f
    (test "The Pinned Release Is A Version, An Archive And A Digest"
      (assert-true (string? (collection-sccache-version))
        #:name "A version, because a dependency is a decision")
      (assert-true (string-prefix? "https://github.com/mozilla/sccache/releases/"
                                   (collection-sccache-archive))
        #:name "An https archive from the project's own releases")
      (assert-true (not (eq? #f (string-contains (collection-sccache-archive)
                                                 (collection-sccache-version))))
        #:name "That names the version it is")
      (assert-true (string-prefix? "sha256-"
                                   (string-append "sha256-"
                                                  (collection-sccache-checksum)))
        #:name "And a digest, which is what a download is checked against")
      (assert-equal #:expect 64 #:got (string-length (collection-sccache-checksum))
        #:name "Sixty-four hexadecimal characters of it"))
    (test "A Binary That Is There Is Not Fetched Again"
      (let* ((machine (void-build-machine "xbps-sccache-present"))
             (root (sccache-stub machine)))
        (parameterize ((collection-sccache-directory root))
          (assert-equal #:expect (format #f "~a/~a/x86_64/sccache" root
                                         (collection-sccache-version))
            #:got (install-sccache!)
            #:name "The pinned binary the host already has is the answer"))
        (assert-equal #:expect '() #:got (xbps-log machine)
          #:name "And nothing was downloaded or unpacked")))
    (test "The Build Helper Teaches Every Cargo Package, Once"
      (let* ((machine (void-build-machine "xbps-sccache-helper"))
             (checkout (machine-path machine "void-packages"))
             (helper (format #f "~a/common/build-helper/rust.sh" checkout)))
        (make-directories (dirname helper))
        (call-with-output-file helper
                               (lambda (port) (display "# upstream's own helper\n" port)))
        (parameterize ((collection-void-checkout checkout))
          (xbps-sccache-helper!)
          (let ((once (call-with-input-file helper get-string-all)))
            (xbps-sccache-helper!)
            (let ((twice (call-with-input-file helper get-string-all)))
              (assert-true (not (eq? #f (string-contains
                                         once "RUSTC_WRAPPER=/host/tools/sccache")))
                #:name "The wrapper is the binary the host fetched")
              (assert-true (not (eq? #f (string-contains
                                         once "SCCACHE_DIR=/host/sccache")))
                #:name "And the cache is on the host dir, so it survives the chroot")
              (assert-true (not (eq? #f (string-contains
                                         once "# upstream's own helper")))
                #:name "What the checkout had is still there")
              (assert-equal #:expect once #:got twice
                #:name "A second run adds no second block"))))
        (assert-equal #:expect '() #:got (xbps-log machine)
          #:name "Nothing here runs a command")))
    (test "A Machine That Turned It Off Gets Neither"
      (let* ((machine (void-build-machine "xbps-sccache-off"))
             (checkout (machine-path machine "void-packages"))
             (helper (format #f "~a/common/build-helper/rust.sh" checkout)))
        (make-directories (dirname helper))
        (call-with-output-file helper (lambda (port) (display "# helper\n" port)))
        (parameterize ((collection-void-checkout checkout)
                       (collection-sccache? #f))
          (assert-equal #:expect #f #:got (install-sccache!)
            #:name "No binary is fetched")
          (xbps-sccache-helper!)
          (assert-equal #:expect "# helper\n"
            #:got (call-with-input-file helper get-string-all)
            #:name "And the helper is left exactly as the checkout had it"))))))

(define (incremental-cases)
  (suite "A Build Only Builds What Changed"
    #:concurrent? #f
    (test "A Package Already Built For Its Release Is Not Built Again"
      (let* ((machine (void-incremental-machine "xbps-incremental"))
             (output (machine-path machine "xbps")))
        (parameterize ((collection-void-checkout
                        (machine-path machine "void-packages"))
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (build-xbps)
          (assert-true (not (member "pkg balkr" (xbps-log machine)))
            #:name "The archive is there for the release the template names")
          (assert-true (contains? (xbps-log machine) "pkg gagn")
            #:name "And the ones that are not are still built")
          (assert-true
            (file-exists? (format #f "~a/~a" output
                                  (current-archive-name machine "balkr")))
            #:name "What was there stays in the set"))))
    (test "An Older Release Of A Built Package Is Replaced"
      (let* ((machine (void-incremental-machine "xbps-incremental-stale"))
             (output (machine-path machine "xbps"))
             (stale (format #f "~a/balkr-0.0.1_1.x86_64.xbps" output)))
        (call-with-output-file stale (lambda (port) (display "an old balkr" port)))
        (parameterize ((collection-void-checkout
                        (machine-path machine "void-packages"))
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (build-xbps)
          (assert-true (not (file-exists? stale))
            #:name "The archive the template no longer names is gone")
          (assert-true
            (file-exists? (format #f "~a/~a" output
                                  (current-archive-name machine "balkr")))
            #:name "And the one it does name is there"))))
    (test "A Build Of One Package Leaves The Rest Of The Set Alone"
      (let* ((machine (void-incremental-machine "xbps-incremental-one"))
             (output (machine-path machine "xbps"))
             (other (format #f "~a/gagn-0.0.1_1.x86_64.xbps" output)))
        (call-with-output-file other (lambda (port) (display "an old gagn" port)))
        (parameterize ((collection-void-checkout
                        (machine-path machine "void-packages"))
                       (collection-xbps-directory output)
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (build-xbps #:names '("heill"))
          (assert-equal #:expect '("pkg heill")
            #:got (remove (lambda (line)
                            (member line '("binary-bootstrap")))
                          (xbps-log machine))
            #:name "Only the named package is built")
          (assert-true (file-exists? other)
            #:name "And another package's archive is not pruned by it"))))
    (test "A Name That Is Not A Package Is Refused"
      (let* ((machine (void-incremental-machine "xbps-incremental-unknown"))
             (outcome (catch #t
                             (lambda ()
                               (parameterize ((collection-void-checkout
                                               (machine-path machine "void-packages"))
                                              (collection-xbps-directory
                                               (machine-path machine "xbps")))
                                 (build-xbps #:names '("nosuchpackage")))
                               'built)
                             (lambda (key . args) 'refused))))
        (assert-true (eq? 'refused outcome)
          #:name "A build of nothing is an error, not a quiet success")))
    (test "The Shared ccache Is Turned On In The Checkout, Once"
      (let* ((machine (void-incremental-machine "xbps-ccache"))
             (conf (format #f "~a/etc/conf" (machine-path machine "void-packages"))))
        (parameterize ((collection-void-checkout
                        (machine-path machine "void-packages"))
                       (collection-xbps-directory
                        (machine-path machine "xbps"))
                       (collection-xbps-static-directory
                        (machine-path machine "no-static"))
                       (collection-sccache-directory (sccache-stub machine)))
          (build-xbps #:names '("heill"))
          (let ((first (call-with-input-file conf get-string-all)))
            (assert-true (not (eq? #f (string-contains first "XBPS_CCACHE=yes")))
              #:name "xbps-src is told to share the compiled objects")
            (build-xbps #:names '("heill"))
            (assert-equal #:expect first
              #:got (call-with-input-file conf get-string-all)
              #:name "And a second build does not add a second line")))))))

(define (spec)
  ;; Sequential, and not for speed: the Void build's cases run a program that
  ;; changes directory and sets a parameter, and neither is fiber-local - a case
  ;; in one suite would read a relative template path from inside another case's
  ;; checkout.  `veritas-run' orders the suites; the flag says none of them may
  ;; run beside another.
  (veritas-run #:concurrent? #f (protocol-cases)
    (declaration-cases)
    (argument-cases)
    (void-list-cases)
    (debian-list-cases)
    (nix-list-cases)
    (bar-menu-cases)
    (clipboard-cases)
    (direnv-cases)
    (desktop-command-cases)
    (void-build-steps-cases)
    (incremental-cases)
    (sccache-cases)))
