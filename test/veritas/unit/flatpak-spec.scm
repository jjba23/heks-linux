;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux packages flatpak).
;;
;; The catalog is data, so the tests are about the invariants of that data:
;; every id is a reverse-DNS string, every remote is one the installer knows how
;; to add, the union is sorted and free of duplicates, and the extra parameter
;; really is appended at call time.  The command vectors are checked exactly,
;; because a stray string that a shell would split is the failure this
;; declaration replaced.

;;; Code:

(define-module (veritas unit flatpak-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux packages flatpak)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (flatpak-ids apps)
  (map flatpak-app-id apps))

(define (ids-sorted? ids)
  (or (null? ids)
    (every (lambda (a b)
             (string<=? a b)) ids
           (cdr ids))))

(define (count-id id apps)
  (length (filter (lambda (app)
                    (string=? id
                              (flatpak-app-id app))) apps)))

(define (contains-id? ids id)
  (not (eq? #f
            (member id ids))))

(define (declaration-suite)
  (suite "Application Declarations"
    (test "The Default Remote Is Flathub"
      (assert-true (flatpak-app? (flatpak-app "org.gnome.Boxes"))
        #:name
        "A declaration produces an application record")
      (assert-equal #:expect "flathub"
        #:got (flatpak-app-remote (flatpak-app
                                   "org.gnome.Boxes"))
        #:name "The ordinary entry needs no remote")
      (assert-equal #:expect "flathub-beta"
        #:got (flatpak-app-remote (flatpak-app
                                   "org.gnome.Boxes"
                                   #:remote
                                   "flathub-beta"))
        #:name "An application can name another remote"))
    (test "Symbols And Strings Are Both Accepted"
      (assert-equal #:expect "org.gnome.Boxes"
        #:got (flatpak-app-id (flatpak-app 'org.gnome.Boxes))
        #:name "A symbol is coerced to the id string")
      (assert-true (string? (flatpak-app-id (flatpak-app
                                             "com.spotify.Client")))
        #:name "Ids are always strings in the catalog"))
    (test "Malformed Ids Are Rejected"
      (assert-equal #:expect #t
        #:got (flatpak-app-id?
               "io.github.aandrew_me.ytdn")
        #:name "An underscore in a segment is allowed")
      (assert-equal #:expect #f
        #:got (flatpak-app-id? "Boxes")
        #:name "A bare name is not an id")
      (assert-error (lambda ()
                      (flatpak-app "Boxes"))
        #:name "The constructor refuses a bare name")
      (assert-error (lambda ()
                      (flatpak-app "org.gnome Boxes"))
        #:name "The constructor refuses whitespace"))))

(define (command-suite)
  (suite "Command Vectors"
    (test "Install Arguments Are Separate Strings"
      (assert-equal #:expect '("flatpak" "install" "--user"
                               "--assumeyes" "flathub"
                               "org.gnome.Boxes")
        #:got (flatpak-install-args (flatpak-app
                                     "org.gnome.Boxes"))
        #:name
        "The id and remote are never one shell string")
      (assert-equal #:expect '("flatpak" "install" "--user"
                               "--assumeyes" "flathub-beta"
                               "org.gnome.Boxes")
        #:got (flatpak-install-args (flatpak-app
                                     "org.gnome.Boxes"
                                     #:remote
                                     "flathub-beta"))
        #:name "A custom remote is passed through"))
    (test "Remote Addition Uses The Registered URL"
      (assert-equal #:expect '("flatpak" "remote-add" "--user"
                               "--if-not-exists" "flathub"
                               "https://dl.flathub.org/repo/flathub.flatpakrepo")
        #:got (flatpak-remote-add-args "flathub")
        #:name "remote-add carries the .flatpakrepo URL")
      (assert-equal #:expect
        "https://dl.flathub.org/beta-repo/flathub-beta.flatpakrepo"
        #:got (flatpak-remote-url "flathub-beta")
        #:name "The beta repository is known")
      (assert-error (lambda ()
                      (flatpak-remote-url "not-a-remote"))
        #:name "An unknown remote is an error"))))

(define (catalog-suite)
  (suite "Catalog"
    (test "The Union Is Sorted And Duplicate-Free"
      (let* ((apps (heks-linux-flatpak))
             (ids (flatpak-ids apps)))
        (assert-true (ids-sorted? ids)
          #:name "Applications are sorted by id")
        (assert-equal #:expect (length ids)
          #:got (length (delete-duplicates ids))
          #:name "No id is declared twice")))
    (test "Every Entry Is Installable"
      (let ((apps (heks-linux-flatpak)))
        (assert-true (every flatpak-app-id?
                            (flatpak-ids apps))
          #:name "Every id passes the form check")
        (assert-true (every (lambda (app)
                              (not (eq? #f
                                        (assoc (flatpak-app-remote
                                                app)
                                               (flatpak-remotes)))))
                            apps)
          #:name "Every remote can be bootstrapped")))
    (test "The Curated Additions Are Present"
      (let ((ids (flatpak-ids (heks-linux-flatpak))))
        (assert-true (contains-id? ids "org.libreoffice.LibreOffice")
          #:name "LibreOffice fills the office gap")
        (assert-true (contains-id? ids "org.keepassxc.KeePassXC")
          #:name
          "KeePassXC fills the password-manager gap")
        (assert-true (contains-id? ids "org.telegram.desktop")
          #:name "Telegram is declared")
        (assert-true (contains-id? ids "org.gnome.DejaDup")
          #:name "DejaDup covers backups")
        (assert-true (contains-id? ids "org.qbittorrent.qBittorrent")
          #:name "qBittorrent covers torrents")
        (assert-true (contains-id? ids "org.kde.krita")
          #:name "Krita covers digital painting")
        (assert-true (contains-id? ids "fr.handbrake.ghb")
          #:name "HandBrake covers video conversion")
        (assert-true (contains-id? ids "com.valvesoftware.Steam")
          #:name "Steam is declared for gaming")
        (assert-true (contains-id? ids "com.rustdesk.RustDesk")
          #:name "RustDesk covers remote support")
        (assert-true (contains-id? ids "io.github.flattool.Warehouse")
          #:name
          "Warehouse manages the Flatpak installation")
        (assert-true (contains-id? ids "com.brave.Browser")
          #:name "Brave Browser is still declared")))
    (test "The Chat Clients Are Declared"
      ;; Two windows onto the same accounts the terminal chats with: both add
      ;; their providers from their own settings, so no key is rendered here.
      (let ((ids (flatpak-ids (heks-linux-flatpak))))
        (assert-true (contains-id? ids "ai.jan.Jan")
          #:name "Jan is declared")
        (assert-true (contains-id? ids "com.cherry_ai.CherryStudio")
          #:name "Cherry Studio is declared")))
    (test "Applications Installed By Hand Are Now Declared"
      (let ((ids (flatpak-ids (heks-linux-flatpak))))
        (assert-true (contains-id? ids "dog.unix.cantata.Cantata")
          #:name "Cantata is in the music category")
        (assert-true (contains-id? ids "io.github.aandrew_me.ytdn")
          #:name "ytdn is in the media category")
        (assert-true (contains-id? ids "org.gnome.Boxes")
          #:name "Boxes is in the development category")))))

(define (override-suite)
  (suite "Overrides"
    (test "Extra Applications Join The Union"
      (parameterize ((heks-linux-extra-flatpak (list (flatpak-app
                                                      "org.example.Tool"))))
        (assert-true (contains-id? (flatpak-ids (heks-linux-flatpak))
                                   "org.example.Tool")
          #:name "An extra application joins the union")))
    (test "A Duplicate Extra Entry Is Installed Once"
      (parameterize ((heks-linux-extra-flatpak (list (flatpak-app
                                                      "com.spotify.Client"))))
        (assert-equal #:expect 1
          #:got (count-id "com.spotify.Client"
                          (heks-linux-flatpak))
          #:name "The first declaration wins")))
    (test "An Extra Can Change An Existing Remote"
      (parameterize ((heks-linux-extra-flatpak (list (flatpak-app
                                                      "com.spotify.Client"
                                                      #:remote
                                                      "flathub-beta"))))
        (let ((spotify (find (lambda (app)
                               (string=? "com.spotify.Client"
                                         (flatpak-app-id app)))
                             (heks-linux-flatpak))))
          (assert-equal #:expect "flathub-beta"
            #:got (flatpak-app-remote spotify)
            #:name "The extra declaration wins over the category"))))
    (test "Category Parameters Are Read At Call Time"
      (parameterize ((heks-linux-work-flatpak '()))
        (assert-equal #:expect #f
          #:got (contains-id? (flatpak-ids (heks-linux-flatpak))
                              "org.libreoffice.LibreOffice")
          #:name "Replacing a category removes its apps"))
      (assert-true (contains-id? (flatpak-ids (heks-linux-flatpak))
                                 "org.libreoffice.LibreOffice")
        #:name "The default category is back afterwards"))))

(define (permission-suite)
  (suite "Application Permissions"
    (test "The Plan Resets Before It Applies"
      ;; The reset is what makes the render idempotent: without it a grant
      ;; removed from the settings file stays applied forever, and
      ;; `maak home-reconfigure' stops meaning what it says.
      (assert-equal #:expect
        '(("flatpak" "override" "--user" "--reset" "ai.jan.Jan")
          ("flatpak" "override" "--user" "ai.jan.Jan"
           "--nofilesystem=home"
           "--filesystem=~/Documents:ro"))
        #:got (flatpak-override-plan
               #:grants '(("ai.jan.Jan"
                           "--nofilesystem=home"
                           "--filesystem=~/Documents:ro")))
        #:name "An application's grants are one reset and one command"))

    (test "A Program The Machine Does Not Have Contributes Nothing"
      ;; It has nothing to override, and a reset for it would be a command that
      ;; fails on a fresh machine.
      (assert-equal #:expect '()
        #:got (flatpak-override-plan-for
               '(("ai.jan.Jan" "--nofilesystem=home")) '())
        #:name "An application that is not installed is planned for nothing"))

    (test "An Installed Program Is Reset, Then Granted"
      ;; The installer asks this one question, so the reset cannot fall out of
      ;; step with the plan the tests describe.
      (assert-equal #:expect
        '(("flatpak" "override" "--user" "--reset" "ai.jan.Jan")
          ("flatpak" "override" "--user" "ai.jan.Jan"
           "--nofilesystem=home"))
        #:got (flatpak-override-plan-for
               '(("ai.jan.Jan" "--nofilesystem=home")) '("ai.jan.Jan"))
        #:name "The reset travels with the grant the installer applies"))

    (test "A Grant A Typo Made Is Refused Before Anything Runs"
      ;; The plan is built whole before the first command is handed to flatpak:
      ;; the other way round, an invalid row runs the reset first and takes the
      ;; restrictions away before it fails.
      (assert-true
        (catch #t
               (lambda ()
                 (flatpak-override-plan-for
                  '(("ai.jan.Jan" "not-an-option")) '("ai.jan.Jan")))
               (lambda _ #t))
        #:name "An argument that is not an option stops the plan"))

    (test "An Application With No Grants Gets No Command"
      ;; An override file written for every application is an override file
      ;; somebody has to read back; touching nothing is the default.
      (assert-equal #:expect '()
        #:got (flatpak-override-plan #:grants '(("ai.jan.Jan")))
        #:name "No grants, no reset, no command"))

    (test "Every Application With Grants Is Planned, In The Order Declared"
      (assert-equal #:expect
        '(("flatpak" "override" "--user" "--reset" "ai.jan.Jan")
          ("flatpak" "override" "--user" "ai.jan.Jan"
           "--nofilesystem=home")
          ("flatpak" "override" "--user" "--reset"
           "com.cherry_ai.CherryStudio")
          ("flatpak" "override" "--user"
           "com.cherry_ai.CherryStudio"
           "--nosocket=fallback-x11"))
        #:got (flatpak-override-plan
               #:grants '(("ai.jan.Jan" "--nofilesystem=home")
                          ("org.gnome.Boxes")
                          ("com.cherry_ai.CherryStudio"
                           "--nosocket=fallback-x11")))
        #:name "An application with no grants is skipped, and the rest keep their order"))

    (test "The Plan Reads The Parameter A Settings File Sets"
      (parameterize ((flatpak-grants '(("org.example.Tool" "--nofilesystem=host"))))
        (assert-equal #:expect 2
          #:got (length (flatpak-override-plan))
          #:name "The parameter is read at call time"))
      (parameterize ((flatpak-grants '()))
        (assert-equal #:expect '()
          #:got (flatpak-override-plan)
          #:name "A machine that declares no grants plans no command")))

    (test "The One Grant The Tree Declares Puts 1Password On Wayland"
      ;; 1Password's manifest asks for both displays, and Electron takes X11
      ;; when it is there - so the vault runs under XWayland, where the
      ;; clipboard reaches it only across a bridge.  On Niri that bridge does
      ;; not carry it: a value copied in a Wayland application is refused to an
      ;; X11 one and the other way round.  The hint is the whole grant: Electron
      ;; takes Wayland when the session has one and X11 when it does not.
      (assert-equal #:expect
        '(("flatpak" "override" "--user" "--reset" "com.onepassword.OnePassword")
          ("flatpak" "override" "--user" "com.onepassword.OnePassword"
           "--env=ELECTRON_OZONE_PLATFORM_HINT=auto"))
        #:got (flatpak-override-plan-for
               (flatpak-grants) '("com.onepassword.OnePassword"))
        #:name "An installed 1Password is reset, then asked for Wayland")
      (assert-equal #:expect '()
        #:got (flatpak-override-plan-for (flatpak-grants) '())
        #:name "A machine without it is planned for nothing"))

    (test "A Grant That Is Not An Option Is Refused"
      ;; A grant reaching flatpak in the position after the id would be read as
      ;; another application id, so a typo is caught before the command line.
      (assert-error (lambda ()
                      (flatpak-override-plan
                       #:grants '(("ai.jan.Jan" "org.evil.App"))))
        #:name "A grant must name an option, not a value")
      (assert-error (lambda ()
                      (flatpak-override-plan
                       #:grants '(("Not An Id" "--nofilesystem=host"))))
        #:name "The id is a Flatpak id, not a sentence"))))

(define (spec)
  (veritas-run (declaration-suite)
    (command-suite)
    (catalog-suite)
    (override-suite)
    (permission-suite)))
