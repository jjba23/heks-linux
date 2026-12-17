;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux packages apps).
;;
;; The desktop's keys name programs, so the applications are asked for by the
;; same names the keys use: `Super+I' runs `chromium', `Super+B' runs
;; `nautilus', the capture menu falls back to `gimp', and the session starts the
;; password manager.  A machine that installs none of them has keys that say
;; nothing, which is the failure this file is written against.
;;
;; The browser was `google-chrome' here until Void's repositories stopped
;; carrying it: no name is a browser whose package no target has, and one
;; unresolvable name is an xbps transaction that installs nothing at all.
;;
;; The plan, not the install: `apps-install-plan' answers with the argument
;; vectors, so the questions - is the browser on the list, is the name a shape
;; the manager accepts, does a machine without Flatpak still get its files - are
;; asked without installing anything.

;;; Code:

(define-module (veritas unit apps-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux keybindings)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages apps)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux packages flatpak)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux services)
  #:use-module (heks-linux user-settings)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (plan-lines)
  "Return the plan as text, one command per line."
  (map (lambda (argv) (string-join argv " ")) (apps-install-plan)))

(define (plan-occurs? fragment)
  "Return @code{#t} when a command in the plan holds @var{fragment}."
  (any (lambda (line) (contains? line fragment)) (plan-lines)))

(define (in? items item)
  "Return @code{#t} when @var{item} is one of @var{items}."
  (if (member item items) #t #f))

(define (target-cases)
  (suite "The Target Decides Which List"
    #:concurrent? #f
    (test "Void's List Is The Runit Machine's"
      (assert-equal #:expect 'void
        #:got (parameterize ((init-system 'runit)) (apps-distribution))
        #:name "runit is Void"))
    (test "Debian's List Is The Systemd Machine's"
      (assert-equal #:expect 'debian
        #:got (parameterize ((init-system 'systemd)) (apps-distribution))
        #:name "systemd is Debian"))))

(define (browser-binding)
  "Return the binding that opens the browser, as the key table declares it."
  (find (lambda (binding) (eq? 'browser (keybinding-id binding)))
        keybindings))

(define (package-cases)
  (suite "The Applications The Desktop Opens"
    #:concurrent? #f
    (test "The Keys Name Programs, And The List Installs Them"
      ;; Every name here is one the tree already spells: the binding, the dock's
      ;; preset or the capture menu.  A list that drifts from them is a key that
      ;; does nothing on a fresh machine.
      (parameterize ((init-system 'runit))
        (let ((packages (map xbps-package-name (apps-packages))))
          (for-each (lambda (name)
                      (assert-true (in? packages name)
                        #:name (string-append name " is installed on Void")))
                    '("firefox" "chromium" "nautilus" "gimp" "obs"))))
      (parameterize ((init-system 'systemd))
        (let ((packages (map apt-package-name (apps-packages))))
          (for-each (lambda (name)
                      (assert-true (in? packages name)
                        #:name (string-append name " is installed on Debian")))
                    '("firefox-esr" "chromium" "nautilus" "gimp" "obs-studio")))))
    (test "The GNOME Parts Are Installed On Both Targets"
      ;; The bar and the cards run these by name - the clock opens
      ;; `gnome-clocks', the calendar `gnome-calendar', the battery card
      ;; `gnome-power-statistics' - and the file types this tree now renders
      ;; point at the rest: a picture at eog, a PDF at papers, a font at the font
      ;; viewer.  A part without its package is a double click that says nothing.
      (for-each (lambda (name)
                  (parameterize ((init-system 'runit))
                    (assert-true (in? (map xbps-package-name (apps-packages)) name)
                      #:name (string-append name " is installed on Void")))
                  (parameterize ((init-system 'systemd))
                    (assert-true (in? (map apt-package-name (apps-packages)) name)
                      #:name (string-append name " is installed on Debian"))))
                '("baobab" "eog" "file-roller" "gnome-calculator"
                  "gnome-calendar" "gnome-characters" "gnome-clocks"
                  "gnome-color-manager" "gnome-connections" "gnome-contacts"
                  "gnome-disk-utility" "gnome-font-viewer" "gnome-maps"
                  "gnome-music" "gnome-photos" "gnome-power-manager"
                  "gnome-screenshot" "gnome-system-monitor" "gnome-text-editor"
                  "gnome-usage" "gnome-weather" "papers")))
    (test "A GNOME Part One Target Does Not Package Comes From Flatpak"
      ;; Native first: a distribution that carries the package installs it; the
      ;; one that does not gets the application from Flathub, which is what
      ;; "preferably native, otherwise Flatpak" means for a GNOME part.  Debian
      ;; 13 carries `gnome-logs' and Void has no `gnome-logs' - `gnome-system-log'
      ;; is a different program - and neither carries `gnome-notes'.
      (parameterize ((init-system 'systemd))
        (assert-true (in? (map apt-package-name (apps-packages)) "gnome-logs")
          #:name "Debian installs its own gnome-logs package")
        (assert-true (not (in? (apps-flatpak) "org.gnome.Logs"))
          #:name "A machine with the native package is not given a second copy"))
      (parameterize ((init-system 'runit))
        (assert-true (not (in? (map xbps-package-name (apps-packages)) "gnome-logs"))
          #:name "Void names no package it does not have")
        (assert-true (in? (apps-flatpak) "org.gnome.Logs")
          #:name "And gets the Logs Flatpak instead"))
      (for-each (lambda (system)
                  (parameterize ((init-system system))
                    (assert-true (in? (apps-flatpak) "org.gnome.Notes")
                      #:name "What neither distribution packages comes from Flathub")))
                '(runit systemd))
      (assert-equal #:expect '()
        #:got (remove flatpak-app-id? (apps-flatpak))
        #:name "Every fallback id is one Flatpak accepts"))
    (test "The Full GNOME Desktop Is Never Installed"
      ;; The parts are useful; the desktop environment is not what this tree is.
      ;; The metapackage, its shell and its session would each drag in the whole
      ;; of GNOME - a second bar, a second notification daemon and a second
      ;; portal beside the session's own - so they stay out of both lists, and
      ;; so does the shell these packages would otherwise have to belong to.
      (for-each (lambda (name)
                  (parameterize ((init-system 'runit))
                    (assert-true (not (in? (map xbps-package-name (apps-packages))
                                           name))
                      #:name (string-append name " is not installed on Void")))
                  (parameterize ((init-system 'systemd))
                    (assert-true (not (in? (map apt-package-name (apps-packages))
                                           name))
                      #:name (string-append name
                                            " is not installed on Debian"))))
                '("gnome" "gnome-core" "gnome-shell" "gnome-session"
                  "gnome-desktop" "gnome-control-center" "gnome-initial-setup"
                  "gnome-tweaks")))
    (test "The Browser Super+I Runs Is The One The List Installs"
      ;; The key table and the package list are two files, and the failure this
      ;; pairs is the one a spelling drifts into: a browser renamed on one side
      ;; is a fresh machine whose browser key opens nothing, which no list
      ;; assertion on its own can see.
      (let ((run (keybinding-run (browser-binding))))
        (parameterize ((init-system 'runit))
          (assert-true (in? (map xbps-package-name (apps-packages)) run)
            #:name "Void installs the browser the key runs"))
        (parameterize ((init-system 'systemd))
          (assert-true (in? (map apt-package-name (apps-packages)) run)
            #:name "And so does Debian"))))
    (test "The Dock Launches What The Machine Installed"
      ;; Each row is (NAME COMMAND ICON), and the command is how this target has
      ;; the application: the distribution's own binary - which is not always
      ;; the package's name - or `flatpak run' with the id that installed it.
      (let ((void-rows (parameterize ((init-system 'runit)) (apps-dock)))
            (debian-rows (parameterize ((init-system 'systemd)) (apps-dock)))
            (installed (append (apps-flatpak) (apps-flatpakref-ids)))
            (flatpak-rows
             (filter (lambda (row) (string-prefix? "flatpak run " (cadr row)))
                     (parameterize ((init-system 'runit)) (apps-dock)))))
        (assert-true (any (lambda (row) (string=? (cadr row) "firefox")) void-rows)
          #:name "Void's dock runs `firefox'")
        (assert-true (any (lambda (row) (string=? (cadr row) "firefox-esr"))
                          debian-rows)
          #:name "Debian's dock runs the binary Debian installs")
        (assert-equal #:expect installed
          #:got (map caddr flatpak-rows)
          #:name "Its Flatpak rows are exactly the Flatpak half this machine installs")
        (assert-equal #:expect '()
          #:got (remove (lambda (row) (not (string=? (car row) (caddr row))))
                        flatpak-rows)
          #:name "And each one is labelled with a name rather than with its id")
        (assert-equal #:expect '()
          #:got (remove (lambda (name) (any (lambda (row) (string=? (cadr row) name))
                                            void-rows))
                        '("chromium" "nautilus -w" "gimp" "obs"))
          #:name "The distribution's rows run the binaries their packages install")))
    (test "Every Name Is One Its Manager Accepts"
      ;; The managers are handed argument vectors, and the only check a name gets
      ;; is its shape: a name that cannot be an option and cannot split in two.
      (parameterize ((init-system 'runit))
        (assert-equal #:expect '()
          #:got (remove (lambda (package)
                          (package-backend-valid-package? xbps-backend package))
                        (apps-packages))
          #:name "Every Void name is a name xbps-install can be given"))
      (parameterize ((init-system 'systemd))
        (assert-equal #:expect '()
          #:got (remove (lambda (package)
                          (package-backend-valid-package? apt-backend package))
                        (apps-packages))
          #:name "Every Debian name is a name apt-get can be given")))
    (test "The Third-Party Applications Come From Flatpak"
      ;; Signal and Bruno are in no distribution's repositories, and 1Password
      ;; is neither a package nor a catalog entry: its vendor publishes a ref.
      (for-each (lambda (id)
                  (assert-true (in? (apps-flatpak) id)
                    #:name (string-append id " is a Flatpak application")))
                '("org.signal.Signal" "com.usebruno.Bruno"))
      (assert-equal #:expect '()
        #:got (remove flatpak-app-id? (apps-flatpak))
        #:name "Every id is one Flatpak accepts")
      (for-each (lambda (url)
                  (assert-true (flatpakref-url? url)
                    #:name "The ref is an https URL on a vendor"))
                (apps-flatpakrefs))
      (assert-true (any (lambda (url)
                          (contains? url "1password.com"))
                        (apps-flatpakrefs))
        #:name "And 1Password's is the vendor's own")
      ;; The vault the tree installs is a Flatpak ref.  The session's login line
      ;; and the bar's key glyph read one setting, and a default naming a bare
      ;; `1password` binary the tree never installs is a key that does nothing.
      (let ((command (heks-linux-password-command)))
        (assert-true (string-prefix? "flatpak run " command)
          #:name "The password command opens the Flatpak the tree installs")
        (assert-true (and (string-prefix? "flatpak run " command)
                       (if (member (substring command
                                              (string-length "flatpak run "))
                                   (apps-flatpakref-ids))
                         #t
                         #f))
          #:name "With the id its vendor ref installs")))))

(define (plan-cases)
  (suite "The Plan Is What Gets Run"
    #:concurrent? #f
    (test "One Command For The Distribution, One Per Flatpak Application"
      ;; xbps-install and apt-get take every name at once; flatpak installs one
      ;; application per command.  The plan is the shape of that difference.
      (parameterize ((init-system 'runit))
        (assert-true (plan-occurs? "xbps-install -S --yes")
          #:name "The distribution's packages are one command"))
      (parameterize ((init-system 'systemd))
        (assert-true (plan-occurs? "apt-get install")
          #:name "Debian's packages are one command"))
      (parameterize ((init-system 'runit))
        (assert-equal #:expect 1
          #:got (count (lambda (line) (contains? line "xbps-install"))
                       (plan-lines))
          #:name "And it is not repeated per package")))
    (test "The Distribution's Half Arrives Without Flatpak"
      ;; A machine that has not installed the development set has no flatpak, and
      ;; the browser and the file manager must still arrive: they are what the
      ;; desktop opens by itself.
      (with-environment '(("PATH" . "/nonexistent"))
                        (lambda ()
                          (parameterize ((init-system 'runit))
                            (assert-true (plan-occurs? "xbps-install -S --yes")
                              #:name "The packages are still installed")
                            (assert-equal #:expect 1
                              #:got (length (apps-install-plan))
                              #:name "And nothing asks for Flatpak")))))))

(define (spec)
  ;; Sequential: one case hands the process a @env{PATH} with no `flatpak' on it,
  ;; and `setenv' is not fiber-local - a case beside it would read the answer to a
  ;; question it never asked.
  (veritas-run #:concurrent? #f (target-cases) (package-cases) (plan-cases)))
