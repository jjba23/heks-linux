;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The applications a workstation opens, from the three places they come from.
;;
;; The desktop's own keys, dock and menus name programs - the browser on
;; @kbd{Super+I}, the file manager on @kbd{Super+B}, the editor the capture menu
;; falls back to, the recorder a video is handed to, the vault behind the bar's
;; key glyph.  A machine without them has keys that say nothing, so this module
;; is what the wizard's checklist and @code{maak install-apps} run: the
;; distribution's packages, the Flatpak applications the catalog already knows,
;; and the vendor ref that installs the one neither of them carries.
;;
;; It is a plan before it is an install.  @code{apps-install-plan} answers with
;; one argument vector per command and the specs read it, because a key that
;; names an application is a test rather than a step somebody checks by pressing
;; it.
;;
;; Which distribution list is the target's, and the target is the init system
;; the render runs under, exactly as @code{(heks-linux services)} reads it:
;; runit is Void's, systemd is Debian's, and those are the two lists this tree
;; keeps.

;;; Code:

(define-module (heks-linux packages apps)
  #:declarative? #t
  #:use-module (heks-linux packages)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux packages flatpak)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux services)
  #:use-module (heks-linux validation)
  #:export (apps-distribution
            apps-dock
            apps-packages
            apps-flatpak
            apps-flatpakrefs
            apps-flatpakref-ids
            apps-distribution-plan
            apps-flatpak-plan
            apps-install-plan
            install-apps))

(define (apps-distribution)
  "Return which distribution's application list this machine takes.

Two answers and no guess: @code{'void} under runit, @code{'debian} under
systemd.  A target this tree keeps no list for is an error rather than a silent
nothing, because an application set that installs no applications is worse than
one that says it does not know."
  (case (init-system)
    [(runit) 'void]
    [(systemd) 'debian]
    [else (error "no application list for this init system:" (init-system))]))

;; GNOME parts one target's repositories do not carry are installed as the
;; application's Flathub build: native first, Flatpak when the distribution has
;; no package for it.  Each row is the Flathub id and the targets whose own
;; repositories carry no name for that application.
;;
;; `gnome-logs' is Debian 13's package and Void has no `gnome-logs' at all - its
;; `gnome-system-log' is a different program - so Void takes `org.gnome.Logs'
;; from Flathub.  `gnome-notes' is in neither distribution, so both do.  An
;; application a distribution does package is named in that target's list and
;; never here: two copies of one application is not what "preferably native"
;; means.
(define apps-flatpak-fallbacks
  (make-parameter
   '(("org.gnome.Logs" void)
     ("org.gnome.Notes" void debian))))

(define (apps-flatpak-fallback-ids)
  "Return the Flatpak ids standing in for the GNOME parts this target lacks."
  (let ((distribution (apps-distribution)))
    (map car
         (filter (lambda (row)
                   (if (member distribution (cdr row)) #t #f))
                 (apps-flatpak-fallbacks)))))

(define (apps-packages)
  "Return the distribution packages a workstation opens.

The names are the target's own spellings - Void's @code{chromium} and
@code{obs}, Debian's @code{firefox-esr} and @code{obs-studio} - and sorted, so a
machine that adds its own installs them in the same order twice."
  (case (apps-distribution)
    [(void)
     (package-sorted-set (heks-linux-apps-xbps) xbps-package-name)]
    [(debian)
     (package-sorted-set (heks-linux-apps-apt) apt-package-name)]))

(define (apps-flatpak-apps)
  "Return the Flatpak applications a workstation opens, as application records.

The catalog's own two plus whatever GNOME parts this target's packages do not
carry, which the fallback table names."
  (append (heks-linux-apps-flatpak)
          (map flatpak-app (apps-flatpak-fallback-ids))))

(define (apps-flatpak)
  "Return the Flatpak applications a workstation opens, by id."
  (map flatpak-app-id (apps-flatpak-apps)))

(define (apps-flatpakrefs)
  "Return the vendor @file{.flatpakref} URLs a workstation opens."
  (heks-linux-apps-flatpakrefs))

(define (apps-flatpakref-ids)
  "Return the application ids those refs install, which is how to launch them."
  (heks-linux-apps-flatpakref-ids))

(define (apps-distribution-plan)
  "Return the command that installs the distribution's application packages.

The distribution's packages are one command, because its manager takes every name
at once.  They are the machine's, so this is the half that needs root."
  (case (apps-distribution)
    [(void) (list (xbps-install-args (apps-packages)))]
    [(debian) (list (apt-install-args (apps-packages)))]))

(define (apps-flatpak-plan)
  "Return the commands that install the Flatpak applications, one each.

The Flatpak applications are one command each, because Flatpak installs one
application at a time, and the vendor refs are one command each for the same
reason.  They are installed into the user installation, so this is the half that
needs the account whose home they land in.

A machine without Flatpak gets nothing here: the four programs the desktop opens
by itself arrive with the distribution's half, and the third-party applications
wait for the development set that carries Flatpak."
  (if (program-on-path? "flatpak")
    (append (map flatpak-install-args (apps-flatpak-apps))
            (map flatpakref-install-args (apps-flatpakrefs)))
    '()))

(define (apps-install-plan)
  "Return the commands that install a workstation's applications.

The distribution's half first and then the Flatpak one - which is also the order
the setup runs them in, as its two owners."
  (append (apps-distribution-plan)
          (apps-flatpak-plan)))

;; The dock's label for a Flatpak application, by id.
;;
;; The id's last segment is close to the name and not the name: `OnePassword'
;; for 1Password.  A table of labels rather than a heuristic, and the spec
;; asserts every id this desktop installs has one - a new application is a
;; label somebody chooses, not a guess the dock makes.
(define flatpak-dock-names
  '(("org.signal.Signal" . "Signal")
    ("com.usebruno.Bruno" . "Bruno")
    ("com.onepassword.OnePassword" . "1Password")
    ;; The GNOME parts a target's repositories do not carry: their Flathub ids
    ;; are on the dock when the native package is not (see
    ;; `apps-flatpak-fallbacks').
    ("org.gnome.Logs" . "Logs")
    ("org.gnome.Notes" . "Notes")))

(define (apps-dock)
  "Return the dock's applications on this target, as (NAME COMMAND ICON) rows.

The command is what this machine did with the application rather than a second
list of names to keep in step with the package lists: a distribution's package
launches its own binary - which is not always the package name, `firefox-esr' on
Debian and `firefox' on Void - and an application no distribution carries
launches through @command{flatpak run} with the id that installed it.  An icon
that runs the wrong one of those is an icon that opens nothing, which is what
this replaces: the dock named @command{1password} and @command{spotify} on
machines that have neither.

The order is how the dock reads - browsers, then what files and pictures are
opened with, then what a conversation and a recording are."
  (append (case (apps-distribution)
            [(void)
             '(("Chromium" "chromium" "chromium")
               ("Firefox" "firefox" "firefox"))]
            [(debian)
             ;; Debian's browser binary is named after the package; the
             ;; application, and the icon that marks it, are still Firefox's.
             '(("Chromium" "chromium" "chromium")
               ("Firefox" "firefox-esr" "firefox"))])
          (list (list "Files" "nautilus -w" "org.gnome.Nautilus")
                (list "GIMP" "gimp" "gimp")
                (list "OBS" "obs" "com.obsproject.Studio"))
          ;; The Flatpak half, by id: the apps the catalog installs and the ones
          ;; a vendor's ref does, launched the only way they exist here.
          (map (lambda (id)
                 (list (or (assoc-ref flatpak-dock-names id) id)
                       (format #f "flatpak run ~a" id)
                       id))
               (append (apps-flatpak) (apps-flatpakref-ids)))))

(define* (install-apps #:key (distribution? #t) (flatpak? #t))
  "Install the applications this desktop's keys, dock and menus name.

The distribution's first: a machine with no Flatpak still gets its browser, its
file manager, its editor and its recorder, which are the ones the desktop opens
by itself.  Then the Flatpak half, when Flatpak is there - and a machine that has
not installed the development set yet is told once, rather than twice or
silently.

@var{distribution?} and @var{flatpak?} select one half.  The halves are two
privileges - the machine's packages are root's, the Flatpak ones are the account's
- so a caller that has root and no terminal to answer a password on runs them
separately, each as its own owner.  @code{heks-setup} does:

@example
maak install-apps -- packages
maak install-apps -- flatpak
@end example"
  (when distribution?
    (for-each (lambda (argv)
                (run-package-command (car argv) (cdr argv)))
              (apps-distribution-plan)))
  (when flatpak?
    (for-each (lambda (argv)
                (run-package-command (car argv) (cdr argv)))
              (apps-flatpak-plan))
    (unless (program-on-path? "flatpak")
      (format #t "\nflatpak is not installed: the Flatpak applications are skipped.\n")
      (format #t "Run maak install-xbps, then this task again.\n"))))

;;; apps.scm ends here
