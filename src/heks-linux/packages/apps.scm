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
            apps-packages
            apps-flatpak
            apps-flatpakrefs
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

(define (apps-packages)
  "Return the distribution packages a workstation opens.

The names are the target's own spellings - Void's @code{google-chrome} and
@code{obs}, Debian's @code{firefox-esr} and @code{obs-studio} - and sorted, so a
machine that adds its own installs them in the same order twice."
  (case (apps-distribution)
    [(void)
     (package-sorted-set (heks-linux-apps-xbps) xbps-package-name)]
    [(debian)
     (package-sorted-set (heks-linux-apps-apt) apt-package-name)]))

(define (apps-flatpak)
  "Return the Flatpak applications a workstation opens, by id."
  (map flatpak-app-id (heks-linux-apps-flatpak)))

(define (apps-flatpakrefs)
  "Return the vendor @file{.flatpakref} URLs a workstation opens."
  (heks-linux-apps-flatpakrefs))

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
    (append (map flatpak-install-args (heks-linux-apps-flatpak))
            (map flatpakref-install-args (apps-flatpakrefs)))
    '()))

(define (apps-install-plan)
  "Return the commands that install a workstation's applications.

The distribution's half first and then the Flatpak one - which is also the order
the setup runs them in, as its two owners."
  (append (apps-distribution-plan)
          (apps-flatpak-plan)))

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
