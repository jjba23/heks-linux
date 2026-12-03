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

(define (apps-install-plan)
  "Return the commands that install a workstation's applications.

The distribution's packages are one command, because its manager takes every
name at once.  The Flatpak applications are one command each, because Flatpak
installs one application at a time, and the vendor refs are one command each for
the same reason.

A machine without Flatpak gets the distribution half and nothing else: the four
programs the desktop opens by itself arrive anyway, and the third-party
applications wait for the development set that carries Flatpak."
  (append
   (case (apps-distribution)
     [(void) (list (xbps-install-args (apps-packages)))]
     [(debian) (list (apt-install-args (apps-packages)))])
   (if (program-on-path? "flatpak")
     (append (map flatpak-install-args (heks-linux-apps-flatpak))
             (map flatpakref-install-args (apps-flatpakrefs)))
     '())))

(define (install-apps)
  "Install the applications this desktop's keys, dock and menus name.

The distribution's first: a machine with no Flatpak still gets its browser, its
file manager, its editor and its recorder, which are the ones the desktop opens
by itself.  Then the Flatpak half, when Flatpak is there - and a machine that has
not installed the development set yet is told once, rather than twice or
silently."
  (for-each (lambda (argv)
              (run-package-command (car argv) (cdr argv)))
            (apps-install-plan))
  (unless (program-on-path? "flatpak")
    (format #t "\nflatpak is not installed: the Flatpak applications are skipped.\n")
    (format #t "Run maak install-xbps, then this task again.\n")))

;;; apps.scm ends here
