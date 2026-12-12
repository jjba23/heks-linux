;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The icon themes: Tela, every colour and brightness variant upstream ships.
;;
;; The desktop wears one of them per palette: the palette's GTK accent picks
;; the colour, and its dark or light classification picks the brightness.  That
;; is why the whole set is installed rather than only the variant in use - a
;; palette switch re-renders GTK, dconf and the dock, and the theme it asks for
;; has to be on disk before the switch happens.
;;
;; Tela is in neither distribution's list here, nor in Guix, so the installation
;; is a checkout at a released tag rather than a distribution package - the same
;; shape the wallpaper collection has.  The tag is written here and nowhere
;; else, so `maak install-icon-files' puts the same artwork on every machine
;; and `maak update-guix' cannot move it.
;;
;; Upstream ships an installer that renders each variant from its sources, so
;; the checkout is run rather than copied.  The generated themes land in
;; ~/.local/share/icons, which GTK searches before the profile.  That directory
;; is also what the image build checks, so a task that silently installed
;; nothing fails the build instead of shipping a desktop whose icons fall back
;; to hicolor.
;;
;; The task installs once per tag and not once per run: the tag it rendered is
;; stamped beside the checkout, and the stamp plus each theme's index.theme is
;; what says the set is already there.  The pin keeps its meaning, because a
;; bumped tag is a different stamp and installs again; deleting the checkout
;; directory is how a run is forced.
;;
;;; Code:

(define-module (heks-linux icons)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (raise-unknown-icon-accent-exception
            tela-icon-accents
            tela-icon-colors
            tela-icon-brightnesses
            tela-icon-theme
            tela-icon-themes
            tela-icon-repository
            tela-icon-tag
            tela-icon-checkout-dir
            tela-icon-dir
            record-tela-icons-installed!
            tela-icons-installed?
            install-tela-icons))

(define s
  (scriba-auto-logger))

;; --- The pinned source ---
;;
;; Each entry is (name url tag).  The tag is a release, not a branch: a branch
;; would make two machines that ran the task a week apart wear different
;; artwork, and the palette asks for a theme by name.  Bumping the tag is one
;; line here, the way a channel pin is one line in channels.scm.

(define tela-icon-repository
  '(tela-icon-theme
    "https://github.com/vinceliuice/Tela-icon-theme.git"
    "2026-07-07"))

;; --- The variants ---
;;
;; Upstream's installer takes a colour and a brightness and writes one theme
;; directory per pair.  The colour list is what `install.sh -a' renders; the
;; last four are the distribution and editor colours upstream also ships, kept
;; so the installed set is the complete one even though no palette names them.
;;
;; The standard colour is the bare @code{Tela} directory, which is the blue
;; artwork; every other colour appends its own name.

(define tela-icon-colors
  '("standard" "black" "blue" "brown" "green" "grey" "orange" "pink"
    "purple" "red" "yellow" "manjaro" "ubuntu" "dracula" "nord"))

;; A brightness of "" is the plain theme.  The other two adjust the glyphs for
;; a light or a dark interface, which is what lets the icons follow a palette's
;; own classification rather than only its accent.

(define tela-icon-brightnesses
  '("" "-light" "-dark"))

(define (tela-color-name color)
  "Return the Tela theme directory name for @var{color}.
The standard colour is the bare @code{Tela} directory; every other colour
appends its name to it."
  (if (string=? color "standard")
    "Tela"
    (string-append "Tela-" color)))

(define (tela-icon-themes)
  "Return every theme name @code{install-tela-icons} puts in place.
The result is every colour variant at each brightness, because a palette picks
one and the next palette switch may ask for another."
  (append-map (lambda (color)
                (map (lambda (brightness)
                       (string-append (tela-color-name color) brightness))
                     tela-icon-brightnesses))
              tela-icon-colors))

;; --- Palette accents to colour variants ---
;;
;; A palette names a symbolic GTK accent, and this is where that accent becomes
;; the artwork of the same colour.  Tela ships no aqua, teal, cyan, lime,
;; indigo, navy or sand, so those take the nearest colour it does ship: the
;; cool ones take blue, lime takes green and sand takes yellow.  GTK's
;; `purple', `slate' and `graphite' have no Tela spelling of their own, so they
;; are translated the way GTK itself translates them.
;;
;; The reverse spellings are listed too, because a palette is free to name its
;; accent the way the icons do.

(define tela-icon-accents
  '((red . "red")
    (orange . "orange")
    (yellow . "yellow")
    (lime . "green")
    (green . "green")
    (aqua . "blue")
    (teal . "blue")
    (cyan . "blue")
    (blue . "blue")
    (indigo . "blue")
    (navy . "blue")
    (violet . "purple")
    (purple . "purple")
    (magenta . "pink")
    (pink . "pink")
    (brown . "brown")
    (sand . "yellow")
    (grey . "grey")
    (gray . "grey")
    (graphite . "grey")
    (slate . "grey")
    (black . "black")))

(define (raise-unknown-icon-accent-exception accent)
  "Raise an exception naming an accent that has no Tela icon theme.
Called by @code{tela-icon-theme} so a palette whose @code{gtk-accent} has no
colour variant stops the run instead of quietly wearing a fallback set."
  (raise-exception
   (make-exception-with-message
    (format #f "exception ocurred! unknown icon accent selected: ~a" accent))))

(define* (tela-icon-theme accent #:key dark?)
  "Return the Tela icon theme that matches @var{accent} and @var{dark?}.
@var{accent} is a palette's symbolic GTK accent, which picks the colour
variant.  A dark palette takes the @code{-dark} brightness and a light one
takes @code{-light}, so the icons follow the same accent and contrast as the
rest of the desktop.  An accent Tela has no colour for raises rather than
returning a name nothing installs."
  (string-append (tela-color-name
                  (or (assoc-ref tela-icon-accents accent)
                    (raise-unknown-icon-accent-exception accent)))
                 (if dark? "-dark" "-light")))

;; --- Installing ---
;;
;; `git clone' at the pinned tag, then upstream's installer.  The installer
;; renders each variant from the checkout's sources, so there is nothing to
;; copy: it is run with `-a' for every colour and writes every brightness
;; itself.

;; The two directories the install touches, as parameters so that a spec or a
;; re-render can point them at a scratch directory.  The first is this module's
;; own checkout, beside the dotfiles; the second is where the themes land - GTK
;; searches it before the profile, which is what makes the themes here win over a
;; copy a previous install left behind.

(define tela-icon-checkout-dir
  (make-parameter (format #f "~a/.config/tela-icons" (or (getenv "HOME") "/tmp"))))

(define tela-icon-dir
  (make-parameter (format #f "~a/.local/share/icons" (or (getenv "HOME") "/tmp"))))

(define (path-exists? path)
  "Return @code{#t} when @var{path} exists, without following a dangling link."
  (catch 'system-error
         (lambda () (lstat path) #t)
         (lambda _ #f)))

(define (tela-icon-tag)
  "Return the released tag @code{tela-icon-repository} pins."
  (caddr tela-icon-repository))

;; The stamp that says which tag was rendered, beside the checkout.  It is
;; written after upstream's installer returns, so a run that died halfway leaves
;; none, and a tag bump leaves one that names another tag.
(define (tela-icon-stamp-file)
  (format #f "~a/installed-tag" (tela-icon-checkout-dir)))

(define* (record-tela-icons-installed! #:key (tag (tela-icon-tag)))
  "Write the stamp that says @var{tag}'s Tela set has been rendered.

The stamp is the whole memory this module keeps.  @code{tela-icons-installed?}
reads it back, and the tag it holds is what makes a bumped pin install again
instead of being skipped forever.

@example
(record-tela-icons-installed! #:tag \"2020-01-01\")
@end example"
  (install-config-file! #:name "installed-tag"
                        #:dir (tela-icon-checkout-dir)
                        #:contents tag))

(define (tela-icons-installed?)
  "Return @code{#t} when the Tela set this module pins is already on disk.

Two questions, both cheap.  Does the stamp name the tag this module pins - which
is what stops every @command{maak install-icon-files} and every
@command{maak home-reconfigure} from cloning and rendering forty-five themes
again - and does every theme still have the @file{index.theme} GTK reads a
directory as a theme by.  A directory that exists and holds nothing is not an
installation, so the check is on the file rather than on the directory.

@example
(tela-icons-installed?)
@end example"
  (and (let ((stamp (and (path-exists? (tela-icon-stamp-file))
                      (call-with-input-file (tela-icon-stamp-file)
                                            read-line))))
         (and (string? stamp) (string=? stamp (tela-icon-tag))))
    (every (lambda (theme)
             (path-exists? (format #f "~a/~a/index.theme"
                                   (tela-icon-dir) theme)))
           (tela-icon-themes))))

(define (delete-tree path)
  "Remove @var{path} and everything below it; a missing path is not an error."
  (when (path-exists? path)
    (let ((info (lstat path)))
      (if (eq? 'directory (stat:type info))
        (begin
          (for-each (lambda (name)
                      (unless (member name '("." ".."))
                        (delete-tree (format #f "~a/~a" path name))))
                    (scandir path))
          (rmdir path))
        (delete-file path)))))

(define (run-command args)
  "Run @var{args} as one program and raise when it exits non-zero."
  (format #t "~%Executing command: ~a~%" (string-join args " "))
  (let ((status (apply system* args)))
    (unless (and status (zero? status))
      (error "install-tela-icons: command failed:" args))))

(define (install-tela-repository! repository)
  "Check @var{repository} out at its pinned tag and run its installer.
@var{repository} is @code{tela-icon-repository}."
  (let* ((name (symbol->string (car repository)))
         (url (cadr repository))
         (tag (caddr repository))
         (checkout (format #f "~a/~a" (tela-icon-checkout-dir) name)))
    (delete-tree checkout)
    (run-command (list "git" "clone" "--quiet" "--depth" "1"
                       "--branch" tag url checkout))
    (run-command (list "bash" (format #f "~a/install.sh" checkout)
                       "-a" "-d" (tela-icon-dir)))))

(define (install-tela-icons)
  "Install every Tela theme at the tag this module pins, once.

Both the colour and the brightness variants are installed whole: the palettes
derive a theme from their accent and their light or dark classification, so the
variant the next palette switch asks for has to be there before the switch
happens.  The checkout is shallow and pinned, and upstream's installer renders
the themes into @file{~/.local/share/icons} - the directory GTK searches before
the profile - so the installed artwork cannot drift from the tag written here.

The task is a no-op on a machine that has the set: the tag it rendered is
stamped beside the checkout, and a stamp that names this pin plus every theme's
@file{index.theme} is what says there is nothing to do.  A bump of the tag is a
different stamp, so the artwork follows the pin; deleting the checkout directory
is how a run is forced.

Tela is the only icon theme here and Adwaita - which
the desktop already has - is the only cursor set, so stale artwork that shadows
the installed set is exactly what keeps a switch from happening."
  (cond
    [(tela-icons-installed?)
     (log-info s (format #f "Tela icon themes are already installed at ~a"
                         (tela-icon-tag)))]
    [else
      (log-info s "Installing Tela icon themes")
      (ensure-directory-tree! (tela-icon-checkout-dir))
      (ensure-directory-tree! (tela-icon-dir))
      ;; Remove the themes this module owns before installing, so a variant a later
      ;; tag drops does not linger and answer a name upstream no longer ships.
      (for-each (lambda (theme)
                  (delete-tree (format #f "~a/~a" (tela-icon-dir) theme)))
                (tela-icon-themes))
      (install-tela-repository! tela-icon-repository)
      ;; Last, and only after the installer returned: the stamp is what the next
      ;; run reads to decide that there is nothing left to do.
      (record-tela-icons-installed!)
      (log-success s "Installed Tela icon themes")]))
