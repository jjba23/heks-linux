;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unsloth Desktop: the local-model window, installed from the project's own
;; release because no package manager carries it.
;;
;; The model runners this tree takes from a catalog - Jan, Cherry Studio - are
;; Flatpaks, and the one it used to take, LM Studio, was one too.  Unsloth
;; Desktop is not on Flathub and no distribution list has it: the project
;; publishes a @file{.deb} for Debian and Ubuntu and an AppImage for every other
;; Linux.  A catalog that named it would be a catalog that installs nothing, so
;; it is a vendor release instead - pinned, digest-checked and placed in
;; @file{~/.local/bin}.
;;
;; The AppImage is the program, so there is nothing to unpack and the release is
;; declared with @code{#:archive? #f}.  The pin is the release tag, and "is it
;; installed" is a stamp written beside the artefact rather than the AppImage's
;; own @code{--version}: an Electron application asked for one opens a window
;; instead of answering, which is not a question an installer may ask.
;;
;; @code{maak install-unsloth} installs it.  A home reconfigure leaves it alone,
;; because installing it downloads 170 MB.
;;
;; It also writes the desktop entry, because the launcher reads applications
;; from the XDG menu and not from the PATH: a window that is only a file in
;; @file{~/.local/bin} is one a person has to already know the name of.  The
;; icon is copied out of the AppImage's own tree, so the entry wears the mark
;; the project drew rather than a name no theme has.

;;; Code:

(define-module (heks-linux unsloth)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (heks-linux versions)
  #:use-module (ice-9 textual-ports)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (unsloth-desktop-version
            unsloth-desktop-url
            unsloth-desktop-urls
            unsloth-desktop-digest
            unsloth-desktop-dir
            unsloth-desktop-filename
            unsloth-desktop-stamp
            unsloth-desktop-binary
            unsloth-desktop-release
            unsloth-desktop-current?
            unsloth-desktop-entry
            unsloth-desktop-entry-dir
            unsloth-desktop-entry-filename
            unsloth-desktop-icon
            unsloth-desktop-icon-dir
            unsloth-desktop-icon-path
            install-unsloth-desktop))

(define s
  (scriba-auto-logger))

(define (unsloth-home)
  "Return the home directory the artefact and its stamp are placed under."
  (or (getenv "HOME") "/tmp"))

;; The release tag the vendor publishes the AppImage under, read from the
;; catalog: the version is one fact and `(heks-linux versions)' is where it is
;; written.  The URL and the digest are the rest of the pin.
(define unsloth-desktop-version
  (make-parameter (version-of 'unsloth-desktop)))

(define (unsloth-desktop-url)
  "Return the AppImage URL of the pinned release.

@example
(unsloth-desktop-url)
@end example"
  (format #f
          "https://github.com/unslothai/unsloth/releases/download/v~a/\
Unsloth-Desktop-Linux.AppImage"
          (unsloth-desktop-version)))

;; The project publishes the Linux AppImage for x86_64 only; an ARM64 machine
;; gets a @file{.deb} and no AppImage, which is an architecture the release does
;; not answer for rather than one it silently installs the wrong build on.
(define (unsloth-desktop-urls)
  "Return the architecture-to-artefact table of the pinned release."
  (list (cons "x86_64" (unsloth-desktop-url))))

;; The SHA-256 GitHub publishes for the asset.  A pin without it would install
;; whatever the URL answered that day.
(define unsloth-desktop-digest
  (make-parameter
   "9664654ac22ca3bd3b220a60c75c84599ae89cf83a0406231db49789a5027fc2"))

(define unsloth-desktop-dir
  (make-parameter (format #f "~a/.local/bin" (unsloth-home))))

;; The AppImage is published as `Unsloth-Desktop-Linux.AppImage'; a program on
;; the PATH is spelled the way a person types it.
(define unsloth-desktop-filename
  (make-parameter "unsloth-desktop"))

(define (unsloth-desktop-stamp)
  "Return the file that records which release the machine has.

It lives under @env{XDG_STATE_HOME} because it is state and not configuration:
deleting it makes the next install fetch the artefact again, and nothing else
reads it."
  (format #f "~a/unsloth-desktop.version"
          (or (getenv "XDG_STATE_HOME")
            (format #f "~a/.local/state" (unsloth-home)))))

(define (unsloth-desktop-release)
  "Return the vendor record of the pinned Unsloth Desktop release.

@example
(vendor-release-version (unsloth-desktop-release))
@end example"
  (vendor-release 'unsloth-desktop
                  #:version (unsloth-desktop-version)
                  #:urls (unsloth-desktop-urls)
                  #:binary "Unsloth-Desktop-Linux.AppImage"
                  #:filename (unsloth-desktop-filename)
                  #:dir (unsloth-desktop-dir)
                  #:digest (unsloth-desktop-digest)
                  #:archive? #f
                  #:current? unsloth-desktop-current?))

(define (unsloth-desktop-binary)
  "Return the path Unsloth Desktop is installed at."
  (vendor-release-binary-path (unsloth-desktop-release)))

(define (unsloth-desktop-current?)
  "Return @code{#t} when the artefact on disk is the pinned release.

Both halves are needed: the file can be deleted by a cleanup that leaves the
stamp, and the stamp can name a release the file is not.  Asking the AppImage
itself is not an option - see the commentary above."
  (let ((binary (unsloth-desktop-binary))
        (stamp (unsloth-desktop-stamp)))
    (and (file-exists? binary)
      (file-exists? stamp)
      (string=? (string-trim-both
                 (call-with-input-file stamp get-string-all))
                (unsloth-desktop-version)))))

(define (write-unsloth-desktop-stamp)
  "Record the release now on disk, so the next install can skip the download."
  (let ((stamp (unsloth-desktop-stamp)))
    (ensure-directory-tree! (dirname stamp))
    (call-with-output-file stamp
                           (lambda (port)
                             (display (unsloth-desktop-version) port)))))

;; --- The entry the launcher reads ----------------------------------------

(define (unsloth-data-dir)
  "Return the XDG data directory the entry and the icon are placed under.

Asked of the environment rather than assumed: a session that moved
@env{XDG_DATA_HOME} reads @file{~/.local/share} only when nothing else is set,
and an entry written to the directory nobody scans is an icon that never
appears."
  (or (getenv "XDG_DATA_HOME")
    (format #f "~a/.local/share" (unsloth-home))))

(define unsloth-desktop-entry-filename
  (make-parameter "unsloth-desktop.desktop"))

(define unsloth-desktop-entry-dir
  (make-parameter (format #f "~a/applications" (unsloth-data-dir))))

;; The icon's name in the theme, which is the name the AppImage gives the file
;; inside its own tree.
(define unsloth-desktop-icon
  (make-parameter "unsloth-studio"))

(define unsloth-desktop-icon-dir
  (make-parameter
   (format #f "~a/icons/hicolor/512x512/apps" (unsloth-data-dir))))

(define (unsloth-desktop-icon-path)
  "Return the path the icon is copied to, in the theme the session reads."
  (format #f "~a/~a.png" (unsloth-desktop-icon-dir) (unsloth-desktop-icon)))

(define (unsloth-icon-in-release)
  "Return the path of the icon inside the AppImage's own tree."
  (format #f "usr/share/icons/hicolor/512x512/apps/~a.png"
          (unsloth-desktop-icon)))

(define* (unsloth-desktop-entry #:key (icon (unsloth-desktop-icon)))
  "Return the desktop entry that puts the window in the launcher.

@var{icon} is a name in the icon theme: the installer passes the theme's generic
program mark when the release would not unpack its own, so the entry always
names something the session can draw."
  (string-append
   "[Desktop Entry]\n"
   "Type=Application\n"
   "Name=Unsloth Desktop\n"
   "Comment=Run and tune local models on this machine\n"
   (format #f "Exec=~a\n" (unsloth-desktop-filename))
   (format #f "Icon=~a\n" icon)
   "Terminal=false\n"
   ;; One main category, because a second is a menu entry drawn twice.
   "Categories=Development;\n"))

(define (install-unsloth-icon)
  "Copy the icon out of the AppImage, once.

The AppImage is a squashfs and its runtime unpacks one path out of it with
@code{--appimage-extract}, which needs no mount.  The answer is whether the icon
is in the theme afterwards: a machine that refuses to unpack one gets the
theme's generic program mark, not a failed install of a working program."
  (let ((target (unsloth-desktop-icon-path)))
    (if (file-exists? target)
      #t
      (let ((work (format #f "~a/heks-unsloth-icon-~a"
                          (or (getenv "TMPDIR") "/tmp") (getpid))))
        (catch #t
               (lambda ()
                 (ensure-directory-tree! work)
                 (let ((previous (getcwd)))
                   (dynamic-wind
                     (lambda () (chdir work))
                     (lambda ()
                       (unless (zero? (system* (unsloth-desktop-binary)
                                               "--appimage-extract"
                                               (unsloth-icon-in-release)))
                         (error
                          "install-unsloth: the release would not unpack its icon")))
                     (lambda () (chdir previous))))
                 (ensure-directory-tree! (unsloth-desktop-icon-dir))
                 (copy-file (format #f "~a/squashfs-root/~a"
                                    work (unsloth-icon-in-release))
                            target))
               (lambda (key . args)
                 (log-info s
                           "No icon unpacked from the release (~a): the entry names the theme's"
                           key)))
        (when (file-exists? work)
          (remove-directory-tree! work))
        (file-exists? target)))))

(define (install-unsloth-desktop)
  "Install Unsloth Desktop at the pinned release, unless it is already there.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/unsloth-settings.scm} first, which is where a
machine pins a different release or places the artefact elsewhere.

What lands is the program, its stamp, the icon and the entry that puts the
window in the launcher; the last two are written every time, because a person
who deleted the entry wants it back without a second 170 MB download."
  (load-local-overrides '(heks-linux unsloth)
                        'unsloth-settings)
  (log-info s "Installing Unsloth Desktop")
  (let* ((path (install-vendor-release (unsloth-desktop-release)))
         (icon? (install-unsloth-icon)))
    (write-unsloth-desktop-stamp)
    (install-config-file! #:name (unsloth-desktop-entry-filename)
                          #:dir (unsloth-desktop-entry-dir)
                          #:contents
                          (unsloth-desktop-entry
                           #:icon (if icon?
                                    (unsloth-desktop-icon)
                                    "application-x-executable-symbolic")))
    (log-success s "Unsloth Desktop is installed at ~a" path)
    path))

;;; unsloth.scm ends here
