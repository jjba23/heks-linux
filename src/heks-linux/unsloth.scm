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

;;; Code:

(define-module (heks-linux unsloth)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (ice-9 textual-ports)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:use-module (srfi srfi-13)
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
            install-unsloth-desktop))

(define s
  (scriba-auto-logger))

(define (unsloth-home)
  "Return the home directory the artefact and its stamp are placed under."
  (or (getenv "HOME") "/tmp"))

;; The release tag the vendor publishes the AppImage under.  One line to bump:
;; the URL and the digest are the rest of the pin.
(define unsloth-desktop-version
  (make-parameter "0.1.925-beta"))

(define (unsloth-desktop-url)
  "Return the AppImage URL of the pinned release.

@example
(unsloth-desktop-url)
@end example"
  (format #f
          "https://github.com/unslothai/unsloth/releases/download/v~a/Unsloth-Desktop-Linux.AppImage"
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

(define (install-unsloth-desktop)
  "Install Unsloth Desktop at the pinned release, unless it is already there.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/unsloth-settings.scm} first, which is where a
machine pins a different release or places the artefact elsewhere."
  (load-local-overrides '(heks-linux unsloth)
                        'unsloth-settings)
  (log-info s "Installing Unsloth Desktop")
  (let ((path (install-vendor-release (unsloth-desktop-release))))
    (write-unsloth-desktop-stamp)
    (log-success s "Unsloth Desktop is installed at ~a" path)
    path))

;;; unsloth.scm ends here
