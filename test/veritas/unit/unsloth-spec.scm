;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux unsloth), the one desktop program this tree
;; installs from a vendor's own release because no catalog carries it.
;;
;; The install downloads 170 MB, so what is asked here is everything around the
;; download: the pin, which is a URL and a digest that must move together, the
;; entry the launcher reads - a program that is only a file on the PATH is one a
;; person has to already know the name of - and the question "is this machine at
;; the pin", which the installer asks before it fetches anything.

;;; Code:

(define-module (veritas unit unsloth-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux unsloth)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define scratch-counter 0)

(define* (scratch-directory #:optional (name "unsloth"))
  "Return a fresh directory no other case renders into.

The suites run as concurrent tasks, so two cases that asked for the same
directory would write one machine's stamp over the other's."
  (set! scratch-counter (+ scratch-counter 1))
  (let ((root (format #f "/tmp/heks-unsloth-spec-~a/~a-~a"
                      (getpid) name scratch-counter)))
    (ensure-directory-tree! root)
    root))

(define (write-executable path contents)
  "Write @var{contents} to @var{path}, executable."
  (call-with-output-file path (lambda (port) (display contents port)))
  (chmod path #o755))

(define (contains? text fragment)
  "Return @code{#t} when @var{fragment} is in @var{text}."
  (and (string-contains text fragment) #t))

(define unsloth-suite
  (suite "Unsloth Desktop Suite"
    #:concurrent? #f

    (test "The Pin Is The Release The Project Publishes"
      ;; The version, the URL and the digest are one pin: a tag bumped without
      ;; the digest installs whatever the URL answers that day, so the digest is
      ;; asked here and not only at install time.
      (assert-true
        (contains? (unsloth-desktop-url)
                   "/releases/download/v0.1.925-beta/Unsloth-Desktop-Linux.AppImage")
        #:name "The URL is the release the version names")
      (assert-equal #:expect 64
        #:got (string-length (unsloth-desktop-digest))
        #:name "And it carries a SHA-256, not a blank")
      (assert-true
        (contains? (unsloth-desktop-url)
                   (string-append "/v" (unsloth-desktop-version) "/"))
        #:name "One line moves the tag, and the URL follows it"))

    (test "The Release Answers For x86_64 And No Other"
      ;; The project publishes an AppImage for x86_64 and a .deb for ARM64, so
      ;; an ARM machine is one this release does not answer for rather than one
      ;; it installs the wrong build on.
      (assert-equal #:expect '(("x86_64" . #t))
        #:got (map (lambda (entry) (cons (car entry) #t))
                   (unsloth-desktop-urls))
        #:name "The table has one row, for x86_64"))

    (test "The Entry Names The Program And The Icon It Placed"
      ;; hittir's applications come from the XDG menu: the entry is what makes
      ;; Unsloth a program in the launcher rather than a file on the PATH.
      (let ((entry (unsloth-desktop-entry)))
        (assert-true (contains? entry "[Desktop Entry]")
          #:name "It is a desktop entry")
        (assert-true (contains? entry "Type=Application")
          #:name "Of the application kind")
        (assert-true (contains? entry "Name=Unsloth Desktop")
          #:name "Named the way the project names it")
        (assert-true (contains? entry "Exec=unsloth-desktop")
          #:name "It runs the program the release is placed as")
        (assert-true (contains? entry "Icon=unsloth-studio")
          #:name "And wears the icon the AppImage carries")
        (assert-true (contains? entry "Terminal=false")
          #:name "It is a window, not a command in a terminal")))

    (test "An Entry For A Release That Unpacked No Icon Still Says What To Draw"
      ;; A machine that refuses to unpack the icon gets an entry that names the
      ;; theme's generic program mark, rather than one that names a file that is
      ;; not there and draws nothing.
      (assert-true
        (contains? (unsloth-desktop-entry
                    #:icon "application-x-executable-symbolic")
                   "Icon=application-x-executable-symbolic")
        #:name "The entry carries the icon it was given"))

    (test "A Machine At The Pin Is Current, And One Missing Either Half Is Not"
      ;; The installer asks this before the 170 MB download, and the AppImage
      ;; cannot be asked: an Electron application given --version opens a window
      ;; instead of answering.
      (let* ((directory (scratch-directory "current"))
             (state (format #f "~a/state" directory))
             (binary (format #f "~a/unsloth-desktop" directory))
             (stamp (format #f "~a/unsloth-desktop.version" state))
             (previous (getenv "XDG_STATE_HOME")))
        (dynamic-wind
          (lambda () (setenv "XDG_STATE_HOME" state))
          (lambda ()
            (parameterize ((unsloth-desktop-dir directory))
              (assert-equal #:expect #f #:got (unsloth-desktop-current?)
                #:name "A machine with neither the artefact nor the stamp is not current")
              (write-executable binary "#!/bin/sh\nexit 0\n")
              (assert-equal #:expect #f #:got (unsloth-desktop-current?)
                #:name "An artefact with no stamp is not current")
              (ensure-directory-tree! state)
              (call-with-output-file stamp
                                     (lambda (port) (display (unsloth-desktop-version) port)))
              (assert-equal #:expect #t #:got (unsloth-desktop-current?)
                #:name "The artefact and the stamp of the same release is current")
              (delete-file binary)
              (assert-equal #:expect #f #:got (unsloth-desktop-current?)
                #:name "A stamp whose artefact is gone is not current")))
          (lambda ()
            (if previous
              (setenv "XDG_STATE_HOME" previous)
              (unsetenv "XDG_STATE_HOME"))))))))

(define (spec)
  ;; Sequential: the cases set @env{XDG_STATE_HOME} for the process, which is not
  ;; fiber-local, so two of them at once would each ask about the other's state
  ;; directory.
  (veritas-run #:concurrent? #f unsloth-suite))
