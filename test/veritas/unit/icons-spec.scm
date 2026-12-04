;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux icons): the Tela variants every palette draws
;; from, and the pinned checkout the installer renders them from.

;;; Code:

(define-module (veritas unit icons-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux icons)
  #:use-module (heks-linux prelude)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (tela-variant? theme)
  "Whether @var{theme} is a Tela theme directory."
  (string-prefix? "Tela" theme))

(define (scratch-directory)
  "Return a fresh directory a test can install a set of icons into."
  (let ((dir (format #f "/tmp/heks-icons-spec-~a" (random 1000000))))
    (ensure-directory-tree! dir)
    dir))

(define (install-a-theme! icons theme)
  "Write the @file{index.theme} that makes @var{theme} one GTK accepts."
  (install-config-file! #:name "index.theme"
                        #:dir (format #f "~a/~a" icons theme)
                        #:contents (format #f "[Icon Theme]~%Name=~a~%" theme)))

(define (install-every-theme! icons)
  "Put every variant this module installs into @var{icons}."
  (for-each (lambda (theme) (install-a-theme! icons theme))
            (tela-icon-themes)))

(define icons-suite
  (suite "Tela Icon Themes Suite"
    (test "Every Variant Is Installed Whole"
      (assert-equal #:expect 15
        #:got (length tela-icon-colors)
        #:name "Tela 2026-07-07 ships fifteen colour variants")
      (assert-equal #:expect 3
        #:got (length tela-icon-brightnesses)
        #:name "Each colour is rendered at three brightnesses")
      (assert-equal #:expect 45
        #:got (length (tela-icon-themes))
        #:name "Fifteen colours at three brightnesses make forty-five themes")
      (assert-equal #:expect 45
        #:got (length (delete-duplicates (tela-icon-themes)))
        #:name "No variant should be installed twice")
      (assert-true (not (not (every tela-variant? (tela-icon-themes))))
        #:name "Every entry should be a Tela theme")
      (assert-true (not (not (member "Tela" (tela-icon-themes))))
        #:name "The standard colour should be the bare Tela theme")
      (assert-true (not (not (member "Tela-purple-light"
                                     (tela-icon-themes))))
        #:name "A colour and brightness pair should be installed"))

    (test "Every Accent Has An Installed Theme"
      (assert-true (not (not (every (lambda (accent)
                                      (and (member
                                            (tela-icon-theme accent
                                                             #:dark? #f)
                                            (tela-icon-themes))
                                        (member
                                         (tela-icon-theme accent
                                                          #:dark? #t)
                                         (tela-icon-themes))))
                                    (map car tela-icon-accents))))
        #:name
        "Every accent should name a theme the installer puts in place"))

    (test "Accents Pick The Matching Variant"
      (assert-equal #:expect "Tela-purple-light"
        #:got (tela-icon-theme 'purple #:dark? #f)
        #:name "A light purple palette should take the light purple artwork")
      (assert-equal #:expect "Tela-purple-dark"
        #:got (tela-icon-theme 'purple #:dark? #t)
        #:name "A dark purple palette should take the dark purple artwork")
      (assert-equal #:expect "Tela-green-light"
        #:got (tela-icon-theme 'green #:dark? #f)
        #:name "Green should take the green artwork")
      (assert-equal #:expect "Tela-blue-light"
        #:got (tela-icon-theme 'cyan #:dark? #f)
        #:name "Cyan should take the nearest colour Tela ships")
      (assert-equal #:expect "Tela-black-dark"
        #:got (tela-icon-theme 'black #:dark? #t)
        #:name "Black should take the black artwork")
      (assert-error (lambda () (tela-icon-theme 'chartreuse #:dark? #f))
        #:name "An accent no Tela variant carries should raise"))
    (test "The Checkout Is Pinned To A Release"
      (assert-equal #:expect 'tela-icon-theme
        #:got (car tela-icon-repository)
        #:name "The installer should name its checkout")
      (assert-equal #:expect "2026-07-07"
        #:got (caddr tela-icon-repository)
        #:name "The installer should clone a released tag, not a branch")
      (assert-true (not (not (and (string-prefix? "https://"
                                                  (cadr tela-icon-repository))
                               (string-suffix? ".git"
                                               (cadr tela-icon-repository)))))
        #:name "The theme should come from its own Git repository"))

    (test "A Machine That Has The Pinned Set Installs Nothing"
      (let* ((scratch (scratch-directory))
             (icons (format #f "~a/icons" scratch))
             (checkout (format #f "~a/tela-icons" scratch)))
        (parameterize ((tela-icon-dir icons)
                       (tela-icon-checkout-dir checkout))
          (install-every-theme! icons)
          (record-tela-icons-installed!)
          (assert-equal #:expect #t
            #:got (tela-icons-installed?)
            #:name "Every variant and the pinned tag should need no work")
          (delete-file (format #f "~a/Tela-purple-dark/index.theme" icons))
          (assert-equal #:expect #f
            #:got (tela-icons-installed?)
            #:name "A theme somebody deleted should be installed again")
          (install-a-theme! icons "Tela-purple-dark")
          (record-tela-icons-installed! #:tag "2020-01-01")
          (assert-equal #:expect #f
            #:got (tela-icons-installed?)
            #:name "A tag the stamp does not name should be installed again")
          (assert-equal #:expect #f
            #:got (let ((empty (scratch-directory)))
                    (parameterize ((tela-icon-dir empty)
                                   (tela-icon-checkout-dir empty))
                      (tela-icons-installed?)))
            #:name "A machine with no theme and no stamp should install"))))))

(define (spec)
  (veritas-run icons-suite))
