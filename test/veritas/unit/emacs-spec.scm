;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux emacs).
;;
;; The editor is built by one shell script, and the script is the whole recipe:
;; the source it fetches, the flags it configures with, the install prefix, and
;; the five things it can be asked to do.  These cases read the rendered script
;; back and hold it to that, because a build recipe that is wrong is discovered
;; forty minutes into a compiler run rather than at a test.

;;; Code:

(define-module (veritas unit emacs-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux emacs)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (clean-line script)
  "Return the line of @var{script} that names what the clean verb removes.

The package list appears twice - the dependency step installs it and the clean
step takes it back - so `git', in both, says nothing about which one a caller
filtered."
  (let ((start (string-contains script "for package in")))
    (and start
      (let ((end (string-contains script "\n" start)))
        (substring script start (or end (string-length script)))))))

(define (script-parses? contents)
  "Return @code{#t} when @var{contents} parses as the shell that will run it.

The script is bash and not sh - it uses arrays for the configure line - so it is
checked with the shell its shebang names."
  (let ((path (format #f "/tmp/heks-emacs-spec-~a.sh" (getpid))))
    (call-with-output-file path (lambda (port) (display contents port)))
    (let ((status (status:exit-val (system* "bash" "-n" path))))
      (delete-file path)
      (zero? status))))

(define (recipe-cases)
  "Return the cases for the build recipe itself."
  (let ((script (emacs-build-script)))
    (list
     (assert-true (script-parses? script)
       #:name "The recipe parses as the shell that runs it")
     (assert-true (contains? script (emacs-source-url))
       #:name "It fetches Emacs from the repository it names")
     (assert-true (contains? (emacs-source-url) "emacs-mirror/emacs")
       #:name "Which is the mirror on GitHub, the one that answers")
     (assert-true (contains? script "git clone --depth 1")
       #:name "Shallow, because a week of history is not what a build needs")
     (assert-true (contains? script "--prefix=\"$prefix\"")
       #:name "It installs into the prefix the tree names")
     (assert-true (contains? script (format #f "prefix=\"~a\"" (emacs-prefix)))
       #:name "Which is written down as /usr/local")
     (assert-equal #:expect "/usr/local"
       #:got (emacs-prefix)
       #:name "Which is /usr/local, where it wins over the distribution's")
     (assert-true (contains? script "--with-native-compilation=aot")
       #:name "Native compilation ahead of time")
     (assert-true (contains? script "--with-tree-sitter")
       #:name "Tree-sitter, for structural editing")
     (assert-true (contains? script "--with-pgtk")
       #:name "The pure GTK build, so the session needs no Xwayland")
     (assert-true (contains? script "./autogen.sh")
       #:name "And a fresh clone generates its configure script first")
     ;; The five verbs are the whole interface: a person's `maak install-emacs'
     ;; and the images' build call the same file with one of them.
     (assert-true (and (contains? script "    build)")
                    (contains? script "    rebuild)")
                    (contains? script "    reinstall)")
                    (contains? script "    uninstall)")
                    (contains? script "    clean)")
                    (contains? script "    status)"))
       #:name "Build, rebuild, reinstall, uninstall, clean and status are all there")
     (assert-true (contains? script "sudo=\"\"")
       #:name "It escalates only where it is not already root")
     (assert-true (contains? script "make -C \"$src\" uninstall")
       #:name "And the rollback is make uninstall, not a rm of /usr/local"))))

(define (dependency-cases)
  "Return the cases for the packages the build asks its manager for."
  (let ((script (emacs-build-script)))
    (list
     (assert-true (contains? script "xbps-install")
       #:name "On Void it asks xbps")
     (assert-true (contains? script "apt-get install")
       #:name "On Debian it asks apt")
     (assert-true (contains? script "libgccjit-devel")
       #:name "Void's name for the compiler native compilation needs")
     (assert-true (contains? script "libgccjit-14-dev")
       #:name "And Debian trixie's, which is gcc 14's")
     (assert-true (contains? script "gtk+3-devel")
       #:name "The toolkit the pgtk build links against")
     (assert-true (contains? script "libgtk-3-dev")
       #:name "Spelled Debian's way there")
     ;; The clean branch removes the names the build installed and nothing else:
     ;; a -devel package is headers around a library of its own, so the runtime
     ;; side of libgccjit survives a medium that has no compiler.
     ;;
     ;; One name at a time, because a package manager answers a transaction as a
     ;; whole: gnutls-devel is what cups-devel depends on and dbus-devel is what
     ;; libglib-devel depends on, so one refusal in a single call aborted the
     ;; transaction and the medium kept every header the clean was meant to take.
     (assert-true (contains? script "for package in base-devel gcc")
       #:name "The clean verb asks for one package at a time")
     (assert-true (contains? script "xbps-remove -y \"$package\"")
       #:name "So one refusal is one package staying, not the whole clean")
     (assert-true (contains? script "apt-get remove -y \"$package\"")
       #:name "Which is Debian's word for the same thing")
     ;; An image declares tools of its own, and the recipe runs on that image: the
     ;; phase after the editor clones the checkouts with `git', so a clean that
     ;; took git left `git: command not found' in the middle of the build.
     (assert-true (not (contains? (clean-line (emacs-build-script #:keep '("git")))
                                  " git"))
       #:name "A package the caller keeps is left out of the clean")
     (assert-true (contains? (clean-line (emacs-build-script #:keep '("git")))
                             "pkg-config libgccjit-devel")
       #:name "And every other name in the list is still there")
     (assert-true (contains? (clean-line script) " git")
       #:name "A caller that keeps nothing gets the whole list")
     (assert-true (contains? script "--with-mailutils")
       #:name "Mailutils is asked for only where movemail exists")
     (assert-true (contains? script "command -v movemail")
       #:name "Because Void packages no Mailutils, and configure stops on it")
     ;; A render for one target names that target's manager and no other: the
     ;; Debian medium carries a script, and a medium whose build instructions
     ;; include xbps-install is a medium that asks for a command it does not have.
     (assert-true (not (contains? (emacs-build-script #:target 'debian) "xbps"))
       #:name "A Debian render names no Void command")
     (assert-true (not (contains? (emacs-build-script #:target 'void) "apt-get"))
       #:name "And a Void render names no Debian one")
     (assert-true (contains? (emacs-build-script #:target 'void) "xbps-install -Sy")
       #:name "Each render is the recipe in that manager's words")
     ;; An image that rebuilds the medium has not changed Emacs: the tree is kept
     ;; by the caller, `git reset --hard' to the same commit leaves every object
     ;; in place, and the incremental `make' that follows is seconds where the
     ;; cold build is the hour.  The tree is the caller's, so the clean - whose
     ;; job is to keep a compiler out of the *medium* - must not delete what it
     ;; does not own.
     (assert-true (contains? script "mountpoint -q \"$src\"")
       #:name "The clean leaves a build tree the caller keeps")
     (assert-true (contains? script "the build tree is kept")
       #:name "And says so rather than keeping a compiler tree quietly"))))

(define (image-cases)
  "Return the cases for the recipe as the images carry it.

The images build in a throwaway directory and clean up after themselves; a
person's copy builds in their home and stays.  That is the one difference, and it
is the `keep-source?' of the renderer."
  (let ((thrown (emacs-build-script #:keep-source? #f))
        (kept (emacs-build-script #:keep-source? #t)))
    (list (assert-true (contains? thrown "/var/tmp/")
            #:name "A medium builds in a directory it can throw away")
          (assert-true (contains? kept (emacs-build-dir))
            #:name "A person's build stays where a rebuild finds it")
          (assert-true (contains? thrown (emacs-build-script-filename))
            #:name "And the script names itself, so the medium's phase reads"))))

(define (spec)
  (veritas-run
    (suite "GNU Emacs from master"
      (test "The Recipe Is The Editor" (recipe-cases))
      (test "The Dependencies Are The Distribution's Words" (dependency-cases))
      (test "The Images Build In A Throwaway Directory" (image-cases)))))

;;; emacs-spec.scm ends here
