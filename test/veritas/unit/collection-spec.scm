;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux packages collection): the two packagings of the
;; collection's programs.
;;
;; The thing under test is not a renderer, it is an agreement.  The collection's
;; programs and Maak are programs of their own, and each is packaged twice - once
;; for Void, once for Debian - so the failure this suite is written against is the
;; two drifting apart: a version bumped in one and not the other, a checksum that
;; no longer names the archive, a package this tree builds for one distribution
;; and not the other.  None of that is visible in a diff of either file alone.
;;
;; What it cannot prove is that the recipes build: that takes a Void checkout and
;; a Debian toolchain, and ~maak xbps-build~ / ~maak deb-build~ are the tasks that
;; ask.  What it can prove is that each recipe names what it needs, so the build
;; fails at its first fetch rather than an hour into a compile.

;;; Code:

(define-module (veritas unit collection-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux packages collection)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contents path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path get-string-all))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (hex-digest? text)
  "Return @code{#t} when @var{text} is a sha256 digest as sha256sum writes it."
  (and (string? text)
    (= (string-length text) 64)
    (if (every (lambda (character)
                 (or (char-numeric? character)
                   (memv character '(#\a #\b #\c #\d #\e #\f))))
               (string->list text))
      #t
      #f)))

(define (package-cases)
  (suite "What This Tree Packages"
    (test "Every Program Is Declared Once, Sorted"
      (let ((names (collection-package-names)))
        (assert-true (> (length names) 0)
          #:name "The collection is read from packaging/void, not from a list")
        (assert-equal #:expect (length names)
          #:got (length (delete-duplicates names))
          #:name "A package declared twice is a package once")
        (assert-equal #:expect names
          #:got (sort names string<?)
          #:name "The order is the order a person reads")))
    (test "The Desktop's Programs Are Among Them"
      ;; The point of the whole module: these three are what a session needs and
      ;; none of them is a Nix package any more.
      (for-each (lambda (name)
                  (assert-true (if (member name (collection-package-names)) #t #f)
                    #:name (string-append name " is a package this tree builds")))
                collection-desktop-names))
    (test "Every Package Names The Three Things A Build Needs"
      (for-each (lambda (package)
                  (let ((name (collection-package-name package)))
                    (assert-true (if (and (string? (collection-package-version package))
                                       (not (string-null?
                                             (collection-package-version package))))
                                   #t
                                   #f)
                      #:name (string-append name " names a version"))
                    (assert-true (if (and (string? (collection-package-archive package))
                                       (string-prefix?
                                        "https://"
                                        (collection-package-archive package)))
                                   #t
                                   #f)
                      #:name (string-append name " names an https archive"))
                    (assert-true (hex-digest? (collection-package-checksum package))
                      #:name (string-append name " names a sha256 digest"))))
                (collection-packages)))
    (test "The Archive Is The Release The Package Says It Is"
      ;; A URL that does not carry the version is a build that fetches one
      ;; release, unpacks it into a directory named after another, and reports
      ;; success either way.
      (for-each (lambda (package)
                  (assert-true (contains? (collection-package-archive package)
                                          (collection-package-version package))
                    #:name (string-append (collection-package-name package)
                                          "'s archive names its version")))
                (collection-packages)))))

;; The Guile *libraries* a template can import from a package rather than from
;; Guile itself.  Guile is not among them: it is the interpreter, and the
;; template names it in `hostmakedepends' because `guild' is what compiles.
(define guile-module-packages
  '("guile-lib" "guile-json" "guile-fibers" "guile-dbi" "guile-gcrypt"
    "guile-config" "scriba" "kracht"))

(define (template-words text field)
  "Return the words a Void template's @var{field} assigns, or @code{'()}.

The value is one shell word per dependency, written inside double quotes.  A
field a template does not have answers @code{'()}, which is what a package built
with no dependencies at all looks like."
  (let ((prefix (string-append field "=")))
    (let ((line (find (lambda (candidate)
                        (string-prefix? prefix candidate))
                      (string-split text #\newline))))
      (if line
        ;; `string-trim' is the left edge only in this Guile, whatever srfi-13's
        ;; name suggests: `string-trim-both' is the one that takes the closing
        ;; quote off too.
        (string-split
         (string-trim-both (substring line (string-length prefix)) #\")
         #\space)
        '()))))

(define (compile-cases)
  (suite "A Build Has What It Compiles Against"
    (test "Every Module A Package Compiles Is Installed For The Build"
      ;; `guild compile' reads the module a file imports, so a library named only
      ;; in `depends' is a compiler that stops with `no code for module' after the
      ;; fetch and the extract - which is what `maak xbps-build' met the first
      ;; time scriba was built: (scriba json) needs guile-json, and scriba's
      ;; `depends' was where it was written.
      (for-each (lambda (package)
                  (let* ((text (contents (collection-template-path package)))
                         (depends (template-words text "depends"))
                         (makedepends (template-words text "makedepends")))
                    (when (contains? text "guild compile")
                      (for-each (lambda (library)
                                  ;; `any' answers #t or #f, which is what the
                                  ;; assertion wants: `member' answers a tail.
                                  (assert-true (any (lambda (dependency)
                                                      (string=? dependency library))
                                                    makedepends)
                                    #:name (string-append package
                                                          " builds against "
                                                          library)))
                                (filter (lambda (dependency)
                                          (member dependency
                                                  guile-module-packages))
                                        depends)))))
                (collection-package-names)))))

(define (agreement-cases)
  (suite "The Packagings Agree"
    (test "The Debian Packaging Names The Same Release As The Void One"
      ;; This is the drift the module exists to prevent: `maak deb-build' and
      ;; `maak rpm-build' refuse on a disagreement, and the refusal is a sentence
      ;; rather than a package that installs 0.52 on Debian and 0.53 on Void.
      (assert-equal #:expect '()
        #:got (collection-disagreements)
        #:name "No package disagrees about its version"))
    (test "Every Package Has A Debian Control File"
      (for-each (lambda (package)
                  (let ((name (collection-package-name package)))
                    (assert-true (collection-debian-package? name)
                      #:name (string-append name " is packaged for Debian"))
                    (assert-true (contains? (contents
                                             (format #f "~a/control"
                                                     (collection-debian-path name)))
                                            (format #f "Package: ~a" name))
                      #:name (string-append name "'s control file names it"))))
                (collection-packages)))
    (test "Every Package Has An RPM Spec"
      ;; An RPM machine builds from the spec the way a Debian one builds from the
      ;; control file, so a program packaged for one and not the other is a
      ;; desktop that cannot be installed on half the machines this tree targets.
      (for-each (lambda (package)
                  (let ((name (collection-package-name package)))
                    (assert-true (collection-opensuse-package? name)
                      #:name (string-append name " is packaged for openSUSE"))
                    (assert-true (contains? (contents
                                             (format #f "~a/~a.spec"
                                                     (collection-opensuse-path name)
                                                     name))
                                            (format #f "Name:           ~a" name))
                      #:name (string-append name "'s spec names it"))))
                (collection-packages)))
    (test "Every Package Builds The Way Its Language Is Built"
      ;; The recipe is what a Void build and a Debian build share: a Rust program
      ;; is a cargo one, a C program with a Meson build is a meson one, and a
      ;; recipe that says otherwise fails at its first command.
      (assert-true (contains? (contents "packaging/void/balkr/template")
                              "build_style=cargo")
        #:name "Bálkr is built with cargo")
      (assert-true (contains? (contents "packaging/void/lambdock/template")
                              "cargo")
        #:name "Lambdock is built with cargo")
      (assert-true (contains? (contents "packaging/void/maak/template")
                              "guild compile")
        #:name "Maak's modules are byte-compiled at build time"))))

(define (install-cases)
  (suite "Installing What Was Built"
    (test "The Installer Is An Argument Vector"
      ;; A path is data, and data does not reach a shell.
      (assert-equal #:expect '("sudo" "apt-get" "install" "--yes" "dist/deb/a.deb")
        #:got (collection-install-argv 'apt '("dist/deb/a.deb"))
        #:name "Debian's installer takes the files as arguments")
      (assert-equal #:expect '("sudo" "xbps-install" "--yes" "dist/xbps/a.xbps")
        #:got (collection-install-argv 'xbps '("dist/xbps/a.xbps"))
        #:name "And so does Void's")
      (assert-equal #:expect '("sudo" "zypper" "--no-gpg-checks" "install" "-y"
                               "dist/rpm/a.rpm")
        #:got (collection-install-argv 'zypper '("dist/rpm/a.rpm"))
        #:name "openSUSE's takes them too, unsigned because they were built here")
      (assert-error (lambda () (collection-install-argv 'dnf '("a.rpm")))
        #:name "A manager this tree does not package for is refused"))
    (test "The Runner Is Not Installed By The Runner"
      ;; `maak deb-build' builds Maak's package too, and a machine that already
      ;; runs it does not need a second copy from apt - the desktop's programs are
      ;; what a desktop is missing.
      (let ((files (collection-files-for-desktop
                    '("dist/deb/maak_1.6.1-1_amd64.deb"
                      "dist/deb/balkr_0.8.4-1_amd64.deb"
                      "dist/deb/lambdock_2.3.4-1_amd64.deb"
                      "dist/deb/kveld_0.3.6-1_amd64.deb"))))
        (assert-equal #:expect 3 #:got (length files)
          #:name "The desktop's programs are installed, the runner is left alone")
        (assert-true (not (eq? #f (member "dist/deb/balkr_0.8.4-1_amd64.deb" files)))
          #:name "The bar is one of them")
        (assert-true (eq? #f (member "dist/deb/maak_1.6.1-1_amd64.deb" files))
          #:name "And the runner is not")))
    (test "A Directory That Is Not There Is No Packages"
      (assert-equal #:expect '()
        #:got (collection-built-files 'apt #:directory "/nonexistent/heks")
        #:name "An unbuilt tree is a task that says so, not an error here"))
    (test "The Libraries A Machine Lacks Are Its Own To Install"
      ;; A Guile library is installed into the one directory Guile reads modules
      ;; from, so our copy beside the distribution's would be a file conflict
      ;; rather than a dependency.  What is installed is therefore what the
      ;; manager has no package of its own for.
      (assert-true (if (memq 'xbps (assoc-ref collection-library-managers
                                              "scriba"))
                     #t
                     #f)
        #:name "Void has no scriba, so xbps gets ours")
      (assert-true (not (memq 'apt (assoc-ref collection-library-managers
                                              "guile-lib")))
        #:name "Debian carries guile-lib, so apt does not get a second one")
      (let ((files (collection-files-for-desktop
                    '("dist/deb/scriba_1.1.8-1_amd64.deb"
                      "dist/deb/guile-lib_0.2.8.1-1_amd64.deb"
                      "dist/deb/balkr_0.12.1-1_amd64.deb")
                    #:manager 'apt)))
        (assert-equal #:expect 2 #:got (length files)
          #:name "The tool and the library Debian lacks are installed beside it")
        (assert-true (if (member "dist/deb/scriba_1.1.8-1_amd64.deb" files)
                       #t
                       #f)
          #:name "scriba is one of them")
        (assert-true (not (member "dist/deb/guile-lib_0.2.8.1-1_amd64.deb"
                                  files))
          #:name "And Debian's own guile-lib is left alone"))
      (for-each (lambda (entry)
                  (assert-true (if (member (car entry)
                                           (collection-package-names))
                                 #t
                                 #f)
                    #:name (string-append (car entry)
                                          " is a package this tree builds"))
                  (assert-true (if (lset<= eq? (cdr entry)
                                           '(xbps apt zypper))
                                 #t
                                 #f)
                    #:name (string-append (car entry)
                                          " names only managers this tree has")))
                collection-library-managers))
    (test "Only The Files The Manager Installs Are Listed"
      (let* ((directory (format #f "/tmp/heks-collection-spec-~a" (getpid)))
             (deb (format #f "~a/balkr_0.8.4-1_amd64.deb" directory))
             (rpm (format #f "~a/balkr-0.8.4-0.x86_64.rpm" directory)))
        (catch 'system-error (lambda () (mkdir directory)) (lambda (key . args) #f))
        (call-with-output-file deb (lambda (port) (display "" port)))
        (call-with-output-file rpm (lambda (port) (display "" port)))
        (call-with-output-file (format #f "~a/README" directory)
                               (lambda (port) (display "" port)))
        (assert-equal #:expect (list deb)
          #:got (collection-built-files 'apt #:directory directory)
          #:name "A .deb is a package and a note beside it is not")
        (assert-equal #:expect (list rpm)
          #:got (collection-built-files 'zypper #:directory directory)
          #:name "A .rpm is a package to zypper and the .deb beside it is not")))))

(define (rpm-cases)
  (suite "Building The RPMs"
    (test "A Spec's Build Dependencies Are Read, Not Guessed"
      ;; The batch answers for these before it downloads anything, so it reads the
      ;; field an RPM machine reads rather than a list of its own.
      (let ((requires (opensuse-build-requires "araneola")))
        (assert-true (if (member "guile-lib" requires) #t #f)
          #:name "araneola builds against guile-lib")
        (assert-true (if (member "scriba" requires) #t #f)
          #:name "and against scriba")
        (assert-equal #:expect #f
          #:got (if (member "bash" requires) #t #f)
          #:name "and a runtime Requires is not a build one"))
      (assert-equal #:expect '()
        #:got (opensuse-build-requires "no-such-package")
        #:name "A package with no spec requires nothing"))

    (test "The Batch Answers For Its Own Libraries"
      ;; The specs name the collection's libraries as BuildRequires because that
      ;; is what an OBS build needs; the batch that *builds* them cannot ask the
      ;; machine for a package it is about to produce, so those are dropped from
      ;; the question - and one that is neither the batch's nor the machine's is
      ;; named before a single archive is fetched.
      (assert-equal #:expect '("guile-lib" "scriba")
        #:got (missing-build-requires
               #:builds '("araneola")
               #:installed? (lambda (dependency)
                              (equal? dependency "pkgconfig(guile-3.0)")))
        #:name "A dependency neither the batch nor the machine has is missing")
      ;; A machine with nothing installed is the strongest form of the question:
      ;; what it answers must be the machine's own tools, never a library this
      ;; batch builds in the same run.
      (let ((missing (missing-build-requires
                      #:installed? (lambda (dependency) #f))))
        (assert-true (> (length missing) 0)
          #:name "A bare machine is missing its tools")
        (for-each (lambda (library)
                    (assert-equal #:expect #f
                      #:got (if (member library missing) #t #f)
                      #:name (format #f "~a is a package this batch builds"
                                     library)))
                  '("scriba" "guile-lib" "veritas" "guile-config"
                    "guile-fibers" "guile-gcrypt" "guile-dbi" "olive-css"))))

    (test "The Build Does Not Ask The Machine For The Batch's Own Libraries"
      ;; `rpmbuild' refuses to start on a BuildRequires the host has no package
      ;; for, and the batch's libraries are files that do not exist yet.  What
      ;; compiles them is the pinned shell the task runs in, which is the whole
      ;; reason the shell is there.
      (let ((argv (rpmbuild-argv "araneola" "/tmp/work")))
        (assert-true (if (member "--nodeps" argv) #t #f)
          #:name "rpmbuild is told not to check the host's package list")
        (assert-true (if (member "SPECS/araneola.spec" argv) #t #f)
          #:name "and still builds the spec it was handed")
        (assert-true (if (member "_topdir /tmp/work" argv) #t #f)
          #:name "in the tree the batch made for it")))

    (test "A Package That Compiles Against The Machine Builds With The Machine"
      ;; The pinned shell's Guile is a Guix build: its C library looks for
      ;; libraries in the store, so a configure that dlopens the machine's own
      ;; library through the interpreter fails with a library that is installed.
      ;; Such a package is built with the shell's directories taken out again.
      (assert-true (if (native-build? "guile-gcrypt") #t #f)
        #:name "guile-gcrypt's configure runs the interpreter against libgcrypt")
      (assert-equal #:expect #f
        #:got (if (native-build? "balkr") #t #f)
        #:name "A program that only links the shell's libraries is not")
      (assert-equal #:expect
        (string-append "/usr/local/bin:/usr/bin:/bin:/usr/local/sbin"
                       ":/usr/sbin:/sbin:/gnu/store/abc-profile/bin")
        #:got (machine-path #:path "/gnu/store/abc-profile/bin:/usr/bin:/bin")
        #:name "The machine's directories come first, once each")
      (assert-true (if (member "GUILE_LOAD_PATH" (native-environment-argv)) #t #f)
        #:name "and its Guile variables are unset"))))

(define (debian-cases)
  (suite "Building The Debian Packages"
    (test "A Control File's Build Dependencies Are Read"
      ;; The field is a comma-separated list that Debian wraps over several
      ;; indented lines, and an entry may carry a version, an alternative and an
      ;; architecture restriction - none of which is a package name.
      (let ((requires (debian-build-depends "araneola")))
        (assert-true (if (member "debhelper-compat" requires) #t #f)
          #:name "A versioned entry is read as its name")
        (assert-true (if (member "guile-3.0-dev" requires) #t #f)
          #:name "and a name with versions in it stays one name")
        (assert-true (if (member "guile-library" requires) #t #f)
          #:name "and the list continues on the indented lines")
        (assert-equal #:expect #f
          #:got (if (member "bash" requires) #t #f)
          #:name "and a runtime Depends is not a build one"))
      (assert-equal #:expect '()
        #:got (debian-build-depends "no-such-package")
        #:name "A package with no control file requires nothing"))

    (test "The Batch Answers For Its Own Libraries"
      ;; The same question the RPM batch asks: a control file that names a
      ;; package this batch builds cannot be satisfied before the batch runs, so
      ;; it is dropped - and everything else is left to dpkg to judge.
      (let ((dependencies (debian-build-dependencies)))
        (assert-true (> (length dependencies) 0)
          #:name "The batch has build dependencies to answer for")
        (for-each (lambda (library)
                    (assert-equal #:expect #f
                      #:got (if (member library dependencies) #t #f)
                      #:name (format #f "~a is a package this batch builds"
                                     library)))
                  '("scriba" "guile-config" "guile-fibers" "guile-gcrypt"
                    "guile-dbi" "kracht" "veritas" "guile-dokgen"
                    "guile-openapi-generator" "iter-vitae" "lenkesamler"
                    "mutastructura" "skapa" "olive-css"))
        (assert-true (if (member "debhelper-compat" dependencies) #t #f)
          #:name "...and a package Debian has for everyone is not the batch's")))

    (test "The Build Does Not Ask The Machine For The Batch's Own Libraries"
      (let ((argv (debian-build-argv)))
        (assert-true (if (member "-d" argv) #t #f)
          #:name "dpkg-buildpackage is told not to check the build dependencies")
        (assert-true (if (member "-b" argv) #t #f)
          #:name "and still builds the binary package")))))

(define (spec)
  (veritas-run (package-cases) (compile-cases) (agreement-cases) (install-cases)
    (rpm-cases) (debian-cases)))
