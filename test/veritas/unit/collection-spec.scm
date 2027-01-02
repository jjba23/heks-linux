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
  #:use-module (heks-linux versions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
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
      ;; This is the drift the module exists to prevent: `maak deb-build'
      ;; refuses on a disagreement, and the refusal is a sentence rather than a
      ;; package that installs 0.52 on Debian and 0.53 on Void.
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
      ;; A path is data, and data does not reach a shell.  apt-get reads a bare
      ;; relative path as a package name, so the file it is handed is absolute -
      ;; and xbps-install does not take a file at all: it takes a name from a
      ;; repository, so the archives are indexed where they are and named one by
      ;; one.
      (assert-equal #:expect '("sudo" "apt-get" "install" "--yes"
                               "/repo/dist/deb/a.deb")
        #:got (collection-install-argv 'apt '("/repo/dist/deb/a.deb"))
        #:name "Debian's installer takes the files as absolute arguments")
      (assert-equal #:expect (format #f "~a/dist/deb/a.deb" (getcwd))
        #:got (last (collection-install-argv 'apt '("dist/deb/a.deb")))
        #:name "and a relative path is made absolute before apt reads it")
      (assert-equal #:expect '("xbps-rindex" "-a" "-f"
                               "/repo/dist/xbps/balkr-1.2.1_1.x86_64.xbps")
        #:got (collection-index-argv '("/repo/dist/xbps/balkr-1.2.1_1.x86_64.xbps"))
        #:name "Void's archives are indexed into a repository of their own")
      (assert-equal #:expect '("sudo" "xbps-install" "--yes"
                               "--repository=/repo/dist/xbps"
                               "balkr" "guile-config")
        #:got (collection-install-argv
               'xbps '("/repo/dist/xbps/balkr-1.2.1_1.x86_64.xbps"
                       "/repo/dist/xbps/guile-config-0.5.1_1.x86_64.xbps"))
        #:name "And installed from it by name, not by path")
      (assert-error (lambda () (collection-install-argv 'dnf '("a.pkg")))
        #:name "A manager this tree does not package for is refused")
      (for-each (lambda (case)
                  (assert-equal #:expect (car case)
                    #:got (collection-xbps-package-name (cdr case))
                    #:name (string-append "The name of " (cdr case)
                                          " is its package")))
                '(("iter-vitae" . "/repo/dist/xbps/iter-vitae-2.1.4_1.x86_64.xbps")
                  ("guile-openapi-generator"
                   . "/repo/dist/xbps/guile-openapi-generator-0.1.23_1.x86_64.xbps")
                  ("vindauga" . "/repo/dist/xbps/vindauga-0.4.2_1.x86_64.xbps"))))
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
    (test "A Desktop Program With No Build Is Named"
      ;; A build can leave a program out - loka needs a gtk4-layer-shell Debian 13
      ;; does not carry yet - and an installer that installs the files that are
      ;; there silently reports success on a machine whose bar never starts.
      (let ((files '("dist/deb/maak_1.6.1-1_amd64.deb"
                     "dist/deb/balkr_0.8.4-1_amd64.deb")))
        (assert-true (if (member "loka" (collection-missing-for-desktop files))
                       #t
                       #f)
          #:name "A desktop program with no .deb of its own is missing")
        (assert-equal #:expect #f
          #:got (if (member "balkr" (collection-missing-for-desktop files)) #t #f)
          #:name "and the one that was built is not")
        (assert-equal #:expect #f
          #:got (if (member "maak" (collection-missing-for-desktop files)) #t #f)
          #:name "and the runner is never one of them")
        (assert-equal #:expect (length collection-desktop-names)
          #:got (length (collection-missing-for-desktop '()))
          #:name "An empty build is every desktop program missing")))
    (test "A Program That Cannot Be Installed Says What To Run"
      ;; One line per program, because the alternative is a bar that is not there
      ;; and no sentence about why.
      (let ((report (with-output-to-string
                      (lambda ()
                        (report-missing-for-desktop '("loka" "skyla")
                                                    "dist/deb" "maak deb-build")))))
        (assert-true (contains? report "loka")
          #:name "The program that cannot be installed is named")
        (assert-true (contains? report "skyla")
          #:name "and so is every other one")
        (assert-true (contains? report "dist/deb")
          #:name "beside the directory it has no build in")
        (assert-true (contains? report "maak deb-build")
          #:name "and the task that fills it")))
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
                                           '(xbps apt))
                                 #t
                                 #f)
                    #:name (string-append (car entry)
                                          " names only managers this tree has")))
                collection-library-managers))
    (test "Only The Files The Manager Installs Are Listed"
      (let* ((directory (format #f "/tmp/heks-collection-spec-~a" (getpid)))
             (deb (format #f "~a/balkr_0.8.4-1_amd64.deb" directory))
             (xbps (format #f "~a/balkr-0.8.4_1.x86_64.xbps" directory)))
        (catch 'system-error (lambda () (mkdir directory)) (lambda (key . args) #f))
        (call-with-output-file deb (lambda (port) (display "" port)))
        (call-with-output-file xbps (lambda (port) (display "" port)))
        (call-with-output-file (format #f "~a/README" directory)
                               (lambda (port) (display "" port)))
        (assert-equal #:expect (list deb)
          #:got (collection-built-files 'apt #:directory directory)
          #:name "A .deb is a package and a note beside it is not")
        (assert-equal #:expect (list xbps)
          #:got (collection-built-files 'xbps #:directory directory)
          #:name "An .xbps is a package to Void and the .deb beside it is not")))))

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
      ;; A control file that names a package this batch builds cannot be
      ;; satisfied before the batch runs, so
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
          #:name "and still builds the binary package")))

    (test "One Failure Does Not Stop The Batch"
      ;; On Debian 13 loka's build stops on a gtk4-layer-shell the release does
      ;; not carry yet, and the ten packages after it - maak, skyla and vindauga
      ;; among them - are not the reason for it.  Every package is attempted, and
      ;; the summary names each failure with the first line of its error.  None of
      ;; the three here is a desktop program: one that is is the next test.
      (let* ((attempted '())
             (report
              (with-output-to-string
                (lambda ()
                  (build-each
                   (list (cons "maak"
                               (lambda ()
                                 (set! attempted (cons "maak" attempted))
                                 (error "dpkg-buildpackage exited non-zero")))
                         (cons "guile-json"
                               (lambda ()
                                 (set! attempted (cons "guile-json" attempted))))
                         (cons "guile-lib"
                               (lambda ()
                                 (set! attempted (cons "guile-lib" attempted))
                                 (error "curl exited non-zero")))))))))
        (assert-equal #:expect '("maak" "guile-json" "guile-lib")
          #:got (reverse attempted)
          #:name "Every package is attempted, in the batch's order")
        (assert-true (contains? report "built 1 of 3 packages")
          #:name "The summary says how many were built")
        (assert-true (contains? report "maak: dpkg-buildpackage exited non-zero")
          #:name "and names a failure with the first line of its error")
        (assert-true (contains? report "guile-lib: curl exited non-zero")
          #:name "including the one after a failure")))

    (test "A Desktop Program That Did Not Build Fails The Batch"
      ;; A summary alone is not enough: the task either built the desktop or it
      ;; did not, and a machine installed from a batch that lost its bar is the
      ;; failure this one exists to make visible.
      (let ((report (with-output-to-string
                      (lambda ()
                        (catch #t
                               (lambda ()
                                 (build-each
                                  (list (cons "skyla"
                                              (lambda ()
                                                (error "gir1.2-gtk-4.0 is missing"))))))
                               (lambda (key . args) (display "stopped")))))))
        (assert-true
          (contains? report "skyla: gir1.2-gtk-4.0 is missing")
          #:name "The summary is printed before the batch stops")
        (assert-true (contains? report "stopped")
          #:name "and a desktop program's failure stops it"))
      (assert-error (lambda ()
                      (build-each
                       (list (cons "loka" (lambda () (error "boom"))))))
        #:name "Which is the error the task exits non-zero with")
      (let ((report (with-output-to-string
                      (lambda ()
                        (catch #t
                               (lambda ()
                                 (build-each
                                  (list (cons "maak"
                                              (lambda () (error "curl exited non-zero")))))
                                 (display "returned"))
                               (lambda (key . args) (display "stopped")))))))
        (assert-true (contains? report "returned")
          #:name "A package the desktop does not name is only reported")))))

(define (floor-cases)
  (suite "The Version Floors The Recipes Ask For"
    (test "A Versioned Build Dependency Is Read With Its Version"
      ;; `debhelper-compat (= 13)' and `libgtk4-layer-shell-dev (>= 1.2)' are two
      ;; versions in one list of names, and the difference is what the batch has
      ;; to check before it builds rather than at the linker.
      (let ((requirements (debian-build-requirements "loka")))
        (assert-equal #:expect "1.2"
          #:got (assoc-ref requirements "libgtk4-layer-shell-dev")
          #:name "The floor loka states is read from its control file")
        (assert-equal #:expect "13"
          #:got (assoc-ref requirements "debhelper-compat")
          #:name "An exact version is read as the version it states")
        (assert-equal #:expect #f
          #:got (assoc-ref requirements "cargo")
          #:name "And an entry with no version is kept as one with none")))
    (test "The Floors Are The Libraries, Not The Package Names"
      ;; pkg-config knows gtk4-layer-shell-0; dpkg knows libgtk4-layer-shell-dev.
      ;; A constraint is a constraint on the library the linker resolves.
      (assert-equal #:expect '(("gtk4-layer-shell-0" "1.2" "maak install-layer-shell"))
        #:got (debian-library-floors)
        #:name "The batch's one versioned library is named the way pkg-config names it"))
    (test "A Version Is Compared Part By Part"
      (assert-true (version-at-least? "1.2" "1.2")
        #:name "The same version is enough")
      (assert-true (version-at-least? "1.10" "1.2")
        #:name "Ten is more than two, which a string comparison gets wrong")
      (assert-true (version-at-least? "1.0.4-2" "1.0.4")
        #:name "And the Debian revision is not part of the upstream version")
      (assert-true (not (version-at-least? "1.0.4" "1.2"))
        #:name "What trixie carries is not what loka links against")
      (assert-true (not (version-at-least? "0.9" "1"))
        #:name "And a part that is missing is not a part that is equal"))))

;;; ====== The version catalog and the recipes ======

(define sample-template
  (string-append "pkgname=demo\n"
                 "version=0.1.0\n"
                 "revision=1\n"
                 "distfiles=\"${homepage}/archive/v${version}.tar.gz\"\n"
                 "checksum=0000\n"))

(define (sha256-of path)
  "Return the SHA-256 @command{sha256sum} gives for @var{path}."
  (let* ((port (open-pipe* OPEN_READ "sha256sum" path))
         (line (read-line port)))
    (close-pipe port)
    (car (string-split line #\space))))

(define (write-text path text)
  "Write @var{text} to @var{path}, and return @var{path}."
  (call-with-output-file path (lambda (port) (display text port)))
  path)

(define (scratch-tree)
  "Make a tree with one package in it, and return its root.

The archive the recipe names is a file this made, so the bump measures the
digest of something real without reaching the network."
  (let* ((root (format #f "/tmp/heks-bump-~a" (getpid)))
         (void (format #f "~a/packaging/void/demo" root))
         (debian (format #f "~a/packaging/debian/demo/debian" root))
         (archives (format #f "~a/archives" root)))
    (for-each (lambda (path) (system* "mkdir" "-p" path))
              (list void debian archives))
    ;; The archive of the release being bumped to, and the one the recipe
    ;; already names: the first is what the bump measures.
    (for-each (lambda (version)
                (call-with-output-file (format #f "~a/demo-~a.tar.gz" archives version)
                                       (lambda (port)
                                         (display (format #f "demo ~a\n" version) port))))
              '("0.1.0" "0.2.0"))
    (write-text (format #f "~a/template" void)
                (string-append "pkgname=demo\n"
                               "version=0.1.0\n"
                               "revision=1\n"
                               "homepage=\"https://example.invalid/demo\"\n"
                               (format #f "distfiles=\"file://~a/demo-${version}.tar.gz\"\n"
                                       archives)
                               "maintainer=\"A Maintainer <a@example.invalid>\"\n"
                               (format #f "checksum=~a\n"
                                       (sha256-of (format #f "~a/demo-0.1.0.tar.gz"
                                                          archives)))))
    (write-text (format #f "~a/control" debian)
                (string-append "Source: demo\n"
                               "Package: demo\n"
                               "Architecture: any\n"))
    (write-text (format #f "~a/changelog" debian)
                (string-append "demo (0.1.0-1) unstable; urgency=medium\n\n"
                               "  * The first release.\n\n"
                               " -- A Maintainer <a@example.invalid>"
                               "  Mon, 01 Jan 2027 00:00:00 +0000\n"))
    (write-text (format #f "~a/catalog.scm" root)
                (string-append ";; a catalog\n"
                               "(('(\"demo\" . \"0.1.0\")\n"
                               "  (\"other\" . \"2.0\")))\n"))
    (cons root archives)))

(define (drift-lines name template-version changelog-version)
  "Return the drift lines the catalog reports for a package in a scratch tree.

The package is the name and the two copies a build reads, and the catalog is the
real one: a name it does not know is drift, which is the case a tree that adds a
template without a catalog entry meets."
  (let* ((root (format #f "/tmp/heks-drift-~a-~a" (getpid) (random 1000000)))
         (void (format #f "~a/void/~a" root name))
         (debian (format #f "~a/debian/~a/debian" root name)))
    (for-each (lambda (path) (system* "mkdir" "-p" path)) (list void debian))
    (write-text (format #f "~a/template" void)
                (string-append "pkgname=" name "\n"
                               "version=" template-version "\n"
                               "distfiles=\"https://example.invalid/"
                               name "-${version}.tar.gz\"\n"
                               "checksum=00\n"))
    (write-text (format #f "~a/control" debian)
                (format #f "Source: ~a~%Package: ~a~%" name name))
    (write-text (format #f "~a/changelog" debian)
                (string-append (format #f "~a (~a-1) unstable; urgency=medium~%~%"
                                       name changelog-version)
                               "  * A release.\n\n"
                               " -- A Maintainer <a@example.invalid>"
                               "  Mon, 01 Jan 2027 00:00:00 +0000\n"))
    (parameterize ((collection-void-directory (format #f "~a/void" root))
                   (collection-debian-directory (format #f "~a/debian" root)))
      (collection-versions-drift))))

(define (with-scratch-tree thunk)
  "Call @var{thunk} with @var{root} and @var{archives}, on a tree of its own."
  (let* ((made (scratch-tree))
         (root (car made))
         (archives (cdr made))
         (void (format #f "~a/packaging/void" root))
         (debian (format #f "~a/packaging/debian" root)))
    (parameterize ((collection-void-directory void)
                   (collection-debian-directory debian)
                   (versions-file (format #f "~a/catalog.scm" root)))
      (thunk root archives))))

(define (catalog-cases)
  (suite "The Version Catalog And The Recipes"
    (test "This Tree's Recipes Agree With The Catalog"
      ;; The catalog is the one place a release is written down; the templates
      ;; and the changelogs are the copies a build reads.  A copy that has moved
      ;; is a machine that builds last month's release from today's tree.
      (assert-equal #:expect '()
        #:got (collection-versions-drift)
        #:name "No recipe disagrees with the catalog"))
    (test "A Template's Version And Checksum Are Two Lines The Bump Rewrites"
      (let ((bumped (template-with-field sample-template "version" "0.2.0")))
        (assert-true (contains? bumped "version=0.2.0")
          #:name "The version line carries the new release")
        (assert-true (not (contains? bumped "version=0.1.0"))
          #:name "and not the old one")
        (assert-true (contains? bumped "checksum=0000")
          #:name "and nothing else in the template moved"))
      (assert-true (contains? (template-with-field sample-template "checksum" "abc")
                              "checksum=abc")
        #:name "The checksum is the other line a bump rewrites")
      ;; `string-split' keeps the empty segment a trailing newline leaves, so
      ;; the join puts the newline back: a bump that appended one more of its
      ;; own left a blank line behind on every release.
      (assert-equal #:expect (string-append sample-template "")
        #:got (template-with-field sample-template "version" "0.1.0")
        #:name "A bump that writes the version the template already had is no change")
      (assert-equal #:expect #f
        #:got (template-with-field sample-template "pkgversion" "9")
        #:name "A field the template does not have is not invented")
      (assert-equal #:expect #f
        #:got (template-with-field sample-template "revisio" "9")
        #:name "and a name that is only the start of one does not match"))
    (test "The Bump Rewrites The Table's Line, Not An Example In The Prose"
      ;; The catalog's commentary shows an entry to explain what a bump looks
      ;; like, and that example is the same text as the line under it.  A
      ;; matcher that takes the first `("name" . "version")' it finds rewrote
      ;; the comment and left the table at the release it was moving away from.
      (let ((text (string-append
                   ";;; (\"demo\" . \"0.1.0\") becomes (\"demo\" . \"0.2.0\")\n"
                   "(define (version-catalog)\n"
                   "  '((\"demo\" . \"0.1.0\")\n"
                   "    (\"other\" . \"2.0\")))\n")))
        (let ((bumped (catalog-with-version text "demo" "0.2.0")))
          (assert-true (contains? bumped "'((\"demo\" . \"0.2.0\")")
            #:name "The table's entry is the line that moved")
          (assert-true (not (contains? bumped "'((\"demo\" . \"0.1.0\")"))
            #:name "and the old release is not left in the table")
          (assert-true (contains? bumped
                                  ";;; (\"demo\" . \"0.1.0\") becomes (\"demo\" . \"0.2.0\")")
            #:name "The example in the commentary is a sentence, not an entry"))))

    (test "A Bump Moves The Catalog, The Template, The Digest And The Changelog"
      (with-scratch-tree
        (lambda (root archives)
          (bump-collection-version! "demo" "0.2.0")
          (let ((template (contents (collection-template-path "demo")))
                (changelog (contents (format #f "~a/demo/debian/changelog"
                                             (collection-debian-directory))))
                (catalog (contents (versions-file))))
            (assert-true (contains? template "version=0.2.0")
              #:name "The template names the new release")
            (assert-equal #:expect (sha256-of (format #f "~a/demo-0.2.0.tar.gz" archives))
              #:got (void-template-field "demo" "checksum")
              #:name "The checksum is the archive's, measured rather than guessed")
            (assert-true (contains? catalog "(\"demo\" . \"0.2.0\")")
              #:name "The catalog's line for it moved")
            (assert-true (not (contains? catalog "(\"demo\" . \"0.1.0\")"))
              #:name "and the old version is not left behind in it")
            (assert-true (contains? catalog "(\"other\" . \"2.0\")")
              #:name "Every other line of the catalog is untouched")
            (assert-true (contains? changelog
                                    "demo (0.2.0-1) unstable; urgency=medium")
              #:name "The changelog gets an entry for the new release")
            (assert-true (contains? changelog "demo (0.1.0-1) unstable; urgency=medium")
              #:name "and keeps the entry it had")
            (assert-true (contains? changelog
                                    " -- A Maintainer <a@example.invalid>  ")
              #:name "with the maintainer the template names")
            (assert-true (string-prefix? "demo (0.2.0-1)" changelog)
              #:name "The new entry is the changelog's first, as a reader expects")))))
    (test "A Copy That Moved Away From The Catalog Is Drift"
      ;; Each of the two copies a build reads gets its own sentence, because the
      ;; person reading it is about to find out which file to open.  The
      ;; version the copies agree on is the catalog's own, read here rather
      ;; than written down: a case that pinned last release's number failed
      ;; the day a package was bumped.
      (let* ((name "auga-lens")
             (current (cdr (version-entry name)))
             (other "0.0.1"))
        (assert-true (any (lambda (line)
                            (contains? line (format #f "template says ~a" other)))
                          (drift-lines name other current))
          #:name "A template that moved ahead of the catalog is named")
        (assert-true (any (lambda (line)
                            (contains? line (format #f "changelog says ~a-1" other)))
                          (drift-lines name current other))
          #:name "and so is a changelog the bump has not reached yet")
        (assert-true (any (lambda (line)
                            (contains? line "no entry in the catalog"))
                          (drift-lines "no-such-package" "1.0.0" "1.0.0"))
          #:name "and a package the catalog does not name at all is named too")
        (assert-equal #:expect '()
          #:got (drift-lines name current current)
          #:name "while a tree whose three copies agree reports nothing")))
    (test "A Bump Of Something With No Recipe Is Refused"
      ;; The digest of a download lives beside the URL in the module that
      ;; installs it.  Rewriting only the catalog would leave a version and a
      ;; digest naming two releases, so the bump stops instead.
      (assert-raises (lambda () (bump-collection-version! "unsloth-desktop" "9.9.9"))
        #:name "A release with no template under packaging/void is an error")
      (assert-raises (lambda () (bump-collection-version! "no-such-package" "9.9.9"))
        #:name "and so is a name the catalog has never heard of"))))

(define (spec)
  (veritas-run (package-cases) (compile-cases) (agreement-cases) (install-cases)
    (debian-cases) (floor-cases) (catalog-cases)))
