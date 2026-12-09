;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The collection's programs, as each distribution packages them.
;;
;; balkr, gagn, gna, heill, hittir, kveld, loka, skyla, Lambdock and the command line
;; tools - ggg, sift, veritas, skapa, araneola, iter-vitae, lenkesamler,
;; mutastructura, guile-dokgen, guile-openapi-generator, mimir - are programs of
;; their own, and none of them belongs on a Nix list: a desktop that needs a
;; store to draw its bar is a desktop that stops when the store does, and a tool
;; that needs a store to format a file is the same promise with a different
;; failure.  Each one is therefore a package the machine's own manager installs -
;; an xbps package on Void, a .deb on Debian, an .rpm on openSUSE - and this
;; repository is where those packagings live, under `packaging/':
;;
;; - `packaging/void/<name>/template' is the xbps-src recipe, copied from the
;;   program's own tree, which every one of them ships.  `maak xbps-build'
;;   builds them in a void-packages checkout;
;; - `packaging/debian/<name>/debian/' is the Debian packaging, in the same
;;   spirit.  `maak deb-build' fetches the release it names, drops this
;;   directory into it and runs `dpkg-buildpackage';
;; - `packaging/opensuse/<name>/<name>.spec' is the RPM spec, copied from the
;;   program's own tree where it has one.  `maak rpm-build' fetches the same
;;   release and runs `rpmbuild' on it.
;;
;; The Guile libraries the tools need are packaged here too, because Void
;; carries none of them and openSUSE carries only some: a tool whose runtime
;; library is missing is a package that installs and then cannot start.
;; `collection-library-managers' says which managers already have a library of
;; their own, so `install-collection' asks only the ones that do not - a second
;; copy of a library beside the distribution's is a file conflict, not a
;; dependency.
;;
;; The packagings must not disagree about which release a machine gets, and the
;; way they are kept in step is that they are not three declarations: the Void
;; template is the source of truth - `version', `homepage', `distfiles' and
;; `checksum' - and both `deb-build' and `rpm-build' read those same four fields
;; to fetch the same archive and check its digest before they build anything.
;; The Debian changelog and the spec's `Version:' name the version as well, and
;; `collection-disagreements' is what tells you when they have drifted apart.
;;
;; What is *not* here: the machines' own packages.  The session, the terminal,
;; the capture stack and the fonts come from the distribution's repositories -
;; see `(heks-linux packages xbps)', `(heks-linux packages apt)' and
;; `(heks-linux packages zypper)' - and the Nix list keeps the development
;; tooling, which is what Nix is good at and what nothing on the desktop
;; depends on.
;;
;;; Code:

(define-module (heks-linux packages collection)
  #:declarative? #t
  #:use-module (ice-9 exceptions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:use-module (heks-linux packages)
  #:use-module (heks-linux validation)
  #:export (collection-void-directory
            collection-debian-directory
            collection-opensuse-directory
            collection-package?
            collection-package-name
            collection-package-version
            collection-package-archive
            collection-package-checksum
            collection-packages
            collection-package-names
            collection-desktop-names
            collection-library-managers
            collection-library-names
            collection-build-library-names
            collection-template-path
            collection-debian-path
            collection-debian-package?
            collection-opensuse-path
            collection-opensuse-package?
            debian-changelog-version
            debian-upstream-version
            debian-build-depends
            debian-build-dependencies
            debian-build-argv
            check-debian-build-dependencies
            collection-debian-names
            opensuse-spec-version
            opensuse-build-requires
            collection-opensuse-names
            missing-build-requires
            rpmbuild-argv
            native-build?
            machine-path
            native-environment-argv
            collection-disagreements
            collection-manager
            collection-install-argv
            collection-built-files
            collection-files-for-desktop
            install-collection
            collection-missing-for-desktop
            report-missing-for-desktop
            debian-build-requirements
            debian-library-floors
            version-parts
            version-at-least?
            check-debian-library-floors
            build-each
            build-debs
            build-rpms))

;; ===========================================
;; Where the packagings live
;; ===========================================

(define collection-void-directory
  "packaging/void")

(define collection-debian-directory
  "packaging/debian")

(define collection-opensuse-directory
  "packaging/opensuse")

;; The programs a desktop needs, which is what `install-collection' installs.  It
;; is not every package this repository builds: Maak is the task runner, and a
;; machine that has it from a Guix profile or a Nix profile is not missing
;; anything by leaving the packaged one alone.
;;
;; The command line tools are here for the same reason the bar is: they are this
;; collection's programs, and a machine that had to install a whole store before
;; it could run `sift' or `veritas' would be a machine whose tools stop when the
;; store does.  The libraries they need are not listed - a dependency arrives
;; through the package's own `depends', not through a list of things to ask for.
(define collection-desktop-names
  '("araneola" "balkr" "gagn" "ggg" "gna" "guile-dokgen"
    "guile-openapi-generator" "heill" "hittir" "iter-vitae" "kveld"
    "lambdock" "lenkesamler" "loka" "mimir" "mutastructura" "sift"
    "skapa" "skyla" "veritas" "vindauga"))

;; The libraries this repository packages that a distribution may already carry,
;; and the managers that do not.  A Guile library is installed into the one
;; directory Guile reads modules from, so our copy beside the distribution's is a
;; file conflict rather than a dependency: `install-collection' asks for the
;; library from the manager whose own repositories have no package of that name,
;; and lets the others resolve it from theirs.  The value is the list of managers
;; that need it - read it as "this machine has no package for it", not as a
;; preference.
(define collection-library-managers
  '(("guile-config" xbps apt zypper)
    ("guile-dbi" xbps apt)
    ("guile-fibers" xbps)
    ("guile-gcrypt" xbps)
    ("guile-lib" xbps zypper)
    ("kracht" xbps apt zypper)
    ("scriba" xbps apt zypper)))

;; The libraries packaged here for a build rather than for a machine.  No program
;; in the collection reads them at run time, so `install-collection' does not
;; install them and `collection-library-managers' does not name them: they are
;; here because a package's own gate imports them - `iter-vitae''s unit suite
;; reads (olive-css tree-shaking) to check that the stylesheets it ships are the
;; classes its sources use - and the batch that builds a control file naming one
;; needs a package to build.
(define collection-build-library-names
  '("olive-css"))

;; ===========================================
;; Reading a Void template
;; ===========================================

(define (template-assignment line)
  "Return the @code{(NAME . VALUE)} a template @var{line} assigns, or @code{#f}.

A template is shell, so a value may be quoted either way or not at all, and it
may name another field: @code{distfiles=\"${homepage}/archive/v${version}.tar.gz\"}.
The name is read as an identifier; a comment, a function or a blank line is not
an assignment and answers @code{#f}."
  (let ((match (regexp-exec (make-regexp "^([A-Za-z_][A-Za-z0-9_]*)=(.*)$")
                            line)))
    (and match
      (cons (match:substring match 1) (unquote-shell (match:substring match 2))))))

(define (unquote-shell value)
  "Return @var{value} without one layer of matching shell quotes."
  (let ((length (string-length value)))
    (if (and (> length 1)
          (or (and (char=? #\" (string-ref value 0))
                (char=? #\" (string-ref value (- length 1))))
            (and (char=? #\' (string-ref value 0))
              (char=? #\' (string-ref value (- length 1))))))
      (substring value 1 (- length 1))
      value)))

(define (template-fields text)
  "Return the assignments of a Void template @var{text} as an alist."
  (filter-map template-assignment (string-split text #\newline)))

(define (expand-template-vars text fields)
  "Return @var{text} with every @code{${NAME}} replaced by its value in @var{fields}.

Two passes, because a field may name another: @code{wrksrc=\"${pkgname}\"} is one
level deep and @code{distfiles} may name @code{homepage}, which names nothing.
An unknown name is left as it was written, so a template that uses a variable
this reader does not know is visible rather than silently empty."
  (let loop
    ((text text)
     (pass 0))
    (if (= pass 2)
      text
      (loop (fold (lambda (field accumulated)
                    (string-replace-all accumulated
                                        (format #f "${~a}" (car field))
                                        (cdr field)))
                  text
                  fields)
            (+ pass 1)))))

(define (string-replace-all text needle replacement)
  "Return @var{text} with every @var{needle} replaced by @var{replacement}.

It walks the string rather than building a regular expression, because the needle
is a template variable and a template variable is a literal: a name this reader
did not invent has no business being read as a pattern."
  (if (or (string-null? needle) (string-null? text))
    text
    (let loop
      ((start 0)
       (pieces '()))
      (let ((at (string-contains text needle start)))
        (cond
          [(not at)
           (string-concatenate (reverse (cons (substring text start) pieces)))]
          [else
            (loop (+ at (string-length needle))
                  (cons replacement
                        (cons (substring text start at) pieces)))])))))

(define-record-type <collection-package>
  (%make-collection-package name version archive checksum)
  collection-package?
  (name collection-package-name)
  (version collection-package-version)
  (archive collection-package-archive)
  (checksum collection-package-checksum))

(define (collection-template-path name)
  "Return the path of @var{name}'s Void template in this checkout."
  (format #f "~a/~a/template" collection-void-directory name))

(define (template-paths)
  "Return every template under `packaging/void', sorted by package name."
  (if (file-exists? collection-void-directory)
    (sort (filter-map (lambda (name)
                        (let ((path (collection-template-path name)))
                          (and (file-exists? path) path)))
                      (scandir collection-void-directory
                               (lambda (name)
                                 (not (member name '("." ".."))))))
          string<?)
    '()))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path get-string-all))

(define* (collection-package-source template-path)
  "Return the package the Void template at @var{template-path} declares.

The four fields this needs are the template's own: @code{pkgname} names it,
@code{version} is the release, and @code{distfiles} and @code{checksum} are where
that release is fetched from and what its digest is - with the variables the
template uses expanded, so a caller gets a URL it can hand to curl rather than a
line of shell to evaluate."
  (let* ((fields (template-fields (slurp template-path)))
         (field (lambda (name)
                  (let ((entry (assoc name fields)))
                    (and entry
                      (expand-template-vars (cdr entry) fields))))))
    (%make-collection-package (or (field "pkgname")
                                (error "collection-package-source: no pkgname:"
                                       template-path))
                              (or (field "version")
                                (error "collection-package-source: no version:"
                                       template-path))
                              (or (field "distfiles")
                                (error "collection-package-source: no distfiles:"
                                       template-path))
                              (field "checksum"))))

(define (collection-packages)
  "Return every package this repository builds, sorted by name.

Read from `packaging/void' at call time, so a template added there is a package
this tree builds without a second list to update."
  (sort (map collection-package-source (template-paths))
        (lambda (a b)
          (string<? (collection-package-name a)
                    (collection-package-name b)))))

(define (collection-package-names)
  "Return the names of every package this repository builds."
  (map collection-package-name (collection-packages)))

;; ===========================================
;; Reading the Debian packaging
;; ===========================================

(define (collection-debian-path name)
  "Return the path of @var{name}'s Debian packaging in this checkout."
  (format #f "~a/~a/debian" collection-debian-directory name))

(define (collection-debian-package? name)
  "Return @code{#t} when @var{name} has a Debian packaging here."
  (file-exists? (format #f "~a/control" (collection-debian-path name))))

(define (debian-changelog-version name)
  "Return the Debian version @var{name} is packaged at, e.g. @code{0.53.1-1}."
  (let* ((path (format #f "~a/changelog" (collection-debian-path name)))
         (first (if (file-exists? path)
                  (car (string-split (slurp path) #\newline))
                  ""))
         (match (regexp-exec (make-regexp "^[^ ]+ \\(([^)]+)\\)") first)))
    (and match (match:substring match 1))))

(define (debian-upstream-version version)
  "Return @var{version} without the Debian revision: @code{0.53.1-1} is @code{0.53.1}."
  (let ((dash (string-rindex version #\-)))
    (if dash (substring version 0 dash) version)))

(define (debian-control-fields path)
  "Return the fields of the Debian @file{control} at @var{path}, as an alist.

A control file is RFC-822: @code{Name: value} one per line, and a value that is
too long for a line continues on the following lines, each beginning with a space
or a tab.  @code{Build-Depends} is written that way in every control file here,
so joining them back is what makes the field readable at all."
  (if (file-exists? path)
    (let loop ((lines (string-split (slurp path) #\newline))
               (fields '())
               (name #f)
               (value ""))
      (define (flushed)
        (if name (acons name (string-trim value) fields) fields))
      (cond
        [(null? lines) (reverse (flushed))]
        [(string-null? (car lines)) (loop (cdr lines) (flushed) #f "")]
        [(memv (string-ref (car lines) 0) '(#\space #\tab))
         (loop (cdr lines) fields name
               (string-append value " " (string-trim (car lines))))]
        [else
          (let ((match (regexp-exec (make-regexp "^([A-Za-z][A-Za-z0-9-]*):(.*)$")
                                    (car lines))))
            (loop (cdr lines)
                  (flushed)
                  (and match (match:substring match 1))
                  (if match (match:substring match 2) "")))]))
    '()))

(define (debian-dependency-name entry)
  "Return the package @var{entry} of a Debian dependency names, or @code{#f}.

An entry is a name, optionally with a version in parentheses - @code{debhelper-compat
(= 13)} - a list of alternatives separated by @code{|}, and an architecture
restriction in brackets.  What this tree asks is which package is meant, so the
first alternative's name is the answer."
  (let ((words (delete "" (string-split (string-trim (car (string-split entry #\|)))
                                        #\space))))
    (and (pair? words) (car words))))

(define (debian-build-depends name)
  "Return the packages @var{name}'s Debian control names as Build-Depends."
  (let ((value (assoc-ref (debian-control-fields
                           (format #f "~a/control" (collection-debian-path name)))
                          "Build-Depends")))
    (if value
      (filter-map debian-dependency-name (string-split value #\,))
      '())))

(define (debian-build-requirements name)
  "Return each of @var{name}'s build dependencies as @code{(PACKAGE . VERSION)}.

VERSION is the version the control file states, or @code{#f} when it states none.
An entry is @code{debhelper-compat (= 13)} or @code{libgtk4-layer-shell-dev (>= 1.2)};
the first alternative's package is the one this reads, as
@code{debian-dependency-name} reads it."
  (let ((value (assoc-ref (debian-control-fields
                           (format #f "~a/control" (collection-debian-path name)))
                          "Build-Depends")))
    (if value
      (filter-map (lambda (entry)
                    (let* ((words (delete ""
                                    (string-split
                                     (string-trim (car (string-split entry #\|)))
                                     #\space)))
                           (package (and (pair? words) (car words))))
                      (and package
                        (cons package
                              (and (>= (length words) 3)
                                (string-prefix? "(" (cadr words))
                                (string-trim-right (caddr words) #\)))))))
                  (string-split value #\,))
      '())))

;; The libraries whose Debian development package and pkg-config module are two
;; names for one thing, with the task that builds the library when the release
;; carries it too old.  A control file's version constraint is a constraint on
;; the library - what the linker resolves - and not on the package name, so this
;; is the table that turns one into the other.
(define debian-library-names
  '(("libgtk4-layer-shell-dev" "gtk4-layer-shell-0" "maak install-layer-shell")))

(define* (debian-library-floors #:key (builds (collection-debian-names)))
  "Return @code{(PKG-CONFIG-MODULE VERSION TASK)} for every versioned library.

A control file that asks for @code{libgtk4-layer-shell-dev (>= 1.2)} is asking for
a library at least that new, and @command{dpkg-checkbuilddeps} cannot answer it on
the machine that has one: dpkg knows the package it installed, not the library on
the linker's path, and a library built into @file{/usr/local} is one dpkg has
never heard of.  So the constraint is put to @command{pkg-config}, which is what
the build will actually resolve, and @var{task} is what a person can run when the
answer is no."
  (delete-duplicates
   (append-map (lambda (name)
                 (filter-map (lambda (requirement)
                               (let ((row (assoc (car requirement) debian-library-names)))
                                 (and row (cdr requirement)
                                   (list (cadr row) (cdr requirement) (caddr row)))))
                             (debian-build-requirements name)))
               builds)
   equal?))

(define (version-parts version)
  "Return the numeric parts of @var{version}, as a list of numbers.

A Debian version is @code{1.0.4-2} or @code{1.2}; the upstream part is what a
pkg-config constraint speaks about, so the revision after the last hyphen is
dropped and a part that is not a number counts as zero."
  (map (lambda (part) (or (string->number part) 0))
       (string-split (car (string-split version #\-)) #\.)))

(define (version-at-least? installed minimum)
  "Return @code{#t} when @var{installed} is @var{minimum} or newer.

Part by part, from the first: @code{1.10} is newer than @code{1.2} because ten is
more than two, which a string comparison would get wrong."
  (let loop ((installed (version-parts installed))
             (minimum (version-parts minimum)))
    (cond [(null? minimum) #t]
          [(null? installed) #f]
          [(> (car installed) (car minimum)) #t]
          [(< (car installed) (car minimum)) #f]
          [else (loop (cdr installed) (cdr minimum))])))

(define (pkg-config-version module)
  "Return the version @command{pkg-config} reports for @var{module}, or @code{#f}."
  (catch #t
         (lambda ()
           (let ((port (open-pipe* OPEN_READ "pkg-config" "--modversion" module)))
             (let ((line (read-line port)))
               (close-pipe port)
               (and (string? line) (string-trim-right line)))))
         (lambda _ #f)))

(define (check-debian-library-floors)
  "Stop when a library the recipes require is older than they require.

The answer is @command{pkg-config}'s, not dpkg's: a library built into
@file{/usr/local} is invisible to @command{dpkg-checkbuilddeps} and perfectly
visible to the compiler, so a batch that only asked dpkg would find out at the
linker - twenty packages in.  This asks before the first one, and names the task
that puts the right library on the path rather than a version number alone."
  (for-each
   (lambda (floor)
     (let ((module (car floor))
           (minimum (cadr floor))
           (task (caddr floor)))
       (let ((installed (pkg-config-version module)))
         (unless (and installed (version-at-least? installed minimum))
           (error (format #f
                          "~a is ~a but the packaging needs >= ~a: ~a builds it"
                          module
                          (or installed "not on pkg-config's path")
                          minimum
                          task))))))
   (debian-library-floors)))

(define (collection-debian-names)
  "Return the names of the packages a Debian batch builds."
  (filter collection-debian-package? (collection-package-names)))

(define* (debian-build-dependencies #:key (builds (collection-debian-names)))
  "Return the build dependencies the batch cannot answer for.

The same question the RPM batch asks, in Debian's spelling: a control file that
names a package this batch builds cannot be satisfied before the batch has run,
so those names are dropped and everything else is left to @command{dpkg} - a
dependency this machine does not have is a build that stops before it starts."
  (sort (delete-duplicates
         (remove (lambda (dependency) (member dependency builds))
                 (append-map debian-build-depends builds)))
        string<?))

;; ===========================================
;; Reading the openSUSE packaging
;; ===========================================

(define (collection-opensuse-path name)
  "Return the path of @var{name}'s openSUSE packaging in this checkout."
  (format #f "~a/~a" collection-opensuse-directory name))

(define (collection-opensuse-spec-path name)
  "Return the path of @var{name}'s RPM spec in this checkout."
  (format #f "~a/~a.spec" (collection-opensuse-path name) name))

(define (collection-opensuse-package? name)
  "Return @code{#t} when @var{name} has an RPM spec here."
  (file-exists? (collection-opensuse-spec-path name)))

(define (opensuse-spec-version name)
  "Return the version @var{name}'s RPM spec names, e.g. @code{0.53.1}, or @code{#f}.

The spec's @code{Version:} field is the upstream release the package builds, so
it is compared with the template's version as it stands: unlike the Debian
changelog it carries no packaging revision."
  (let* ((path (collection-opensuse-spec-path name))
         (match (and (file-exists? path)
                  (regexp-exec (make-regexp "^Version:[ \t]+([^ \t]+)"
                                            regexp/newline)
                               (slurp path)))))
    (and match (match:substring match 1))))

(define (opensuse-build-requires name)
  "Return the build dependencies @var{name}'s spec names, one string each.

These are the packages an RPM machine checks for before it starts, and the ones
this batch has to answer for on the machine it runs on.  A field holds one
dependency per line here.

shortcut: a field with a version constraint (@code{guile >= 3.0}) is read as its
first word, because no spec in this tree carries one; parse the comparison when
one does."
  (let ((path (collection-opensuse-spec-path name)))
    (if (file-exists? path)
      (append-map (lambda (line)
                    (let ((match (regexp-exec
                                  (make-regexp "^BuildRequires:[ \t]+(.*)$")
                                  line)))
                      (if match
                        (delete "" (string-split (match:substring match 1)
                                                 #\space))
                        '())))
                  (string-split (slurp path) #\newline))
      '())))

(define (collection-opensuse-names)
  "Return the names of the packages an RPM batch builds."
  (filter collection-opensuse-package? (collection-package-names)))

(define (machine-provides? dependency)
  "Return @code{#t} when installed @var{dependency} is a package this machine has.

The question is asked of @command{rpm} rather than of a file, because a spec asks
for a virtual name as often as a package name - @code{pkgconfig(gtk4)} is no
package called that - and what provides it is the machine's own answer."
  (and (program-on-path? "rpm")
    (zero? (status:exit-val
            (parameterize ((current-output-port (%make-void-port "w"))
                           (current-error-port (%make-void-port "w")))
              (system* "rpm" "-q" "--whatprovides" dependency))))))

(define* (missing-build-requires
          #:key (builds (collection-opensuse-names))
          (installed? machine-provides?))
  "Return the build dependencies this batch cannot answer for.

A spec's @code{BuildRequires} names two kinds of package: the machine's own, which
have to be installed before `rpmbuild' starts, and the collection's, which this
batch builds in the same run and therefore cannot ask for - the package does not
exist until the batch makes it.  A dependency that is neither is named here, in
one sentence, before an archive is fetched instead of an hour into a build."
  (sort (delete-duplicates
         (filter (lambda (dependency)
                   (and (not (member dependency builds))
                     (not (installed? dependency))))
                 (append-map opensuse-build-requires builds)))
        string<?))

(define (collection-disagreements)
  "Return every way the packagings disagree about a package.

A disagreement is a package this tree builds that Debian or openSUSE has no
packaging for, a Debian changelog with no version, a spec with no version, or a
version whose upstream half is not the template's.  Each one is a machine that
would get two different releases depending on which distribution installed it,
which is the one thing several packagings of one program must not do."
  (append-map (lambda (package)
                (let ((name (collection-package-name package))
                      (version (collection-package-version package)))
                  (cond
                    [(not (collection-debian-package? name))
                     (list (format #f "~a: no Debian packaging" name))]
                    [(not (debian-changelog-version name))
                     (list (format #f "~a: a changelog with no version" name))]
                    [(not (string=? version
                                    (debian-upstream-version
                                     (debian-changelog-version name))))
                     (list (format #f "~a: template says ~a, changelog says ~a"
                                   name
                                   version
                                   (debian-changelog-version name)))]
                    [(not (collection-opensuse-package? name))
                     (list (format #f "~a: no openSUSE packaging" name))]
                    [(not (opensuse-spec-version name))
                     (list (format #f "~a: a spec with no version" name))]
                    [(not (string=? version (opensuse-spec-version name)))
                     (list (format #f "~a: template says ~a, spec says ~a"
                                   name
                                   version
                                   (opensuse-spec-version name)))]
                    [else '()])))
              (collection-packages)))

;; ===========================================
;; Installing what was built
;; ===========================================

(define (collection-manager)
  "Return the package manager this machine installs local packages with.

@code{'apt} when @command{apt-get} is on @env{PATH}, @code{'xbps} when
@command{xbps-install} is, @code{'zypper} when @command{zypper} is, and
@code{#f} when none of them is: a machine with none is not one of the
distributions this tree packages for."
  (cond
    [(program-on-path? "apt-get") 'apt]
    [(program-on-path? "xbps-install") 'xbps]
    [(program-on-path? "zypper") 'zypper]
    [else #f]))

(define* (collection-built-files manager #:key directory)
  "Return the built package files of this checkout, for @var{manager}, sorted.

@code{dist/deb/*.deb} is what `maak deb-build' leaves,
@code{dist/xbps/*.xbps} is what `maak xbps-build' leaves and
@code{dist/rpm/*.rpm} is what `maak rpm-build' leaves; the caller asks for the
one its machine installs, and @var{directory} is read only in a test.  An absent
directory is no files rather than an error, so the task that needs them is the
one that says how to make them."
  (let* ((directory (or directory
                      (case manager
                        [(apt) "dist/deb"]
                        [(xbps) "dist/xbps"]
                        [(zypper) "dist/rpm"]
                        [else #f])))
         (suffix (case manager
                   [(apt) ".deb"]
                   [(xbps) ".xbps"]
                   [(zypper) ".rpm"]
                   [else #f])))
    (if (and directory suffix (file-exists? directory))
      (sort (filter-map (lambda (name)
                          (and (string-suffix? suffix name)
                            (format #f "~a/~a" directory name)))
                        (scandir directory
                                 (lambda (name)
                                   (not (member name '("." ".."))))))
            string<?)
      '())))

(define (collection-library-names manager)
  "Return the names of the libraries @var{manager} has no package for.

@code{collection-library-managers} says which managers need each library, so
this is that table read the other way round: a machine whose repositories carry
a library does not install ours beside it."
  (map car (filter (lambda (entry)
                     (memq manager (cdr entry)))
                   collection-library-managers)))

(define* (collection-files-for-desktop files #:key manager)
  "Return the @var{files} that belong to the desktop's own programs.

A build leaves one file per package this repository packages, Maak included; the
desktop needs the other programs, and installing the runner a second time - from
the package it is running - is how a machine ends up with two of them.

When @var{manager} is given, the libraries that manager has no package for are
installed beside them: a program's dependency is not something to ask a machine
to fetch from a repository that does not carry it.  The libraries a manager does
carry are left to the manager, because two packages owning the same Guile module
is a file conflict and not a dependency."
  (let ((names (append collection-desktop-names
                       (if manager
                         (collection-library-names manager)
                         '()))))
    (filter (lambda (file)
              (any (lambda (name)
                     (string-prefix? name (basename-of file)))
                   names))
            files)))

(define (basename-of path)
  "Return @var{path} without its directory."
  (let ((slash (string-rindex path #\/)))
    (if slash (substring path (+ slash 1)) path)))

(define (collection-missing-for-desktop files)
  "Return the desktop programs @var{files} has no build of, in declaration order.

A build is one file per package, not a promise per package: a batch that stopped
on one program leaves a directory that installs perfectly well and a desktop with
no bar in it.  A build belongs to a program when its name begins with the
program's, which is how @code{collection-files-for-desktop} reads the ones that
are there."
  (remove (lambda (name)
            (any (lambda (file) (string-prefix? name (basename-of file))) files))
          collection-desktop-names))

(define (report-missing-for-desktop names directory task)
  "Print one line per program in @var{names} that cannot be installed.

@var{directory} is where each program's package would have been built and
@var{task} is the task that builds there, because the sentence a person needs is
not that something is missing but what to run about it."
  (for-each (lambda (name)
              (format #t
                      "~a cannot be installed: it has no build in ~a; run ~a\n"
                      name directory task))
            names))

(define (collection-install-argv manager files)
  "Return the argument vector that installs the local packages @var{files}.

@code{sudo} is an argument rather than the beginning of a shell line, and every
file is one argument, the way every installer in this tree is handed a vector.
@command{xbps-install} needs no sync for a file it is given, and
@command{apt-get} is told not to reach for the network by naming the files
themselves rather than package names: a path is what it installs.

@command{zypper} gets @code{--no-gpg-checks} because the packages were built
here, from archives this tree checked against the digest its template pins, and
a locally built package carries no signature for zypper to check - it answers an
unsigned file with an error rather than an install.  The option is this
invocation's, not the machine's: what the repositories serve is still checked."
  (case manager
    [(apt) (append (list "sudo" "apt-get" "install" "--yes") files)]
    [(xbps) (append (list "sudo" "xbps-install" "--yes") files)]
    [(zypper) (append (list "sudo" "zypper" "--no-gpg-checks" "install" "-y")
                      files)]
    [else (error "collection-install-argv: unknown manager:" manager)]))

(define (install-collection)
  "Install the collection's programs from the packages built here.

It refuses when nothing has been built, and names the task that builds it: the
packages are this repository's, not the distribution's, and a machine that has
not run `maak xbps-build', `maak deb-build' or `maak rpm-build' has nothing to
install.  What it installs is every program in @code{collection-desktop-names} -
the bar, the cards, the notification daemon, the launcher, the night light, the
lock screen, the wallpaper engine, Lambdock and the command line tools - plus the
libraries the machine has no package of its own for, from whichever of the three
managers this machine has.

A program that was never built is named before the install and is an error after
it, while everything that was built is installed: a build that stopped on one
package leaves a directory that installs perfectly well, and success over a
desktop missing its bar is the failure this task exists to report."
  (let* ((manager (collection-manager))
         (directory (case manager
                      [(apt) "dist/deb"]
                      [(xbps) "dist/xbps"]
                      [(zypper) "dist/rpm"]
                      [else #f]))
         (task (case manager
                 [(apt) "maak deb-build"]
                 [(xbps) "maak xbps-build"]
                 [(zypper) "maak rpm-build"]
                 [else #f]))
         (files (and manager
                  (collection-files-for-desktop
                   (collection-built-files manager)
                   #:manager manager))))
    (cond
      [(not manager)
       (error (string-append "no package manager this tree packages for:"
                             " install xbps on Void, apt on Debian, or"
                             " zypper on openSUSE"))]
      [(null? files)
       (error (format #f "nothing built in ~a: run ~a first" directory task))]
      [else
        (let ((missing (collection-missing-for-desktop files)))
          (report-missing-for-desktop missing directory task)
          (format #t "installing ~a with ~a\n"
                  (string-join (map basename-of files) " ")
                  manager)
          (let ((argv (collection-install-argv manager files)))
            (unless (zero? (apply system* argv))
              (error "installing the collection's packages failed")))
          (unless (null? missing)
            (error (format #f "the desktop is missing ~a: run ~a"
                           (string-join missing " ")
                           task))))])))

;; ===========================================
;; Building the Debian packages
;; ===========================================

(define debian-build-directory
  "dist/deb")

(define (run-step program args)
  "Run @var{program} with @var{args}, and stop when it fails.

The argv is a list and never a shell line: a package name and a path both come
from a template, and neither is handed to a shell to re-parse."
  (format #t "\n$ ~a\n" (string-join (cons program args) " "))
  (unless (zero? (apply system* program args))
    (error (format #f "~a exited non-zero" program))))

(define (in-directory directory thunk)
  "Call @var{thunk} with @var{directory} as the working directory, and come back.

The change is an effect on the process, so it is undone whatever @var{thunk}
does: a build that fails must not leave the next step in the wrong tree."
  (let ((previous (getcwd)))
    (dynamic-wind (lambda () (chdir directory))
      thunk
      (lambda () (chdir previous)))))

(define (write-text! path text)
  "Write @var{text} to @var{path}, and return @var{path}."
  (call-with-output-file path (lambda (port) (display text port)))
  path)

(define (debian-build-argv)
  "Return the argument vector that builds a Debian package.

@code{-us} and @code{-uc} leave the archive unsigned, which is what a package
built from this checkout is until it is given a key.  @code{-d} is what the local
batch needs and a Debian build service does not: the control files name the
collection's own libraries as @code{Build-Depends}, and at the moment a package is
built those are files the batch has not produced yet.  Which dependencies the
machine does have to answer for is @code{debian-build-dependencies}' question,
put to @command{dpkg-checkbuilddeps} once before the batch starts."
  (list "-b" "-us" "-uc" "-rfakeroot" "-d"))

(define (check-debian-build-dependencies)
  "Stop when this machine lacks a build dependency the batch does not build.

The list is handed to @command{dpkg-checkbuilddeps} rather than compared name by
name here, so an alternative, a version constraint and a @code{Provides} are
judged the way the build itself judges them.  The control file it reads is a
synopsis of every control file in the batch, minus the names the batch builds."
  (let ((control (format #f "~a/heks-deb-builddeps-~a"
                         (or (getenv "TMPDIR") "/tmp")
                         (getpid))))
    (write-text! control
                 (format #f "Source: heks-linux-build~%Build-Depends: ~a~%"
                         (string-join (debian-build-dependencies) ", ")))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (format #t "\n$ dpkg-checkbuilddeps -c ~a\n" control)
        (unless (zero? (status:exit-val
                        (system* "dpkg-checkbuilddeps" "-c" control)))
          (error (string-append "this machine is missing build dependencies:"
                                " dpkg-checkbuilddeps names them above;"
                                " `maak install-apt' installs them, and the"
                                " collection's libraries are built by this"
                                " task"))))
      (lambda () (delete-file control)))))

(define* (build-deb package #:key (directory debian-build-directory))
  "Fetch, verify and build @var{package} into @var{directory}.

The archive is the one the package's Void template names, and it is checked
against that template's own checksum before anything is unpacked: one pin, two
packagings.  The tree is unpacked with its top directory stripped - GitHub packs
@file{balkr-0.8.7/} - the vendored
@file{debian/} directory is dropped in, and @command{dpkg-buildpackage} builds a
binary package, which is what a machine installs.  It leaves the .deb beside the
unpacked tree, which is @var{directory} itself."
  (let* ((name (collection-package-name package))
         (version (collection-package-version package))
         (work (format #f "~a/~a-~a" directory name version))
         (archive (format #f "~a/archive.tar.gz" work)))
    (run-step "rm" (list "-rf" work))
    (run-step "mkdir" (list "-p" work))
    (run-step "curl" (list "-fsSL" "-o" archive
                           (collection-package-archive package)))
    (write-text! (format #f "~a/archive.sha256" work)
                 (format #f "~a  ~a\n"
                         (collection-package-checksum package)
                         (basename-of archive)))
    (in-directory work
                  (lambda ()
                    (run-step "sha256sum" (list "-c" "archive.sha256"))))
    (run-step "tar" (list "xzf" archive "-C" work "--strip-components=1"))
    (run-step "cp" (list "-a" (collection-debian-path name)
                         (format #f "~a/debian" work)))
    (in-directory work
                  (lambda ()
                    (run-step "dpkg-buildpackage" (debian-build-argv))))
    (format #t "~a ~a is built\n" name version)))

(define (exception-line exception)
  "Return the first line of @var{exception}'s message, trimmed.

@code{error} raises a condition whose message is a format string and whose
irritants are the arguments it was handed, so the message is formatted before it
is read; a message that does not fit its arguments is used as it was written."
  (let ((message (or (exception-message exception) ""))
        (irritants (exception-irritants exception)))
    (string-trim-both
     (car (string-split
           (catch #t
                  (lambda ()
                    (if (null? irritants)
                      message
                      (apply format #f message irritants)))
                  (lambda _ message))
           #\newline)))))

(define (build-each tasks)
  "Build every @var{task}, and go on after one that fails.

A @var{task} is a package's name beside the thunk that builds it.  Going on is
the whole point: on Debian 13 loka needs a gtk4-layer-shell the release does not
carry yet, and the ten packages after it - maak, skyla and vindauga among them -
are not the reason for it.  Each failure is caught and kept, the summary names
every one with the first line of its error, and a package
@code{collection-desktop-names} names is an error once the summary is printed: a
desktop installed from a batch that lost a piece of it is the failure this
sequence exists to make visible.  A package the desktop does not name is only
reported - the batch's job on a runner or a library is done when it is built."
  (define (attempt task)
    ;; `#f` is "built" and the pair is "failed": the thunk's own value is not the
    ;; question, and `filter' below is the one place that tells the two apart.
    (guard (exception (#t (cons (car task) (exception-line exception))))
      ((cdr task))
      #f))
  (let* ((failures (filter identity (map attempt tasks)))
         (desktop (filter (lambda (failure)
                            (member (car failure) collection-desktop-names))
                          failures)))
    (format #t "\nbuilt ~a of ~a packages\n"
            (- (length tasks) (length failures))
            (length tasks))
    (for-each (lambda (failure)
                (format #t "  ~a: ~a\n" (car failure) (cdr failure)))
              failures)
    (unless (null? desktop)
      (error (string-append "these desktop programs did not build: "
                            (string-join (map car desktop) " "))))))

(define (build-debs)
  "Build every package in `packaging/debian' into `dist/deb'.

It needs a Debian machine: @command{dpkg-buildpackage}, the toolchain and the
machine's own build dependencies, which `maak install-apt' carries.  The
collection's own libraries are not a dependency to install - this task builds them
from the same batch, and the control file that names them is what
@code{check-debian-build-dependencies} reads.  The result is one .deb per package,
which `maak install-collection' installs and `maak image-debian' puts on the
medium.  A package that fails is one package's failure, not the batch's: see
@code{build-each} for what is reported and what is an error."
  (unless (program-on-path? "dpkg-buildpackage")
    (error (string-append "dpkg-buildpackage is not on PATH: this task builds"
                          " Debian packages, so it runs on Debian")))
  (let ((disagreements (collection-disagreements)))
    (unless (null? disagreements)
      (error "the packagings disagree:" (string-join disagreements "; "))))
  (check-debian-build-dependencies)
  (check-debian-library-floors)
  (run-step "mkdir" (list "-p" debian-build-directory))
  (build-each (filter-map (lambda (package)
                            (let ((name (collection-package-name package)))
                              (and (collection-debian-package? name)
                                (cons name (lambda () (build-deb package))))))
                          (collection-packages)))
  (format #t "\nthe packages are in ~a\n" debian-build-directory))

;; ===========================================
;; Building the RPM packages
;; ===========================================

(define rpm-build-directory
  "dist/rpm")

(define (rpm-files-in root)
  "Return every .rpm in @var{root}'s RPM directory, one per architecture."
  (let ((rpms (format #f "~a/RPMS" root)))
    (if (file-exists? rpms)
      (append-map (lambda (arch)
                    (let ((directory (format #f "~a/~a" rpms arch)))
                      (if (file-exists? directory)
                        (map (lambda (name) (format #f "~a/~a" directory name))
                             (scandir directory
                                      (lambda (name)
                                        (string-suffix? ".rpm" name))))
                        '())))
                  (scandir rpms (lambda (name)
                                  (not (member name '("." ".."))))))
      '())))

(define (rpmbuild-argv name topdir)
  "Return the argument vector that builds @var{name}'s spec in @var{topdir}.

@code{--nodeps} is the flag the local batch needs and an OBS build does not: the
specs' @code{BuildRequires} name the collection's own libraries, which this batch
builds in the same run, so at the moment a spec is built the package it asks for
is a file the batch has not produced yet - and the Guile modules those libraries
provide are on the load path of the pinned shell the task runs in, which is what
actually compiles them.  What the machine's own dependencies are is
@code{missing-build-requires}' question, asked once before the batch starts.

@code{debug_package} is empty because these are Scheme sources and a launcher
rather than something a debugger is pointed at."
  (list "-bb"
        "--nodeps"
        "--define"
        (format #f "_topdir ~a" topdir)
        "--define"
        "debug_package %{nil}"
        (format #f "SPECS/~a.spec" name)))

;; The packages whose build has to run the machine's own Guile instead of the
;; pinned shell's.
;;
;; The shell is what byte-compiles a Scheme package against the collection's
;; libraries, and for those it is exactly right.  Two kinds of package are not:
;;
;; - one whose configure *loads a library through the interpreter* - guile-gcrypt
;;   asks whether the machine's libgcrypt can be loaded, and the shell's Guile is
;;   a Guix build whose C library searches the store, so the answer is "no" for a
;;   library the machine has installed;
;; - one that installs where Guile says - guile-lib asks for the interpreter's
;;   site directory, and the shell's pkg-config answers with a path in the store,
;;   which is not a directory a package on the machine can own.
;;
;; A package added here is built with the shell taken back out of the environment.
(define collection-native-build-names
  '("guile-gcrypt" "guile-lib"))

(define (native-build? name)
  "Return @code{#t} when @var{name} is built with the machine's own tools."
  (if (member name collection-native-build-names) #t #f))

;; The variables `guix shell' sets that point a compiler at the profile.  A build
;; that has to use the machine's Guile must not see any of them.
(define collection-shell-variables
  '("GUILE_LOAD_PATH" "GUILE_LOAD_COMPILED_PATH" "GUILE_EXTENSIONS_PATH"
    "PKG_CONFIG_PATH" "CPATH" "C_INCLUDE_PATH" "CPLUS_INCLUDE_PATH"
    "LIBRARY_PATH" "ACLOCAL_PATH" "CMAKE_PREFIX_PATH"))

;; The directories a distribution puts its programs in, in the order a login shell
;; reads them.  They come before the pinned shell's when a package is built with
;; the machine's own tools.
(define machine-bin-directories
  '("/usr/local/bin" "/usr/bin" "/bin" "/usr/local/sbin" "/usr/sbin" "/sbin"))

(define* (machine-path #:key (path (getenv "PATH")))
  "Return @var{path} with the machine's own directories in front.

The task runs under `guix shell', which puts the profile's @file{bin} - a symlink
into the store - ahead of the machine's, so the interpreter @command{pkg-config}
and `configure' find on @env{PATH} is the shell's.  Moving the machine's
directories in front is what a build that has to use the machine asks for; the
rest of the path follows, because a person's own tools are still theirs."
  (string-join (delete-duplicates
                (append machine-bin-directories
                        (string-split (or path "") #\:)))
               ":"))

(define (native-environment-argv)
  "Return the @command{env} arguments that undo the pinned shell's environment."
  (append (append-map (lambda (variable) (list "-u" variable))
                      collection-shell-variables)
          (list (format #f "PATH=~a" (machine-path)))))

(define* (build-rpm package #:key (directory rpm-build-directory))
  "Fetch, verify and build @var{package} into @var{directory}.

The archive is the one the package's Void template names - rpmbuild wants it in
@file{SOURCES/} under the name the spec's @code{Source0} gives it - and it is
checked against that template's own checksum before anything is unpacked: one
pin, three packagings.  The spec from @file{packaging/opensuse/} is dropped into
the same top directory, and @command{rpmbuild} builds the binary package, which
is what a machine installs.

The spec's own @code{%check} still runs, because that is the package's gate."
  (let* ((name (collection-package-name package))
         (version (collection-package-version package))
         (work (format #f "~a/build/~a-~a" directory name version))
         (sources (format #f "~a/SOURCES" work))
         (archive (format #f "~a/~a-~a.tar.gz" sources name version)))
    (run-step "rm" (list "-rf" work))
    (run-step "mkdir" (list "-p" sources (format #f "~a/SPECS" work)))
    (run-step "curl" (list "-fsSL" "-o" archive
                           (collection-package-archive package)))
    (write-text! (format #f "~a/archive.sha256" sources)
                 (format #f "~a  ~a\n"
                         (collection-package-checksum package)
                         (basename-of archive)))
    (in-directory sources
                  (lambda ()
                    (run-step "sha256sum" (list "-c" "archive.sha256"))))
    (run-step "cp" (list (collection-opensuse-spec-path name)
                         (format #f "~a/SPECS" work)))
    ;; `--define' names the tree with an absolute path: rpmbuild resolves it
    ;; before the spec's own `cd' moves anywhere, and a relative one would point
    ;; inside the directory it came from.
    (let ((topdir (canonicalize-path work)))
      (in-directory work
                    (lambda ()
                      (if (native-build? name)
                        (run-step "env"
                                  (append (native-environment-argv)
                                          (cons "rpmbuild"
                                                (rpmbuild-argv name topdir))))
                        (run-step "rpmbuild" (rpmbuild-argv name topdir))))))
    (for-each (lambda (file)
                (run-step "cp" (list "-a" file directory)))
              (rpm-files-in work))
    (format #t "~a ~a is built\n" name version)))

(define (build-rpms)
  "Build every package in `packaging/opensuse' into `dist/rpm'.

It needs an RPM machine - @command{rpmbuild}, the toolchain and the machine's own
build dependencies, which `maak install-zypper' carries on openSUSE - and a
reachable crates.io for the Rust programs, which an OBS build vendors and this one
fetches.  The collection's own libraries are not a dependency to install: this
task builds them from the same batch, and the Guile modules they provide are on
the pinned shell's load path.  The result is one .rpm per package, which
`maak install-collection' installs."
  (unless (program-on-path? "rpmbuild")
    (error (string-append "rpmbuild is not on PATH: this task builds RPM"
                          " packages, so it runs where rpm does")))
  (let ((disagreements (collection-disagreements)))
    (unless (null? disagreements)
      (error "the packagings disagree:" (string-join disagreements "; "))))
  (let ((missing (missing-build-requires)))
    (unless (null? missing)
      (error (string-append "this machine is missing the build dependencies: "
                            (string-join missing " ")
                            "; install them with zypper - the desktop's own"
                            " tools are in `maak install-zypper', and the"
                            " collection's libraries are built by this task"))))
  (run-step "mkdir" (list "-p" rpm-build-directory))
  (build-each (filter-map (lambda (package)
                            (let ((name (collection-package-name package)))
                              (and (collection-opensuse-package? name)
                                (cons name (lambda () (build-rpm package))))))
                          (collection-packages)))
  (format #t "\nthe packages are in ~a\n" rpm-build-directory))
