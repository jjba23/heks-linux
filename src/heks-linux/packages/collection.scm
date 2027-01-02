;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The collection's programs, as each distribution packages them.
;;
;; auga-lens, balkr, gagn, gna, heill, hittir, kveld, loka, skyla, Lambdock and the
;; command line
;; tools - ggg, sift, veritas, skapa, araneola, iter-vitae, lenkesamler,
;; mutastructura, guile-dokgen, guile-openapi-generator, mimir - are programs of
;; their own, and none of them belongs on a Nix list: a desktop that needs a
;; store to draw its bar is a desktop that stops when the store does, and a tool
;; that needs a store to format a file is the same promise with a different
;; failure.  Each one is therefore a package the machine's own manager installs -
;; an xbps package on Void, a .deb on Debian - and this repository is where those
;; packagings live, under `packaging/':
;;
;; - `packaging/void/<name>/template' is the xbps-src recipe, copied from the
;;   program's own tree, which every one of them ships.  `maak xbps-build'
;;   builds them in a void-packages checkout;
;; - `packaging/debian/<name>/debian/' is the Debian packaging, in the same
;;   spirit.  `maak deb-build' fetches the release it names, drops this
;;   directory into it and runs `dpkg-buildpackage'.
;;
;; The Guile libraries the tools need are packaged here too, because Void
;; carries none of them: a tool whose runtime library is missing is a package
;; that installs and then cannot start.
;; `collection-library-managers' says which managers already have a library of
;; their own, so `install-collection' asks only the ones that do not - a second
;; copy of a library beside the distribution's is a file conflict, not a
;; dependency.
;;
;; The packagings must not disagree about which release a machine gets, and the
;; way they are kept in step is that they are not two declarations: the Void
;; template is the source of truth - `version', `homepage', `distfiles' and
;; `checksum' - and `deb-build' reads those same four fields to fetch the same
;; archive and check its digest before it builds anything.  The Debian changelog
;; names the version as well, and `collection-disagreements' is what tells you
;; when the two have drifted apart.
;;
;; What is *not* here: the machines' own packages.  The session, the terminal,
;; the capture stack and the fonts come from the distribution's repositories -
;; see `(heks-linux packages xbps)' and `(heks-linux packages apt)' - and the
;; Nix list keeps the development tooling, which is what Nix is good at and what
;; nothing on the desktop depends on.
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
  #:use-module (heks-linux command)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux validation)
  #:use-module (heks-linux versions)
  #:export (collection-void-directory
            collection-debian-directory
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
            debian-changelog-version
            debian-upstream-version
            debian-build-depends
            debian-build-dependencies
            debian-build-argv
            check-debian-build-dependencies
            collection-debian-names
            collection-disagreements
            collection-versions-drift
            template-with-field
            catalog-with-version
            debian-changelog-entry
            collection-now-rfc2822
            collection-archive-digest
            bump-collection-version!
            report-collection-versions
            check-collection-versions
            collection-manager
            collection-xbps-package-name
            collection-index-argv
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
            collection-void-checkout
            collection-xbps-directory
            collection-xbps-static-directory
            void-template-names
            void-template-field
            xbps-step
            xbps-step-directory
            xbps-step-argv
            xbps-run
            xbps-copy-steps
            xbps-bootstrap-steps
            xbps-build-step
            xbps-built-archive
            xbps-current-archive
            collection-sccache?
            collection-sccache-directory
            collection-sccache-version
            collection-sccache-archive
            collection-sccache-checksum
            sccache-binary-path
            sccache-chroot-path
            install-sccache!
            xbps-sccache!
            xbps-sccache-helper!
            xbps-static-path!
            build-xbps))

;; ===========================================
;; Where the packagings live
;; ===========================================

;; Where the two packagings live, relative to the checkout.  Parameters rather
;; than constants so a case can point both at a tree it made: a bump writes
;; files, and the one thing a test of it must not write is this checkout.
(define collection-void-directory
  (make-parameter "packaging/void"))

(define collection-debian-directory
  (make-parameter "packaging/debian"))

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
  '("araneola" "auga-lens" "balkr" "gagn" "ggg" "gna" "guile-dokgen"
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
  '(("guile-config" xbps apt)
    ("guile-dbi" xbps apt)
    ("guile-fibers" xbps)
    ("guile-gcrypt" xbps)
    ("guile-lib" xbps)
    ("kracht" xbps apt)
    ("scriba" xbps apt)))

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
  (format #f "~a/~a/template" (collection-void-directory) name))

(define (template-paths)
  "Return every template under `packaging/void', sorted by package name."
  (let ((directory (collection-void-directory)))
    (if (file-exists? directory)
      (sort (filter-map (lambda (name)
                          (let ((path (collection-template-path name)))
                            (and (file-exists? path) path)))
                        (scandir directory
                                 (lambda (name)
                                   (not (member name '("." ".."))))))
            string<?)
      '())))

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
  (format #f "~a/~a/debian" (collection-debian-directory) name))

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

A control file that names a package this batch builds cannot be satisfied before
the batch has run, so those names are dropped and everything else is left to
@command{dpkg} - a dependency this machine does not have is a build that stops
before it starts."
  (sort (delete-duplicates
         (remove (lambda (dependency) (member dependency builds))
                 (append-map debian-build-depends builds)))
        string<?))

(define (collection-disagreements)
  "Return every way the packagings disagree about a package.

A disagreement is a package this tree builds that Debian has no packaging for, a
Debian changelog with no version, or a version whose upstream half is not the
template's.  Each one is a machine that would get two different releases
depending on which distribution installed it, which is the one thing several
packagings of one program must not do."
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
                    [else '()])))
              (collection-packages)))

;; ===========================================
;; The version catalog and the recipes
;; ===========================================

;; `(heks-linux versions)' is the one place a release is written down; the
;; Void template's `version=', its `checksum=' and the Debian changelog's first
;; line are the copies a build reads.  Everything below keeps the two in step:
;; `collection-versions-drift' says when a copy has moved away from the catalog,
;; and `bump-collection-version!' moves all of them at once.

(define (collection-versions-drift)
  "Return every way the recipes disagree with the version catalog.

The catalog is the one place a release is written down - @code{(heks-linux
versions)} - and what a build reads is the copies: a Void template's
@code{version=} and a Debian changelog's first line.  So this is the sentence
that says when one of them has moved: a package the catalog does not name, a
template that says another release than the catalog, a changelog that says
another than the catalog."
  (append-map
   (lambda (package)
     (let* ((name (collection-package-name package))
            (version (collection-package-version package))
            (entry (version-entry name))
            (changelog (debian-changelog-version name)))
       (cond
         [(not entry)
          (list (format #f "~a: no entry in the catalog" name))]
         [(not (string=? (cdr entry) version))
          (list (format #f "~a: the catalog says ~a, the template says ~a"
                        name (cdr entry) version))]
         [(not changelog)
          (list (format #f "~a: a changelog with no version" name))]
         [(not (string=? (cdr entry) (debian-upstream-version changelog)))
          (list (format #f "~a: the catalog says ~a, the changelog says ~a"
                        name (cdr entry) changelog))]
         [else '()])))
   (collection-packages)))

(define (template-with-field text field value)
  "Return the Void template @var{text} with @var{field} assigned to @var{value}.

A template is shell: one assignment per line, and a field's line is the one that
begins with its own name and an @code{=}.  Matching the whole name is what keeps
@code{version} from finding @code{pkgversion}.  @code{#f} when the template has
no line for @var{field}: a bump that invented one would be writing a line the
build does not read.
  "
  (let loop ((lines (string-split text #\newline))
             (found? #f)
             (kept '()))
    (if (null? lines)
      ;; The join restores the file's own trailing newline: `string-split'
      ;; keeps the empty segment a newline leaves behind, so appending another
      ;; one here gave every template a blank line per release.
      (and found? (string-join (reverse kept) "\n"))
      (let* ((line (car lines))
             (prefix (string-append field "=")))
        (if (string-prefix? prefix line)
          (loop (cdr lines)
                #t
                (cons (string-append prefix value) kept))
          (loop (cdr lines) found? (cons line kept)))))))

(define (catalog-with-version text name version)
  "Return the catalog file @var{text} with @var{name}'s entry naming @var{version}.

A release is written on one line, @code{(\"name\" . \"version\")}, and this finds
that line by the name and replaces the version inside it.  It does not
pretty-print the table: its groups, its comments and the order a person reads it
in are not the updater's to rearrange.  Finding the line by name rather than by
the whole line is what keeps a bump working on a tree whose catalog has already
drifted from its templates.  @code{#f} when the catalog has no entry of that
name."
  (let* ((literal (format #f "~s" name))
         ;; The entry is matched on a line that is not a comment: the catalog's
         ;; own commentary shows `("auga-lens" . "0.2.0")' as an example of the
         ;; shape, and a matcher that took the first one it found rewrote the
         ;; sentence and left the table at the release it was moving away from.
         (match (regexp-exec
                 (make-regexp
                  (string-append "^[^;\n]*\\(" (regexp-quote literal)
                                 "[ \t]*\\.[ \t]*\"([^\"]*)\"\\)")
                  regexp/newline)
                 text)))
    (and match
      (string-append (substring text 0 (match:start match 1))
                     version
                     (substring text (match:end match 1))))))

(define (debian-changelog-entry name version maintainer date)
  "Return one Debian changelog entry for @var{name} at @var{version}.

The shape is the one every changelog here has: the release with @code{-1} for
this packaging's own revision, a line that says what the entry is, and the
trailer naming @var{maintainer} at @var{date}.  The line says that the release
moved and not what changed in it: a bump knows which release this is, and a
person writes the sentence the release notes have."
  (string-append (format #f "~a (~a-1) unstable; urgency=medium~%~%" name version)
                 (format #f "  * New upstream release ~a.~%~%" version)
                 (format #f " -- ~a  ~a~%~%" maintainer date)))

(define (collection-now-rfc2822)
  "Return this moment as a Debian changelog date, e.g. @code{Fri, 01 Jan 2027 20:56:00 +0100}."
  (strftime "%a, %d %b %Y %H:%M:%S %z" (localtime (current-time))))

(define (collection-archive-digest url)
  "Return the SHA-256 of the archive @var{url} serves.

@command{curl} and @command{sha256sum}, which is the same measurement a person
makes by hand and the one the checksum in every template here came from.  It
happens before the bump writes anything: a release whose archive cannot be
fetched is a bump that stops with the tree as it was, rather than a template
whose checksum names an archive nobody has seen."
  (let ((file (format #f "~a/heks-version-archive-~a"
                      (or (getenv "TMPDIR") "/tmp")
                      (getpid))))
    (unless (zero? (system* "curl" "-fsSL" "-o" file url))
      (error (format #f "could not fetch ~a: nothing was written" url)))
    (let* ((port (open-pipe* OPEN_READ "sha256sum" file))
           (line (read-line port)))
      (close-pipe port)
      (catch #t
             (lambda () (delete-file file))
             (lambda _ #f))
      (or (and line (car (string-split line #\space)))
        (error (format #f "sha256sum answered nothing for ~a" url))))))

(define* (bump-collection-version! name version #:key (date (collection-now-rfc2822)))
  "Move @var{name} to @var{version} everywhere this tree writes that release.

Three copies move together: the catalog's own line, the Void template's
@code{version=} and the @code{checksum=} measured from the archive of the new
release, and a new entry at the top of the Debian changelog.  The digest is
measured before the first write, so a release that cannot be fetched leaves the
tree alone.

A release with no template under @file{packaging/void} is refused: the tree's
other two pins - the editor's client and server, the local model's runner,
sccache and the vendor's AppImage - carry a digest beside the URL in the module
that installs them, and moving only the catalog would leave a version and a
digest naming two different releases.

Return the three paths written, in the order they were written."
  (let* ((name (if (symbol? name) (symbol->string name) name)))
    (unless (file-exists? (collection-template-path name))
      (error (string-append "no template for " name " under "
                            (collection-void-directory)
                            ": its digest lives in the module that installs it")))
    (let* ((template-path (collection-template-path name))
           (bumped (template-with-field (slurp template-path) "version" version)))
      (unless bumped
        (error (format #f "~a's template has no version= line" name)))
      (let* ((fields (template-fields bumped))
             (field (lambda (key)
                      (let ((assignment (assoc key fields)))
                        (and assignment
                          (expand-template-vars (cdr assignment) fields)))))
             (archive (or (field "distfiles")
                        (error (string-append name "'s template names no"
                                              " distfiles: nothing to measure"))))
             (digest (collection-archive-digest archive))
             (template (template-with-field bumped "checksum" digest))
             (catalog (catalog-with-version (slurp (versions-file)) name version))
             (maintainer (or (field "maintainer") "unknown"))
             (changelog-path (format #f "~a/changelog"
                                     (collection-debian-path name)))
             (changelog (and (collection-debian-package? name)
                          (string-append (debian-changelog-entry name
                                                                 version
                                                                 maintainer
                                                                 date)
                                         (slurp changelog-path)))))
        (unless template
          (error (format #f "~a's template has no checksum= line" name)))
        (unless catalog
          (error (format #f "the catalog has no line for ~a" name)))
        (write-text! template-path template)
        (write-text! (versions-file) catalog)
        (when changelog
          (write-text! changelog-path changelog))
        (append (list template-path (versions-file))
                (and changelog (list changelog-path)))))))

(define* (report-collection-versions #:key (port (current-output-port)))
  "Print the catalog beside what the two recipes say, one row per package.

The catalog's own column is what a bump is meant to move; the other two are the
copies a build reads.  A row is @samp{ok} when all three agree and @samp{drift}
when one of them has moved away."
  (let ((drift (collection-versions-drift)))
    (format port "~a ~a ~a ~a ~a~%"
            (string-pad-right "NAME" 26)
            (string-pad-right "CATALOG" 12)
            (string-pad-right "TEMPLATE" 12)
            (string-pad-right "CHANGELOG" 12)
            "STATUS")
    (for-each
     (lambda (package)
       (let* ((name (collection-package-name package))
              (entry (version-entry name))
              (catalog (and entry (cdr entry)))
              (version (collection-package-version package))
              (changelog (debian-changelog-version name))
              (agrees? (and catalog
                         (string=? catalog version)
                         changelog
                         (string=? catalog (debian-upstream-version changelog)))))
         (format port "~a ~a ~a ~a ~a~%"
                 (string-pad-right name 26)
                 (string-pad-right (or catalog "-") 12)
                 (string-pad-right version 12)
                 (string-pad-right (or changelog "-") 12)
                 (if agrees? "ok" "drift"))))
     (collection-packages))
    (format port "~%heks-versions: ~a package(s), ~a disagreement(s)~%"
            (length (collection-packages))
            (length drift))
    (for-each (lambda (line)
                (format port "heks-versions: ~a~%" line))
              drift)
    (null? drift)))

(define* (check-collection-versions #:key (port (current-output-port)))
  "Report the drift between the catalog and the recipes; exit 1 on any drift.

The same comparison as @code{report-collection-versions} with the answer a
pipeline can read: nothing is written, and a tree whose catalog and recipes
disagree is a non-zero exit."
  (let ((agrees? (report-collection-versions #:port port)))
    (exit (if agrees? 0 1))))

;; ===========================================
;; Installing what was built
;; ===========================================

(define (collection-manager)
  "Return the package manager this machine installs local packages with.

@code{'apt} when @command{apt-get} is on @env{PATH}, @code{'xbps} when
@command{xbps-install} is, and @code{#f} when neither is: a machine with neither
is not one of the distributions this tree packages for."
  (cond
    [(program-on-path? "apt-get") 'apt]
    [(program-on-path? "xbps-install") 'xbps]
    [else #f]))

(define* (collection-built-files manager #:key directory)
  "Return the built package files of this checkout, for @var{manager}, sorted.

@code{dist/deb/*.deb} is what `maak deb-build' leaves and `dist/xbps/*.xbps' is
what `maak xbps-build' leaves; the caller asks for the one its machine installs,
and @var{directory} is read only in a test.  An absent
directory is no files rather than an error, so the task that needs them is the
one that says how to make them."
  (let* ((directory (or directory
                      (case manager
                        [(apt) "dist/deb"]
                        [(xbps) "dist/xbps"]
                        [else #f])))
         (suffix (case manager
                   [(apt) ".deb"]
                   [(xbps) ".xbps"]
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

(define (collection-absolute-path path)
  "Return @var{path} as an absolute path.

@command{apt-get} reads a relative path as a package name, and the repository
@command{xbps-rindex} indexes is the absolute path it documents: a file the
manager is handed is a path from the root, whatever directory the task was
started in."
  (if (string-prefix? "/" path)
    path
    (format #f "~a/~a" (getcwd) path)))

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

(define (collection-xbps-package-name file)
  "Return the name of the package the xbps archive at @var{file} is.

xbps names an archive @file{<name>-<version>_<revision>.<arch>.xbps}; a
package name may hold hyphens and a version may not, so the name is what precedes
the last @code{-<digit>}."
  (let* ((base (basename-of file))
         (match (regexp-exec (make-regexp "^(.*)-[0-9][^/]*\\.xbps$") base)))
    (or (and match (match:substring match 1))
      (error "collection-xbps-package-name: not an xbps archive:" file))))

(define (collection-index-argv files)
  "Return the argument vector that indexes @var{files} into a local repository.

@command{xbps-install} takes a package name and looks it up in a repository:
handed the path of an archive it answers `not found in repository pool'.  So the
archives are indexed beside themselves first - which is what makes that directory
a repository the install can name - and installed from it by name."
  (append (list "xbps-rindex" "-a" "-f")
          (map collection-absolute-path files)))

(define (collection-install-argv manager files)
  "Return the argument vector that installs the local packages @var{files}.

@code{sudo} is an argument rather than the beginning of a shell line, and every
file is one argument, the way every installer in this tree is handed a vector.
@command{apt-get} is told not to reach for the network by naming the files
themselves as absolute paths rather than package names, and @command{xbps-install}
installs by name from the repository `collection-index-argv' indexed them into."
  (case manager
    [(apt) (append (list "sudo" "apt-get" "install" "--yes")
                   (map collection-absolute-path files))]
    [(xbps)
     (unless (pair? files)
       (error "collection-install-argv: no packages to install"))
     (append (list "sudo" "xbps-install" "--yes"
                   (format #f "--repository=~a"
                           (collection-absolute-path (dirname (car files)))))
             (delete-duplicates (map collection-xbps-package-name files)
                                equal?))]
    [else (error "collection-install-argv: unknown manager:" manager)]))

(define (install-collection)
  "Install the collection's programs from the packages built here.

It refuses when nothing has been built, and names the task that builds it: the
packages are this repository's, not the distribution's, and a machine that has
not run `maak xbps-build' or `maak deb-build' has nothing to install.  What it
installs is every program in @code{collection-desktop-names} - the bar, the
cards, the notification daemon, the launcher, the night light, the lock screen,
the wallpaper engine, Lambdock and the command line tools - plus the libraries
the machine has no package of its own for, from whichever of the two managers
this machine has.

A program that was never built is named before the install and is an error after
it, while everything that was built is installed: a build that stopped on one
package leaves a directory that installs perfectly well, and success over a
desktop missing its bar is the failure this task exists to report."
  (let* ((manager (collection-manager))
         (directory (case manager
                      [(apt) "dist/deb"]
                      [(xbps) "dist/xbps"]
                      [else #f]))
         (task (case manager
                 [(apt) "maak deb-build"]
                 [(xbps) "maak xbps-build"]
                 [else #f]))
         (files (and manager
                  (collection-files-for-desktop
                   (collection-built-files manager)
                   #:manager manager))))
    (cond
      [(not manager)
       (error (string-append "no package manager this tree packages for:"
                             " install xbps on Void, or apt on Debian"))]
      [(null? files)
       (error (format #f "nothing built in ~a: run ~a first" directory task))]
      [else
        (let ((missing (collection-missing-for-desktop files)))
          (report-missing-for-desktop missing directory task)
          (format #t "installing ~a with ~a\n"
                  (string-join (map basename-of files) " ")
                  manager)
          (when (eq? manager 'xbps)
            (unless (zero? (apply system* (collection-index-argv files)))
              (error "indexing the collection's packages failed")))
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

(define (debian-current-archive name version)
  "Return the .deb @var{name} at @var{version} already in `dist/deb', or @code{#f}.

The same question the Void build asks of its own archives, asked of `dpkg-buildpackage`'s
naming: @file{<name>_<version>-<revision>_<arch>.deb}, so the prefix is the package
and the release and the rest is the packaging revision and the architecture.
  "
  (let ((prefix (format #f "~a_~a-" name version)))
    (and (file-exists? debian-build-directory)
      (let ((match (find (lambda (candidate)
                           (and (string-prefix? prefix candidate)
                             (string-suffix? ".deb" candidate)))
                         (sort (scandir debian-build-directory
                                        (lambda (candidate)
                                          (not (member candidate '("." "..")))))
                               string<?))))
        (and match (format #f "~a/~a" debian-build-directory match))))))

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
    ;; The same cache the Void build shares: `dpkg-buildpackage' inherits the
    ;; environment, the rules hand it to cargo, and cargo hands the compiler to
    ;; sccache.  The binary is the pinned one, so a Debian machine needs no
    ;; package of its own - and `(collection-sccache? #f)' is no cache at all.
    (let ((sccache (install-sccache!)))
      (dynamic-wind
        (lambda ()
          (when sccache
            (setenv "RUSTC_WRAPPER" sccache)
            (setenv "SCCACHE_DIR"
                    (format #f "~a/cache" (collection-sccache-directory)))))
        (lambda ()
          (in-directory work
                        (lambda ()
                          (run-step "dpkg-buildpackage" (debian-build-argv)))))
        (lambda ()
          (when sccache
            (setenv "RUSTC_WRAPPER" #f)
            (setenv "SCCACHE_DIR" #f)))))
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
  (let* ((packages (filter (compose collection-debian-package?
                                    collection-package-name)
                           (collection-packages)))
         (done (filter (lambda (package)
                         (debian-current-archive (collection-package-name package)
                                                 (collection-package-version package)))
                       packages))
         (pending (remove (lambda (package)
                            (debian-current-archive (collection-package-name package)
                                                    (collection-package-version package)))
                          packages)))
    (for-each (lambda (package)
                (format #t "~a ~a (up to date, ~a)\n"
                        (collection-package-name package)
                        (collection-package-version package)
                        (basename-of (debian-current-archive
                                      (collection-package-name package)
                                      (collection-package-version package)))))
              done)
    (build-each (map (lambda (package)
                       (cons (collection-package-name package)
                             (lambda () (build-deb package))))
                     pending))
    (format #t "~a: ~a built, ~a already there\n"
            debian-build-directory (length pending) (length done)))
  (format #t "\nthe packages are in ~a\n" debian-build-directory))

;; ===========================================
;; Building the Void packages
;; ===========================================

(define collection-void-checkout
  (make-parameter "dist/void-packages"))

(define collection-xbps-directory
  (make-parameter "dist/xbps"))

;; The static xbps this tree keeps beside the image build: `build-rootfs.sh' puts
;; it on its own PATH and so does this build, for the same reason - a host that
;; is not Void carries none of these tools, and both need xbps, the image build
;; to install packages into a target and this one to make the chroot a package is
;; built in.
(define collection-xbps-static-directory
  (make-parameter "dist/image/xbps-static/usr/bin"))

;; ===========================================
;; sccache: the Rust objects, shared
;; ===========================================

;; `hostdir/cargo' already shares the crate *sources* - `xbps-src' points every
;; Rust build at it - and what it cannot share is the compiled objects: cargo keys
;; them by crate, features and target, so two programs that use the same gtk4 crate
;; compile it twice.  sccache is the tool that can share them, and Void carries no
;; package of it, so the tree pins the static release the project publishes and
;; puts it where every chroot can reach it: @file{/host/tools/sccache}.
(define collection-sccache?
  (make-parameter #t))

(define collection-sccache-version
  (make-parameter (version-of 'sccache)))

(define (collection-sccache-archive)
  "Return the URL of the pinned sccache release, a static musl build."
  (format #f "https://github.com/mozilla/sccache/releases/download\
/v~a/sccache-v~a-x86_64-unknown-linux-musl.tar.gz"
          (collection-sccache-version) (collection-sccache-version)))

;; Measured from the archive that URL served, twice, from two downloads that
;; agreed.  A dependency is a security decision: this one is pinned by version and
;; by digest, and the digest is what is checked before anything is unpacked.
(define collection-sccache-checksum
  (make-parameter
   "178e37c0b0d48f8f95f72b6ea9e1f2c1327be93822dc98de36d25c851dc65c80"))

;; Where the binary goes: the checkout's host dir, which is bind-mounted at
;; @file{/host} inside every build, so the paths below are the chroot's.
;; The binary is the host's, not the Void checkout's: the Debian build runs
;; `dpkg-buildpackage' on this machine and wants the same cache, so it lives in
;; `dist/' and the Void checkout gets a copy where its chroots can see it.
(define collection-sccache-directory
  (make-parameter "dist/sccache"))

(define collection-sccache-tools-directory
  (make-parameter "hostdir/tools"))

(define (sccache-binary-path)
  "Return the pinned sccache binary on this host."
  (format #f "~a/~a/~a/sccache" (collection-sccache-directory)
          (collection-sccache-version) "x86_64"))

(define (sccache-chroot-path)
  "Return where the Void checkout's builds see that binary, on the host."
  (format #f "~a/~a/sccache" (collection-void-checkout)
          (collection-sccache-tools-directory)))

(define (void-template-names)
  "Return the packages `packaging/void' holds a template for, sorted."
  (map (compose basename dirname) (template-paths)))

(define (void-template-field name field)
  "Return what @var{name}'s Void template assigns to @var{field}, or @code{#f}."
  (let ((entry (assoc field (template-fields (slurp (collection-template-path name))))))
    (and entry (cdr entry))))

;; A step is the directory to run in and the argv to run there, so the order of
;; the build is a list a case reads instead of a script it has to believe.  `#f'
;; as the directory is the one this build was started in.
(define (xbps-step directory argv)
  "Return one step of the Void build: where it runs, and what it runs."
  (cons directory argv))

(define (xbps-step-directory step)
  "Return the directory step @var{step} runs in, or @code{#f}."
  (car step))

(define (xbps-step-argv step)
  "Return the argv step @var{step} runs."
  (cdr step))

(define (xbps-run step)
  "Run one step, and answer its exit status.

No shell: the package name and the paths are arguments, and the line this build
used to render was one a shell read back."
  (let ((directory (xbps-step-directory step)))
    (if directory
      (in-directory directory (lambda () (apply system* (xbps-step-argv step))))
      (apply system* (xbps-step-argv step)))))

(define (xbps-copy-steps name)
  "Return the steps that put @var{name}'s template in the checkout to build.

It is the copy that is built: `xbps-src' reads `srcpkgs/<name>/template', and a
checkout that still held one from an earlier run would build that instead of the
recipe this repository carries.
  "
  (let ((target (format #f "~a/srcpkgs/~a" (collection-void-checkout) name)))
    (list (xbps-step #f (list "install" "-d" target))
          (xbps-step #f (list "cp" (collection-template-path name)
                              (format #f "~a/template" target))))))

(define (xbps-bootstrap-steps)
  "Return the step that makes the masterdir, or nothing when it is already there.

The masterdir is the chroot every build happens in - a base Void with the
compilers.  Making it downloads a few hundred megabytes, so it is made once and
reused, and a build after the first one starts with the packages.
  "
  (if (file-exists? (format #f "~a/masterdir" (collection-void-checkout)))
    '()
    (list (xbps-step (collection-void-checkout)
                     (list "./xbps-src" "binary-bootstrap")))))

(define (xbps-build-step name)
  "Return the step that builds @var{name}.

One package per invocation: `xbps-src pkg a b c' builds `a' and reads the next
word as `a''s build profile, which is the bug that made the batch a loop rather
than one command.
  "
  (xbps-step (collection-void-checkout) (list "./xbps-src" "pkg" name)))

(define (xbps-built-archive name)
  "Return the archive the build of @var{name} left, or @code{#f}.

The archive @var{name}'s template names, not the last one in the directory: a
shell glob sorts by name, and @code{balkr-0.8.7} sorts after @code{balkr-0.12.0},
so taking the last archive shipped the bar from an older release on every medium
built after the bump.
  "
  (let* ((version (void-template-field name "version"))
         (revision (or (void-template-field name "revision") "1"))
         (binpkgs (format #f "~a/hostdir/binpkgs" (collection-void-checkout)))
         (prefix (format #f "~a-~a_~a." name version revision)))
    (and version
      (file-exists? binpkgs)
      (let ((match (find (lambda (candidate)
                           (and (string-prefix? prefix candidate)
                             (string-suffix? ".xbps" candidate)))
                         (sort (scandir binpkgs
                                        (lambda (candidate)
                                          (not (member candidate '("." "..")))))
                               string<?))))
        (and match (format #f "~a/~a" binpkgs match))))))

(define (xbps-current-archive name)
  "Return the archive @var{name} already has in the output directory, or @code{#f}.

Already built means the exact release the template names - version and
revision both - sitting where `maak install-collection' reads from.  A build that
re-makes what is already there is the whole cost of this task paid for nothing: the
collection is thirty packages and a change to one of them used to rebuild
thirty.

The directory is the output one and not @file{hostdir/binpkgs}, because the output
is the set a medium carries and the set this task promises is whole."
  (let* ((version (void-template-field name "version"))
         (revision (or (void-template-field name "revision") "1"))
         (directory (collection-xbps-directory))
         (prefix (format #f "~a-~a_~a." name version revision)))
    (and version
      (file-exists? directory)
      (let ((match (find (lambda (candidate)
                           (and (string-prefix? prefix candidate)
                             (string-suffix? ".xbps" candidate)))
                         (sort (scandir directory
                                        (lambda (candidate)
                                          (not (member candidate '("." "..")))))
                               string<?))))
        (and match (format #f "~a/~a" directory match))))))

;; The one cache `xbps-src' shares across every package it builds: a directory on
;; the host, bind-mounted into each chroot, that holds the compiled objects of
;; every C file every package compiled before.  Rust's own is already shared -
;; `CARGO_HOME' is @file{/host/cargo} in every build, which is
;; @file{hostdir/cargo} here - so the crate index and its downloads are paid for
;; once.  Turning this on is one line in the checkout's @file{etc/conf}, and the
;; checkout is a directory this task owns.
(define (xbps-ccache-conf!)
  "Write the checkout's @file{etc/conf}: the mirror, and shared ccache.

Appending is what @command{xbps-src} documents: @file{etc/conf} is shell it
sources, so a line is the whole change.  Two assignments are the tree's, and
both come from values the tree holds rather than from whatever was written
first - @code{XBPS_MIRROR}, which is @code{heks-linux-void-mirror}, the same one
setting the images' repository follows, and @code{XBPS_CCACHE}, the cache the
checkout shares.  A checkout that already names @code{XBPS_CCACHE} with another
value keeps it: a machine that turned the cache off on purpose is a machine
whose choice this is not.

The two lines are rewritten in one place and in one order, so a second build
writes the bytes the first one did: a file rewritten on every run is a file an
audit reports as drift."
  (let* ((conf (format #f "~a/etc/conf" (collection-void-checkout)))
         (text (if (file-exists? conf)
                 (call-with-input-file conf get-string-all)
                 ""))
         (lines (string-split text #\newline))
         (body (if (and (pair? lines) (string-null? (last lines)))
                 (drop-right lines 1)
                 lines))
         (ours? (lambda (existing)
                  (or (string-prefix? "XBPS_MIRROR=" existing)
                    (string-prefix? "XBPS_CCACHE=" existing))))
         (kept (remove ours? body))
         (cache (or (find (lambda (existing)
                            (string-prefix? "XBPS_CCACHE=" existing))
                          body)
                  "XBPS_CCACHE=yes"))
         (written (string-append
                   (string-join
                    (append kept
                            (list (format #f "XBPS_MIRROR=~a"
                                          (heks-linux-void-mirror))
                                  cache))
                    "\n")
                   "\n")))
    (unless (string=? text written)
      (ensure-directory-tree! (dirname conf))
      (call-with-output-file conf
                             (lambda (port) (display written port)))
      (format #t "==> mirror: ~a\n==> ccache: ~a/hostdir/ccache\n"
              (heks-linux-void-mirror)
              (collection-void-checkout))))
  #t)

(define (install-sccache!)
  "Fetch and verify the pinned sccache into the checkout's host dir, once.

A binary that is already there is not fetched again: the version is a pin, and a
machine that built the collection yesterday has the same one today.  The archive is
downloaded to the checkout's distfiles, its digest checked against the pinned one
before anything is unpacked, and the binary moved into @file{hostdir/tools}, which
is @file{/host/tools} inside every build.

Returns the path, or @code{#f} when the machine asked for no sccache."
  (if (collection-sccache?)
    (let* ((binary (sccache-binary-path))
           (directory (dirname binary))
           (archive (format #f "~a/sources/sccache-~a.tar.gz"
                            (collection-sccache-directory)
                            (collection-sccache-version))))
      (cond
        [(file-exists? binary) binary]
        [else
          (ensure-directory-tree! directory)
          (ensure-directory-tree! (dirname archive))
          (unless (file-exists? archive)
            (run-step "curl" (list "-fL" "--retry" "3" "--output" archive
                                   (collection-sccache-archive))))
          (let ((sum (command-output (list "sha256sum" archive))))
            (unless (and sum
                      (string-prefix? (collection-sccache-checksum) sum))
              (error (format #f "sccache: ~a does not have the pinned digest~
~aexpected ~a"
                             archive (collection-sccache-checksum)
                             (or sum "no digest")))))
          (run-step "tar" (list "xf" archive "-C" directory "--strip-components"
                                "1" (format #f "sccache-v~a-x86_64-unknown-linux-musl/sccache"
                                            (collection-sccache-version))
                                "--no-same-owner"))
          (chmod binary #o755)
          (format #t "==> sccache: ~a pinned, at ~a\n"
                  (collection-sccache-version) binary)
          binary]))
    #f))

(define (xbps-sccache!)
  "Put the pinned sccache where the Void checkout's chroots see it.

@file{hostdir/tools} is bind-mounted at @file{/host} inside every build, so the
copy there is the file @file{/host/tools/sccache} the helper exports.  Copied
rather than linked: the chroot resolves the binary by that path and a host link can
point outside it.

Returns the path inside the checkout, or @code{#f} when sccache is off."
  (let ((binary (install-sccache!)))
    (and binary
      (let ((target (sccache-chroot-path)))
        (unless (file-exists? target)
          (ensure-directory-tree! (dirname target))
          (run-step "cp" (list binary target)))
        (chmod target #o755)
        target))))

(define (xbps-sccache-helper!)
  "Teach the checkout's Rust builds to share their compiled objects through sccache.

The line goes into @file{common/build-helper/rust.sh}, which every package with
`build_style=cargo' sources inside its chroot - one file, so no template gains a
line and a package that arrives later is covered too.  Appending is guarded by the
marker below, and the block does nothing when the binary is not there, so a machine
that turned sccache off builds exactly as it did before."
  (if (or (not (collection-sccache?))
        (not (file-exists? (format #f "~a/common/build-helper/rust.sh"
                                   (collection-void-checkout)))))
    #t
    (let ((helper (format #f "~a/common/build-helper/rust.sh"
                          (collection-void-checkout))))
      (when (file-exists? helper)
        (let ((text (call-with-input-file helper get-string-all)))
          (unless (string-contains text "heks-linux: sccache")
            (call-with-output-file helper
                                   (lambda (port)
                                     (display text port)
                                     (display "

# heks-linux: sccache, the pinned static binary the host fetched into
# /host/tools.  The cache lives on the host dir, so it survives the chroot and is
# shared by every package - which is the whole point: two programs that use the
# same crate compile it once.
if [ -x /host/tools/sccache ]; then
	export RUSTC_WRAPPER=/host/tools/sccache
	export SCCACHE_DIR=/host/sccache
	export SCCACHE_CACHE_SIZE=${SCCACHE_CACHE_SIZE:-20G}
fi
" port)))))
        helper))))

(define (xbps-static-path!)
  "Put the static xbps this tree keeps on @env{PATH}.

A host that is not Void carries none of these tools, and both this build and the
image's need xbps: the image's to install packages into a target, this one to
make the chroot a package is built in.
  "
  (let ((static (format #f "~a/~a" (getcwd) (collection-xbps-static-directory))))
    (when (file-exists? static)
      (setenv "PATH" (format #f "~a:~a" static (getenv "PATH"))))))

(define* (build-xbps #:key (names (void-template-names)))
  "Build every package in `packaging/void' into `dist/xbps'.

The templates - every program in `collection-desktop-names', the Guile libraries
they need and Maak - are copied into the void-packages checkout at
`dist/void-packages', a masterdir is bootstrapped the first time, and
`xbps-src pkg' builds them.  What comes out is copied to `dist/xbps', which is
what `maak install-collection' installs and where `maak image' looks: an image
built after this build carries the shell, the dock, the keyboard window and the
task runner on the medium, and in the system the medium installs, instead of
fetching them from a store once the disk is written.

xbps-src is Void's build system and refuses to run as root, so this asks for no
password: it bootstraps and builds as the user who ran it, inside the namespace
`xbps-src` makes for the chroot.  What it does need is xbps on the host, which a
machine that is not Void does not carry - see `xbps-static-path!`.  A host with
no checkout is told which one to make rather than failing inside the build, and
one where the namespace cannot be made is told by `xbps-src` itself, in its own
words, at its first step.

`dist/xbps' is replaced rather than added to, so a package the collection no
longer builds is not one a medium built here carries, whatever an older build
left behind.  A package that fails is one package's failure and not the batch's
- every package is attempted and the summary names the ones that did not - but a
batch with a failure in it leaves the set where it was: a set missing a program
is a medium that installs a desktop without it."
  (unless (file-exists? (format #f "~a/xbps-src" (collection-void-checkout)))
    (error (format #f "xbps-src is not here. Fetch it with:
    git clone --depth 1 https://github.com/void-linux/void-packages ~a

then run again - `maak xbps-build', or `maak image', which runs it for you; the
first build bootstraps the masterdir beside the checkout and takes a while."
                   (collection-void-checkout))))
  (xbps-static-path!)
  (let* ((wanted (if (null? names) (void-template-names) names))
         (unknown (remove (lambda (name) (member name (void-template-names)))
                          wanted)))
    (unless (null? unknown)
      (error (format #f "not a package in packaging/void: ~a"
                     (string-join unknown " "))))
    (xbps-ccache-conf!)
    (xbps-sccache!)
    (xbps-sccache-helper!)
    (let* ((full? (null? (remove (lambda (name) (member name wanted))
                                 (void-template-names))))
           (done (filter xbps-current-archive wanted))
           (pending (remove xbps-current-archive wanted)))
      (for-each (lambda (name)
                  (format #t "==> ~a (up to date, ~a)\n" name
                          (basename (xbps-current-archive name))))
                done)
      (when (pair? pending)
        (for-each (lambda (name)
                    (format #t "==> ~a\n" name)
                    (for-each xbps-run (xbps-copy-steps name)))
                  pending)
        (for-each xbps-run (xbps-bootstrap-steps))
        (let* ((failed (filter-map (lambda (name)
                                     (format #t "==> ~a\n" name)
                                     (and (not (zero? (xbps-run (xbps-build-step name))))
                                       name))
                                   pending))
               (built (remove (lambda (name) (member name failed)) pending))
               ;; Every archive is found before anything is written, so a
               ;; package the build left nothing for stops the collection while
               ;; the last set is still whole.
               (archives (map (lambda (name)
                                (or (xbps-built-archive name)
                                  (error (format #f "~a was not built: nothing in ~a/binpkgs"
                                                 name
                                                 (format #f "~a/hostdir"
                                                         (collection-void-checkout))))))
                              built)))
          (run-step "install" (list "-d" (collection-xbps-directory)))
          ;; What is stale is an archive no template names any more - an older
          ;; release of a package, or one this tree stopped building.  The rest
          ;; of the set stays: a rebuild of one package is not a reason to copy
          ;; twenty-nine archives again.  A package that failed keeps the
          ;; archive it had, because an older release is still a program that
          ;; runs and a set nobody can install is worse than an older set.
          (let* ((keepers (append (filter-map xbps-current-archive
                                              (void-template-names))
                                  (map (lambda (name) (format #f "~a-" name))
                                       failed)))
                 (ours (map (lambda (name) (format #f "~a-" name)) wanted))
                 (stale (remove (lambda (candidate)
                                  (or (member (format #f "~a/~a"
                                                      (collection-xbps-directory)
                                                      candidate)
                                              keepers)
                                    (any (lambda (name)
                                           (string-prefix? (format #f "~a-" name)
                                                           candidate))
                                         failed)))
                                (filter (lambda (candidate)
                                          (and (string-suffix? ".xbps" candidate)
                                            ;; An older release of a package this
                                            ;; build was asked about.  A build of
                                            ;; one package does not touch the
                                            ;; others' archives - the set
                                            ;; `install-collection' reads stays
                                            ;; whole - and a build of the whole
                                            ;; collection also drops a package
                                            ;; this tree stopped shipping.
                                            (or (any (lambda (prefix)
                                                       (string-prefix? prefix candidate))
                                                     ours)
                                              (and full?
                                                (not (any (lambda (name)
                                                            (string-prefix?
                                                             (format #f "~a-" name)
                                                             candidate))
                                                          (void-template-names)))))))
                                        (scandir (collection-xbps-directory)
                                                 (lambda (candidate)
                                                   (not (member candidate '("." "..")))))))))
            (when (pair? stale)
              (run-step "rm" (cons "-f" (map (lambda (candidate)
                                               (format #f "~a/~a"
                                                       (collection-xbps-directory)
                                                       candidate))
                                             stale)))))
          (for-each (lambda (archive)
                      (run-step "cp" (list archive (collection-xbps-directory)))
                      (format #t "built ~a/~a\n"
                              (collection-xbps-directory)
                              (basename archive)))
                    archives)
          ;; What built is copied even when something did not: a failure costs
          ;; that package and not the half hour the others took, and the next
          ;; run builds only what is left.
          (unless (null? failed)
            (error (format #f "these packages did not build: ~a
the other ~a are in ~a: fix ~a and run this again, and only ~a is built again"
                           (string-join failed " ")
                           (length built)
                           (collection-xbps-directory)
                           (string-join failed " ")
                           (string-join failed " "))))))
      (format #t "~a: ~a built, ~a already there\n"
              (collection-xbps-directory) (length pending) (length done))
      (format #t "the packages are in ~a: an image built from here carries them\n"
              (collection-xbps-directory)))))
