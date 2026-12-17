;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; GNU Emacs, built from its own master branch, as one command.
;;
;; The editor this desktop is built around is the newest Emacs there is, not
;; the release a distribution packaged: native compilation, tree-sitter, and the
;; pure GTK build that talks to the compositor without Xwayland are features
;; that arrive in master first, and an Emacs is a thing a person rebuilds on
;; purpose rather than a package that appears behind them.  So the tree carries
;; the recipe instead of a pin: the source is the GitHub mirror of Emacs' master,
;; the configure line is written down here, and everything else - the
;; dependencies, the build directory, the prefix - is a parameter.
;;
;; The recipe itself is @code{(heks-linux emacs-build)}'s, as a program: what
;; this module renders is the launcher that finds an interpreter for it and
;; carries the settings the program cannot read.  The installed file is still
;; @file{heks-emacs-build}, still run with one verb, and it no longer contains a
;; line of shell to be quoted.
;;
;; It installs to @file{/usr/local}, which is how the built editor wins over a
;; distribution's @command{/usr/bin/emacs} without touching either: nothing in
;; @file{/usr} is removed, @code{make uninstall} puts the machine back, and
;; @command{which emacs} answers the build.  A machine with the distribution's
;; copy installed as well keeps it as the fallback for the hour the rebuild
;; takes.
;;
;; What the recipe refuses to do: it does not patch Emacs, it does not keep a
;; branch of its own, and it does not decide which commit is new - the branch is
;; @code{master} and a rebuild is a fetch of it.  A person who wants a specific
;; commit builds it in the tree the recipe leaves behind.

;;; Code:

(define-module (heks-linux emacs)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux prelude)
  #:export (emacs-source-url
            emacs-build-dir
            emacs-prefix
            emacs-native-compilation
            emacs-configure-flags
            emacs-void-build-packages
            emacs-void-runtime-packages
            emacs-debian-build-packages
            emacs-build-script-filename
            emacs-build-script
            emacs-build-script-path
            install-emacs-build-script
            emacs-action
            emacs-command))

;; The mirror on GitHub, not savannah: it is the same master - savannah pushes to
;; it, and the branch a build fetches is the one the maintainers write - served by
;; a forge that answers a shallow clone in seconds and does not stop answering at
;; all.  `heks-install' already clones this one for the machine that builds the
;; editor after it has installed the desktop, so the two paths fetch one source
;; rather than two.
(define emacs-source-url
  (make-parameter "https://github.com/emacs-mirror/emacs.git"))

;; Where the build happens.  It is a checkout a person keeps: `make uninstall'
;; needs the tree it installed from, and a rebuild that has the tree already is
;; a fetch and a compile rather than a cold clone.  The images build in a
;; throwaway directory instead - see `emacs-build-script'.
(define emacs-build-dir
  (make-parameter (format #f "~a/Hacking/emacs-master"
                          (or (getenv "HOME") "/tmp"))))

(define emacs-prefix
  (make-parameter "/usr/local"))

;; Ahead-of-time native compilation, which is the flag that turns Emacs Lisp
;; into machine code at build time: the editor starts with compiled packages
;; instead of compiling them the first time a person opens a file.
(define emacs-native-compilation
  (make-parameter "aot"))

(define (emacs-configure-flags)
  "Return the @command{configure} arguments this tree builds Emacs with.

The list is the desktop's, not Emacs' defaults: @code{--with-pgtk} is the pure
GTK build, which is what a Wayland session wants - without it Emacs is an X
client behind Xwayland and looks it; @code{--with-tree-sitter} is the parser that
makes structural editing and folding work; @code{--with-native-compilation}
compiles the Lisp ahead of time; and the three libraries below are the ones a
modern desktop already has.

@code{--with-mailutils} is not here: it needs GNU Mailutils' @command{movemail},
which Void does not package, and @command{configure} stops rather than skipping a
feature it was asked for.  The recipe asks for it only where the program exists,
so a machine with Mailutils gets the rmail back end and one without gets the
built-in."
  (list (format #f "--prefix=~a" (emacs-prefix))
        (format #f "--with-native-compilation=~a" (emacs-native-compilation))
        "--with-tree-sitter"
        "--with-pgtk"
        "--with-dbus"
        "--with-imagemagick"
        "--with-json"
        "--with-xml2"
        "--with-harfbuzz"
        "--with-sqlite3"
        "--with-gnutls"))

;; The packages the build reads, per distribution, as the distributions spell
;; them.  Every name was checked against that distribution's own index: Void's
;; repodata and Debian's trixie archive.  libgccjit is the one worth naming
;; twice: the editor needs it at run time for the native compilation it was built
;; with, so the -devel package is a build dependency and the library is not.
;;
;; ImageMagick is the one name the two indexes spell differently in kind, not
;; just in prefix: Void splits it three ways - `ImageMagick' is the command line,
;; `libmagick' the libraries and `libmagick-devel' the headers and
;; MagickWand-config that `--with-imagemagick' looks for - while Debian's
;; `libmagickwand-dev' is the whole of it.  Asking Void for `ImageMagick-devel'
;; is asking for a package it has never carried, and xbps stops the install
;; rather than skipping the name, so the editor's build failed on it before
;; anything was compiled.
(define emacs-void-build-packages
  (make-parameter
   '("base-devel" "gcc" "make" "autoconf" "automake" "texinfo" "pkg-config"
     "git" "libgccjit-devel" "tree-sitter-devel" "gtk+3-devel" "librsvg-devel"
     "sqlite-devel" "gnutls-devel" "dbus-devel" "libmagick-devel"
     "libxml2-devel" "jansson-devel" "harfbuzz-devel" "ncurses-devel")))

;; What the built editor links at run time, in Void's names: one package per
;; `-devel' package the build asked for.  No package depends on them - the
;; editor is not a Void package, so nothing in xbps' database says it needs
;; `libgccjit' or `tree-sitter' - and that is what makes them the image's own
;; list's business: `heks-emacs-build clean' removes the build dependencies
;; recursively, so a library installed only for a `-devel' package is an orphan
;; to xbps, and an orphan is what `xbps-remove -R' takes.  A package installed
;; *by name* it leaves alone, and the image's list is where a name makes it one.
;;
;; The Debian medium names its build packages from (heks-linux image debian) and
;; does not list the editor's runtime libraries yet, which is why the recipe's
;; clean is one transaction on Void and one name at a time on Debian.
(define emacs-void-runtime-packages
  (make-parameter
   '("libgccjit" "tree-sitter" "gtk+3" "librsvg" "sqlite" "gnutls"
     "dbus-libs" "libmagick" "libxml2" "jansson" "libharfbuzz"
     "ncurses-libs")))

(define emacs-debian-build-packages
  (make-parameter
   '("build-essential" "autoconf" "automake" "texinfo" "pkg-config" "git"
     "libgccjit-14-dev" "libtree-sitter-dev" "libgtk-3-dev" "librsvg2-dev"
     "libsqlite3-dev" "libgnutls28-dev" "libdbus-1-dev" "libmagickwand-dev"
     "libxml2-dev" "libjansson-dev" "libharfbuzz-dev" "libncurses-dev"
     "mailutils")))

(define emacs-build-script-filename
  (make-parameter "heks-emacs-build"))

(define (emacs-command)
  "Return the command that runs the built editor.

@command{emacs} is the built one when @file{/usr/local/bin} comes first on
@env{PATH}, which it does in a Heks session; the full path is what a script or a
keybinding should spell when it wants no doubt."
  (format #f "~a/bin/emacs" (emacs-prefix)))

(define* (emacs-build-script #:key (dir (emacs-build-dir)) (keep-source? #t)
                             (target 'any) (keep '()))
  "Return @file{heks-emacs-build}: the launcher of the Emacs recipe, as shell.

The recipe is @code{(heks-linux emacs-build)}'s, and the settings it cannot read
travel in the launcher's one expression - the source directory, the prefix, the
repository, the distribution this render is for, the packages the caller keeps and
the configure line.  Three callers run the same file: a person on their own
machine, the image's configuration phase inside its chroot, and the Debian
medium's hook.

One argument says what to do with it:

@itemize
@item @code{build} - dependencies, clone (or fetch) master, configure, compile,
  install.  The cold path, and the one a machine with no Emacs takes.
@item @code{rebuild} - what a person runs a week later: fetch master, clean,
  compile, install.  It clones first when the tree is gone, so it is also the
  path back from a wiped directory.
@item @code{reinstall} - @command{make install} again from the tree that is
  there, which is what fixes an editor whose files were painted over by a
  distribution upgrade.
@item @code{uninstall} - @command{make uninstall}, which is the rollback: the
  distribution's Emacs, if there is one, is untouched and is the one that answers
  next.
@item @code{clean} - the build dependencies go and the source tree goes, for an
  image that should not carry a compiler.  The installed editor stays: it is the
  one thing in the build that is not a build artefact.  A tree the caller mounts
  in - the image's cache, which is what turns a rebuild into an incremental
  @command{make} - is left where it is: the medium never had it.
@item @code{status} - where the editor is and what version it says it is.
@end itemize

@var{target} is the distribution the launcher is rendered for: @code{'void}
installs the dependencies with xbps, @code{'debian} with apt, and @code{'any}
- a person's own machine - asks the one that is there.  The images render their
own, because a medium should not start a package manager it does not carry.

@var{keep-source?} is @code{#f} for the images, whose build directory is a
throwaway under @file{/var/tmp}: a checkout of Emacs is bigger than the editor
and nothing on a medium rebuilds from it.

@var{keep} is the packages the *caller* carries for reasons of its own, and
@code{clean} leaves them alone.  An image declares tools of its own -
@command{git} clones the checkouts the phase after the editor names,
@command{guile} renders the desktop - and the recipe runs on that image, so the
clean is the build list without those names: a clean that took @command{git}
stopped a medium's build with @code{git: command not found} one phase later.

@example
(emacs-build-script #:target 'debian #:keep '(\"git\"))
@end example"
  (unless (memq target '(void debian any))
    (error "emacs-build-script: no recipe for this target:" target))
  (let ((source (if keep-source?
                  dir
                  (format #f "/var/tmp/~a" (emacs-build-script-filename)))))
    (machine-launcher
     (emacs-build-script-filename)
     "heks-linux emacs-build"
     #:form
     (format #f "(emacs-build-main (command-line) #:source ~s #:prefix ~s \
#:url ~s #:target '~a #:keep '~s #:flags '~s \
#:void-packages '~s #:debian-packages '~s)"
             source
             (emacs-prefix)
             (emacs-source-url)
             target
             keep
             (emacs-configure-flags)
             (emacs-void-build-packages)
             (emacs-debian-build-packages)))))

(define (emacs-build-script-path)
  "Return the path the launcher is installed at, on a person's machine."
  (format #f "~a/.local/bin/~a"
          (or (getenv "HOME") "/tmp")
          (emacs-build-script-filename)))

(define* (install-emacs-build-script)
  "Write the launcher into the account's @file{~/.local/bin}.

A launcher rather than a task and a half: the recipe is the program the images
run, and a person whose build failed halfway wants one command, not a task runner
they have to ask what it did."
  (let ((path (emacs-build-script-path)))
    (ensure-directory-tree! (dirname path))
    (install-config-file! #:name (emacs-build-script-filename)
                          #:dir (dirname path)
                          #:contents (emacs-build-script)
                          #:perms 493)
    path))

(define (emacs-action action)
  "Install the launcher, run @var{action}, and stop with its exit code.

This is what the tasks call, so that a task and a shell line are the same
recipe: the launcher is written first, which means a build that fails in the
middle leaves the machine with the command that finishes it.  @var{action} is one
of @code{build}, @code{rebuild}, @code{reinstall}, @code{uninstall}, @code{clean}
or @code{status}.  "
  (let ((path (install-emacs-build-script)))
    (exit (status:exit-val (system* "bash" path action)))))

;;; emacs.scm ends here
