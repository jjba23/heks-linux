;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; GNU Emacs, built from its own master branch, as one script.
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
;; It installs to @file{/usr/local}, which is how the built editor wins over a
;; distribution's @command{/usr/bin/emacs} without touching either: nothing in
;; @file{/usr} is removed, @code{make uninstall} puts the machine back, and
;; @command{which emacs} answers the build.  A machine with the distribution's
;; copy installed as well keeps it as the fallback for the hour the rebuild
;; takes.
;;
;; What the script refuses to do: it does not patch Emacs, it does not keep a
;; branch of its own, and it does not decide which commit is new - the branch is
;; @code{master} and a rebuild is a fetch of it.  A person who wants a specific
;; commit builds it in the tree the script leaves behind.

;;; Code:

(define-module (heks-linux emacs)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux prelude)
  ;; The clean step is the build list minus what the caller keeps.
  #:use-module (srfi srfi-1)
  #:export (emacs-source-url
            emacs-build-dir
            emacs-prefix
            emacs-native-compilation
            emacs-configure-flags
            emacs-void-build-packages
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
feature it was asked for.  The script asks for it only where the program exists,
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
  "Return the shell script that builds GNU Emacs, as text.

@var{target} is the distribution the script is rendered for: @code{'void} renders
the xbps branch of the dependency step, @code{'debian} the apt one, and
@code{'any} both, which is what a person's own machine gets - it has one manager
and the script does not know which.  The images render their own: a Debian medium
that carries a script naming @command{xbps-install} is a medium whose build
instructions include a command that machine does not have, even as a branch that
never runs.

The script is the whole recipe in one file because three callers run it: a
person on their own machine, the image's configuration phase inside its chroot,
and the Debian medium's hook.  One argument says what to do with it:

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
  `make` - is left where it is: the medium never had it.
@item @code{status} - where the editor is and what version it says it is.
@end itemize

@var{keep-source?} is @code{#f} for the images, whose build directory is a
throwaway under @file{/var/tmp}: a checkout of Emacs is bigger than the editor
and nothing on a medium rebuilds from it.

@var{keep} is the packages the *caller* carries for reasons of its own, and
@code{clean} leaves them alone.  An image declares tools of its own -
@code{git} clones the checkouts the phase after the editor names, @code{guile}
renders the desktop - and the recipe runs on that image, so the clean is the
build list without those names: a clean that took @code{git} stopped a medium's
build with @code{git: command not found} one phase later.

The dependency step detects the manager rather than being told: a machine has
one, and the two commands are ten words apart.  Both are asked for the runtime
libraries as well as the build ones, because a library a package manager cannot
see is one it will happily remove."
  (let ((url (emacs-source-url))
        (prefix (emacs-prefix)))
    (format #f "#!/bin/bash
# ====== Heks-Linux: GNU Emacs from master ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux emacs) instead.

set -euo pipefail

action=\"${1:-build}\"
src=~s
prefix=~s
url=~s
jobs=\"${JOBS:-$(nproc 2>/dev/null || echo 2)}\"
sudo=\"\"
[ \"$(id -u)\" -eq 0 ] || sudo=\"sudo\"

log() { printf '==> %s\\n' \"$*\" >&2; }

deps() {
~a
}

fetch() {
    if [ -d \"$src/.git\" ]; then
        log 'fetching master'
        git -C \"$src\" fetch --depth 1 origin master
        git -C \"$src\" reset --hard FETCH_HEAD
    else
        log \"cloning master into $src\"
        mkdir -p \"$(dirname \"$src\")\"
        git clone --depth 1 \"$url\" \"$src\"
    fi
}

configure_line() {
    flags=(--prefix=\"$prefix\"
           --with-native-compilation=~a
           --with-tree-sitter
           --with-pgtk
           --with-dbus
           --with-imagemagick
           --with-json
           --with-xml2
           --with-harfbuzz
           --with-sqlite3
           --with-gnutls)
    # Mailutils is Debian's and openSUSE's, not Void's.  Asked for only where
    # the program configure would look for is there, because a configure flag
    # names a requirement rather than a preference.
    command -v movemail >/dev/null 2>&1 && flags+=(--with-mailutils)
    printf '%s\\n' \"${flags[@]}\"
}

build() {
    if [ ! -x \"$src/configure\" ]; then
        log 'generating the configure script (autogen.sh)'
        ( cd \"$src\" && ./autogen.sh )
    fi
    cd \"$src\"
    log \"configuring for $prefix\"
    mapfile -t flags < <(configure_line)
    ./configure \"${flags[@]}\"
    log \"compiling with $jobs jobs: this is the half that takes a while\"
    make -j \"$jobs\"
}

case \"$action\" in
    build)
        deps
        fetch
        build
        log 'installing'
        $sudo make -C \"$src\" install
        \"$prefix/bin/emacs\" --version | head -n 1
        ;;
    rebuild)
        fetch
        [ -f \"$src/Makefile\" ] && make -C \"$src\" clean || true
        build
        log 'installing'
        $sudo make -C \"$src\" install
        \"$prefix/bin/emacs\" --version | head -n 1
        ;;
    reinstall)
        if [ ! -f \"$src/Makefile\" ]; then
            log \"no build tree at $src: run 'build' instead\"
            exit 1
        fi
        $sudo make -C \"$src\" install
        ;;
    uninstall)
        if [ ! -f \"$src/Makefile\" ]; then
            log \"no build tree at $src: nothing to uninstall from\"
            exit 1
        fi
        $sudo make -C \"$src\" uninstall
        log 'the built editor is gone; emacs on PATH is the distribution one, if any'
        ;;
    clean)
        # The build-only packages go, and the runtime libraries stay: a package
        # manager keeps a library another package depends on, but neither knows
        # this editor exists, so a removal that would take libgccjit would take
        # native compilation with it.  No autoremove, and the -devel names only.
~a
        # A caller that keeps the tree across builds hands it over as a mount of
        # its own: the image's cache lives on the host, and deleting it from
        # inside the target would empty the one thing that makes the next build
        # minutes instead of the hour.  The test is the mountpoint rather than a
        # flag, because what the clean has to keep out of the medium is what is
        # not in it twice.
        if mountpoint -q \"$src\" 2>/dev/null; then
            log \"the build tree is kept: $src belongs to the caller, not the medium\"
        else
            rm -rf \"$src\"
        fi
        log 'the build dependencies are gone; the editor stays'
        ;;
    status)
        log \"source:    $src\"
        log \"prefix:    $prefix\"
        log \"on path:   $(command -v emacs || echo 'no emacs on PATH')\"
        \"$prefix/bin/emacs\" --version 2>/dev/null | head -n 1 || true
        ;;
    *)
        printf 'usage: %s [build|rebuild|reinstall|uninstall|clean|status]\\n' \"$0\" >&2
        exit 2
        ;;
esac
"
            ;; The build directory a person keeps, or the throwaway one an image
            ;; builds in: `keep-source?' is the difference and there is no third
            ;; case.
            (if keep-source?
              dir
              (format #f "/var/tmp/~a" (emacs-build-script-filename)))
            prefix url
            ;; The dependency step and the clean step, in the words of the
            ;; manager this render is for.
            (emacs-dependency-shell target)
            (emacs-native-compilation)
            (emacs-clean-shell target #:keep keep))))

(define (emacs-dependency-shell target)
  "Return the body of the script's @code{deps} function for @var{target}."
  (let ((void (string-join (emacs-void-build-packages) " "))
        (debian (string-join (emacs-debian-build-packages) " ")))
    (cond
      [(eq? target 'void)
       (format #f "    # `-S' would be a hash of the mirrors on every call, and y is the
    # one answer a script can give to a question it asked itself.
    $sudo xbps-install -Sy ~a" void)]
      [(eq? target 'debian)
       (format #f "    $sudo apt-get update -qq
    $sudo apt-get install -y --no-install-recommends ~a" debian)]
      [else
        (format #f "    if command -v xbps-install >/dev/null 2>&1; then
        $sudo xbps-install -Sy ~a
    elif command -v apt-get >/dev/null 2>&1; then
        $sudo apt-get update -qq
        $sudo apt-get install -y --no-install-recommends ~a
    else
        log 'no package manager this script knows: install the build dependencies by hand'
    fi" void debian)])))

(define* (emacs-clean-shell target #:key (keep '()))
  "Return the removal lines of the script's @code{clean} verb for @var{target}.

The build-only names, and no autoremove: a -devel package is headers and links
around a library that lives in a package of its own, so removing the first leaves
the second - which is what native compilation needs after the compiler is gone.

@var{keep} is named by the caller and left alone: see
@code{emacs-build-script}'s own @var{keep}.

One name at a time, because a package manager answers a transaction as a whole.
`gnutls-devel' is what `cups-devel' depends on and `dbus-devel' is what
`libglib-devel' depends on, so one call with the whole list was refused -

  ERROR: Transaction aborted due to unresolved dependencies.

- and the medium kept every header the clean was meant to take.  Asked one at a
time, a refusal is that package staying and the rest going."
  (let ((void (string-join
               (lset-difference string=? (emacs-void-build-packages) keep)
               " "))
        (debian (string-join
                 (lset-difference string=? (emacs-debian-build-packages) keep)
                 " ")))
    (cond
      [(eq? target 'void)
       (format #f "        for package in ~a; do
            $sudo xbps-remove -y \"$package\" >/dev/null 2>&1 || true
        done" void)]
      [(eq? target 'debian)
       (format #f "        for package in ~a; do
            $sudo apt-get remove -y \"$package\" >/dev/null 2>&1 || true
        done" debian)]
      [else
        (format #f "        for package in ~a; do
            if command -v xbps-remove >/dev/null 2>&1; then
                $sudo xbps-remove -y \"$package\" >/dev/null 2>&1 || true
            elif command -v apt-get >/dev/null 2>&1; then
                $sudo apt-get remove -y \"$package\" >/dev/null 2>&1 || true
            fi
        done" void)])))

(define (emacs-build-script-path)
  "Return the path the script is installed at, on a person's machine."
  (format #f "~a/.local/bin/~a"
          (or (getenv "HOME") "/tmp")
          (emacs-build-script-filename)))

(define* (install-emacs-build-script)
  "Write the build script into the account's @file{~/.local/bin}.

A script rather than a task and a half: the recipe is the same one the images
run, and a person whose build failed halfway wants the shell line, not a task
runner they have to ask what it did."
  (let ((path (emacs-build-script-path)))
    (ensure-directory-tree! (dirname path))
    (install-config-file! #:name (emacs-build-script-filename)
                          #:dir (dirname path)
                          #:contents (emacs-build-script)
                          #:perms 493)
    path))

(define (emacs-action action)
  "Install the build script, run @var{action}, and stop with its exit code.

This is what the tasks call, so that a task and a shell line are the same
recipe: the script is written first, which means a build that fails in the middle
leaves the machine with the command that finishes it.  @var{action} is one of
@code{build}, @code{rebuild}, @code{reinstall}, @code{uninstall}, @code{clean} or
@code{status}."
  (let ((path (install-emacs-build-script)))
    (exit (status:exit-val (system* "bash" path action)))))

;;; emacs.scm ends here
