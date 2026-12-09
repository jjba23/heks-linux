;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; gtk4-layer-shell, built from upstream into @file{/usr/local}, as one script.
;;
;; Debian 13 (trixie) ships gtk4-layer-shell 1.0.4, and the desktop this tree
;; describes needs two things that release does not have.  Loka's own control
;; file asks for @code{libgtk4-layer-shell-dev (>= 1.2)}, because the session
;; lock it draws through the ext-session-lock protocol is
;; @code{gtk_session_lock_is_supported}, a symbol 1.0.4 does not export: the
;; link is what fails, not the call.  And Bálkr crashes on 1.0.4 under wlroots
;; 0.18, which rejects the layer-surface height of -1 that 1.0.4's configure
;; handler sends - a bug fixed upstream after the release Debian packaged.
;;
;; Neither is the distribution's fault and neither can be fixed from here: a
;; library a program links at run time is not something a configuration file
;; can change.  So this module carries the recipe instead - the tag, the
;; configure line and the verification - and the install into
;; @file{/usr/local} is how the built library wins over @command{/usr/lib}
;; without touching it: @code{pkg-config} cares about a prefix a distribution
;; does not own, the loader reads @file{/usr/local/lib}, and a person who wants
;; Debian's copy back deletes one directory.
;;
;; What the script is not: a patch of the distribution's package (nothing in
;; @file{/usr} is removed), a rebuild on a schedule (the tag is a pin, and a
;; rebuild is a person deciding to run it), or a build that guesses the machine
;; (Debian 13 is the only distribution this workaround was needed on, and the
;; script says so in the packages it names).
;;
;; It is the same shape as @code{(heks-linux emacs)} on purpose: a person's
;; machine, a task and an image all run the rendered script rather than three
;; recipes that drift apart.

;;; Code:

(define-module (heks-linux layer-shell)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux prelude)
  #:export (layer-shell-source-url
            layer-shell-tag
            layer-shell-build-dir
            layer-shell-prefix
            layer-shell-minimum-version
            layer-shell-script-filename
            layer-shell-script-path
            layer-shell-build-script
            layer-shell-action-command
            install-layer-shell-build-script
            layer-shell-action))

;; Upstream's own repository, not a mirror: gtk4-layer-shell has one, it is
;; small, and the tag this module pins is the one its releases are cut from.
(define layer-shell-source-url
  (make-parameter "https://github.com/wmww/gtk4-layer-shell.git"))

;; The pin is a tag and not a branch, which is the difference between this
;; recipe and the editor's: Emacs is built from master because a person wants
;; the newest editor, while this library is a bug fix two programs were written
;; against.  v1.2.0 is the first release carrying the session-lock entry points
;; loka links and the layer-surface fix Bálkr needs under wlroots 0.18, so it is
;; the smallest version that unblocks both.
(define layer-shell-tag
  (make-parameter "v1.2.0"))

;; Where the build happens.  It is a cache and not a checkout a person keeps -
;; unlike the editor's - because there is nothing to rebuild from here: the
;; script fetches the pinned tag again and the meson cache it leaves behind
;; would be the cache of a source tree it just deleted.  The directory is
;; cleaned before every run, so a build that failed halfway leaves no half-built
;; tree for the next one to trip over.
(define layer-shell-build-dir
  (make-parameter (format #f "~a/.cache/heks-linux/gtk4-layer-shell"
                          (or (getenv "HOME") "/tmp"))))

;; @file{/usr/local} is where a hand-built library belongs on a distribution
;; that also has a copy: the loader reads it, no package manager owns it, and
;; @file{/usr/local/lib/pkgconfig} is on the path @command{pkg-config} searches
;; before @file{/usr/lib}.  Installing into @file{/usr} would be the one thing
;; this workaround exists to avoid.
(define layer-shell-prefix
  (make-parameter "/usr/local"))

;; What the two programs need, spelled the way loka's control file spells it.
;; A check against a version instead of a check against an install: a machine
;; that already has 1.0.4 from the distribution answers @command{pkg-config}
;; perfectly well, and would link and then crash.
(define layer-shell-minimum-version
  (make-parameter "1.2"))

;; The name of the script in @file{~/.local/bin}, which is on the session's
;; @env{PATH}: a person who has to finish a build by hand wants a command, not a
;; task runner they have to ask what it did.
(define layer-shell-script-filename
  (make-parameter "heks-layer-shell-build"))

;; Where the script is written.  A parameter rather than a function because the
;; directory is the caller's choice - a task writes it into the account's
;; @file{~/.local/bin}, and a test can point it somewhere it owns - and the
;; default is the place the session already looks for the tree's scripts.
(define layer-shell-script-path
  (make-parameter (format #f "~a/.local/bin/~a"
                          (or (getenv "HOME") "/tmp")
                          (layer-shell-script-filename))))

(define (layer-shell-build-script)
  "Return the shell script that builds gtk4-layer-shell, as text.

The script is the whole recipe in one file because a person's machine, a task
and an image all run it.  One argument says what to do:

@itemize
@item @code{build} - check the tools, clean the scratch tree, clone the pinned
  tag, configure, compile, install into the prefix with @command{sudo}, and
  verify the version.  The cold path.
@item @code{check} - the verification alone: which version of the library is
  installed and whether it is at least @code{layer-shell-minimum-version}.  It
  builds nothing, so a machine that was fixed six months ago can be asked
  whether it still is.
@end itemize

What it refuses: to run as root (the build belongs to the person whose session
will load the library, and @command{sudo} is the one step that needs the
privilege), and to start without @command{meson}, @command{ninja},
@command{pkg-config}, @command{cc} or @command{git}, naming the Debian packages
that carry them rather than failing three steps later.

No meson option is guessed.  Two are disabled because upstream's defaults
require tools this recipe does not name, both checked against the tag's own
@file{meson_options.txt}: @code{vapi} defaults to @emph{true} and needs
@command{vapigen} from Vala, and @code{introspection} needs @command{g-ir-scanner}
plus a girepository development package which Debian trixie spells
@code{libgirepository-2.0-dev} and whose @file{.pc} file is
@code{girepository-2.0.pc} - not the @code{libgirepository1.0-dev} a 1.0 release
had.  The library those two options describe is a Vala and GObject
introspection surface, and the desktop's programs link the C library through
@command{pkg-config}, so this builds that and says nothing about the other.

Every configured value is written down quoted and expanded inside double
quotes: a prefix with a space in it stays one word, and no value of this
module's ever becomes part of a command's text."
  (format #f "#!/bin/bash
# ====== Heks-Linux: gtk4-layer-shell from upstream ======
#
# auto-generated file, DO NOT EDIT!  Edit (heks-linux layer-shell) instead.

set -euo pipefail

action=\"${1:-build}\"
root=~s
src=\"$root/src\"
prefix=~s
url=~s
tag=~s
min_version=~s

log() { printf '==> %s\\n' \"$*\" >&2; }

# The build is the person's: the tree is cloned into their cache, the compiler
# writes files they own, and only the install borrows the privilege.  A build
# started as root leaves a cache nothing but root can delete, which is the
# state this refusal exists to prevent.
if [ \"$(id -u)\" -eq 0 ]; then
    log 'refusing to run as root: run it as yourself, it escalates with sudo itself'
    exit 1
fi

# What the build reads, before it reads it.  The names were checked against the
# pinned tag's meson.build rather than assumed: gtk4 (libgtk-4-dev),
# wayland-client >= 1.10 (libwayland-dev), wayland-protocols >= 1.16 as a hard
# requirement, and wayland-scanner, which Debian ships in libwayland-bin - a
# dependency of libwayland-dev, so it arrives with it.  glib-2.0 is required for
# a version check and comes with libgtk-4-dev.  cc is meson's own compiler
# lookup; git is this script's, because the fetch is a clone.
tools() {
    missing=\"\"
    for tool in meson ninja pkg-config cc git; do
        command -v \"$tool\" >/dev/null 2>&1 || missing=\"$missing $tool\"
    done
    if [ -n \"$missing\" ]; then
        log \"missing build tools:$missing\"
        log 'on Debian 13 (trixie), these carry them:'
        apt_packages='build-essential meson ninja-build pkg-config git'
        apt_packages=\"$apt_packages libgtk-4-dev libwayland-dev wayland-protocols\"
        log \"    sudo apt-get install -y $apt_packages\"
        exit 1
    fi
}

# A clean tree, every time: a clone that half-finished and a build directory
# from an older tag are the two ways a second run finds a tree that is not the
# pin it asked for.  The cache is the script's own to delete - nothing else
# keeps anything in it.
fetch() {
    log \"fetching\" \"$tag\"
    rm -rf \"$root\"
    mkdir -p \"$root\"
    git clone --depth 1 --branch \"$tag\" \"$url\" \"$src\"
}

compile() {
    log \"configuring for\" \"$prefix\"
    meson setup \"$src/build\" \"$src\" \\
        --prefix=\"$prefix\" \\
        --libdir=lib \\
        -Dvapi=false \\
        -Dintrospection=false
    log 'compiling'
    meson compile -C \"$src/build\"
}

install() {
    log \"installing into\" \"$prefix\"
    sudo meson install -C \"$src/build\"
    # The loader reads a prefix's lib directory only once it has been told the
    # file arrived there; without this the library is installed and nothing links.
    sudo ldconfig
}

verify() {
    # The pkg-config module is `gtk4-layer-shell-0', not `gtk4-layer-shell':
    # that is the filebase upstream's meson passes to pkgconfig.generate, as
    # this tree's own openSUSE specs already spell it.  The shorter name is
    # asked for as a fallback, because a distribution that renames the module
    # would otherwise fail a check on a library that is there.
    export PKG_CONFIG_PATH=\"$prefix/lib/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}\"
    pkgconfig_name=gtk4-layer-shell-0
    pkg-config --exists \"$pkgconfig_name\" || pkgconfig_name=gtk4-layer-shell
    if ! pkg-config --exists \"$pkgconfig_name\"; then
        log 'gtk4-layer-shell is not on the pkg-config path: run the build verb first'
        exit 1
    fi
    version=\"$(pkg-config --modversion \"$pkgconfig_name\")\"
    log \"pkg-config reports gtk4-layer-shell\" \"$version\" \"in\" \"$prefix\"
    # Version order, not string order: 1.10 is newer than 1.2 and sorts before
    # it.  `sort -V -C' answers whether the two lines are already in that order,
    # so the minimum coming first means the installed version is not older.
    if ! printf '%s\\n%s\\n' \"$min_version\" \"$version\" | sort -V -C; then
        log \"gtk4-layer-shell\" \"$version\" \"is older than\"
        log \"the\" \"$min_version\" \"loka links against\"
        exit 1
    fi
    log \"gtk4-layer-shell\" \"$version\" \"is at least\" \"$min_version\"
    log \"so loka and balkr are unblocked\"
}

    # The version the distribution has, when nothing on the linker's path can
    # answer: a development package is not always installed, and the library is
    # there either way.  xbps writes 1.3.0_2 and dpkg 1.0.4-2; the upstream
    # version is what the packaging's constraint speaks about.
    installed_version() {
        if command -v xbps-query >/dev/null 2>&1; then
            xbps-query -p pkgver gtk4-layer-shell 2>/dev/null \\
                | sed 's/_[0-9][0-9]*$//' || true
        elif command -v dpkg-query >/dev/null 2>&1; then
            dpkg-query -W -f='${Version}' libgtk4-layer-shell0 2>/dev/null \\
                | sed 's/-[^-]*$//' || true
        fi
    }
    # The linker's answer first: a library built into the prefix is the one the
    # build will link, whatever the package manager still believes it installed -
    # which is exactly the state of a machine that already ran this task. The
    # package manager answers when no `.pc' file is installed at all.
    current=$(pkg-config --modversion gtk4-layer-shell-0 2>/dev/null || true)
    if [ -z \"$current\" ]; then
        current=$(installed_version || true)
    fi
    case \"$action\" in
    build)
        # A machine whose distribution already carries a new enough library has
        # nothing to build, and building anyway would shadow it with an older
        # copy outside the package manager - Void packages 1.3.0, so this task is
        # a no-op there and a real build on Debian 13.  The version asked is the
        # one the packaging states, not this script's opinion.
        if [ -n \"$current\" ] \\
           && printf '%s\\n%s\\n' \"$min_version\" \"$current\" | sort -V -C; then
            log \"gtk4-layer-shell\" \"$current\" \"is already\" \"$min_version\" \"or newer\"
            log 'nothing to build on this machine'
            exit 0
        fi
        tools
        fetch
        compile
        install
        verify
        ;;
    check)
        verify
        ;;
    *)
        printf 'usage: %s [build|check]\\n' \"$0\" >&2
        exit 2
        ;;
esac
"
          (layer-shell-build-dir)
          (layer-shell-prefix)
          (layer-shell-source-url)
          (layer-shell-tag)
          (layer-shell-minimum-version)))

(define (layer-shell-action-command action)
  "Return the argv that runs @var{action}, without running it.

The action is a script file and one word - the verb - so what a task runs is
readable as a list: the shell, the path the script is written at, and the verb.
Returning the argv rather than a command line is what keeps a verb from being
spliced into text a shell would have to parse."
  (list "bash" (layer-shell-script-path) action))

(define (install-layer-shell-build-script)
  "Write the build script at @code{layer-shell-script-path}, mode 0755.

A script rather than a task and a half: the recipe is the same one a task runs,
and a person whose build failed wants the shell line, not a task runner they
have to ask what it did."
  (let* ((path (layer-shell-script-path))
         (dir (dirname path)))
    (ensure-directory-tree! dir)
    (install-config-file! #:name (basename path)
                          #:dir dir
                          #:contents (layer-shell-build-script)
                          #:perms 493)
    path))

(define (layer-shell-action action)
  "Install the build script, run @var{action}, and stop with its exit code.

This is what a task calls, so that a task and a shell line are the same recipe:
the script is written first, which means a build that fails in the middle leaves
the machine with the command that finishes it.  @var{action} is @code{build} or
@code{check}."
  (install-layer-shell-build-script)
  (exit (status:exit-val
         (apply system* (layer-shell-action-command action)))))

;;; layer-shell.scm ends here
