;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; gtk4-layer-shell, built from upstream into @file{/usr/local}, as one command.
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
;; The recipe itself is @code{(heks-linux layer-shell-build)}'s, as a program:
;; what this module renders is the launcher that finds an interpreter for it and
;; carries the settings the program cannot read.  The installed file is still
;; @file{heks-layer-shell-build}, still run with one verb.
;;
;; What the recipe is not: a patch of the distribution's package (nothing in
;; @file{/usr} is removed), a rebuild on a schedule (the tag is a pin, and a
;; rebuild is a person deciding to run it), or a build that guesses the machine
;; (Debian 13 is the only distribution this workaround was needed on, and the
;; recipe says so in the packages it names).
;;
;; It is the same shape as @code{(heks-linux emacs)} on purpose: a person's
;; machine, a task and an image all run the same program rather than three
;; recipes that drift apart.

;;; Code:

(define-module (heks-linux layer-shell)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux layer-shell-build)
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

;; The settings below are `(heks-linux layer-shell-build)'s own, and these are
;; the renderer's parameters over them: the program carries its defaults because
;; a machine with guile and two modules runs it with no arguments - the Debian
;; job does - so a pin written here alone would be a pin that machine never read.

;; Upstream's own repository, not a mirror: gtk4-layer-shell has one, it is
;; small, and the tag this module pins is the one its releases are cut from.
(define layer-shell-source-url
  (make-parameter layer-shell-default-url))

;; The pin is a tag and not a branch, which is the difference between this
;; recipe and the editor's: Emacs is built from master because a person wants
;; the newest editor, while this library is a bug fix two programs were written
;; against.  v1.2.0 is the first release carrying the session-lock entry points
;; loka links and the layer-surface fix Bálkr needs under wlroots 0.18, so it is
;; the smallest version that unblocks both.
(define layer-shell-tag
  (make-parameter layer-shell-default-tag))

;; Where the build happens.  It is a cache and not a checkout a person keeps -
;; unlike the editor's - because there is nothing to rebuild from here: the
;; script fetches the pinned tag again and the meson cache it leaves behind
;; would be the cache of a source tree it just deleted.  The directory is
;; cleaned before every run, so a build that failed halfway leaves no half-built
;; tree for the next one to trip over.
(define layer-shell-build-dir
  (make-parameter layer-shell-default-build-dir))

;; @file{/usr/local} is where a hand-built library belongs on a distribution
;; that also has a copy: the loader reads it, no package manager owns it, and
;; @file{/usr/local/lib/pkgconfig} is on the path @command{pkg-config} searches
;; before @file{/usr/lib}.  Installing into @file{/usr} would be the one thing
;; this workaround exists to avoid.
(define layer-shell-prefix
  (make-parameter layer-shell-default-prefix))

;; What the two programs need, spelled the way loka's control file spells it.
;; A check against a version instead of a check against an install: a machine
;; that already has 1.0.4 from the distribution answers @command{pkg-config}
;; perfectly well, and would link and then crash.
(define layer-shell-minimum-version
  (make-parameter layer-shell-default-minimum-version))

;; The name of the launcher in @file{~/.local/bin}, which is on the session's
;; @env{PATH}: a person who has to finish a build by hand wants a command, not a
;; task runner they have to ask what it did.
(define layer-shell-script-filename
  (make-parameter "heks-layer-shell-build"))

;; Where the launcher is written.  A parameter rather than a function because the
;; directory is the caller's choice - a task writes it into the account's
;; @file{~/.local/bin}, and a test can point it somewhere it owns - and the
;; default is the place the session already looks for the tree's scripts.
(define layer-shell-script-path
  (make-parameter (format #f "~a/.local/bin/~a"
                          (or (getenv "HOME") "/tmp")
                          (layer-shell-script-filename))))

(define (layer-shell-build-script)
  "Return @file{heks-layer-shell-build}: the launcher of the recipe, as shell.

The recipe is @code{(heks-linux layer-shell-build)}'s, and the settings it cannot
read travel in the launcher's one expression - the cache directory, the prefix,
the repository, the tag and the version floor.  A person's machine, a task and an
image all run the same file.  One argument says what to do:

@itemize
@item @code{build} - check the tools, clean the scratch tree, clone the pinned
  tag, configure, compile, install into the prefix with @command{sudo}, and
  verify the version.  The cold path, and a no-op on a machine whose
  distribution already carries a new enough library.
@item @code{check} - the verification alone: which version is installed and
  whether it is at least @code{layer-shell-minimum-version}.  It builds nothing,
  so a machine that was fixed six months ago can be asked whether it still is.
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

@example
(layer-shell-build-script)
@end example"
  (machine-launcher
   (layer-shell-script-filename)
   "heks-linux layer-shell-build"
   #:form
   (format #f "(layer-shell-build-main (command-line) #:root ~s #:prefix ~s \
#:url ~s #:tag ~s #:min-version ~s)"
           (layer-shell-build-dir)
           (layer-shell-prefix)
           (layer-shell-source-url)
           (layer-shell-tag)
           (layer-shell-minimum-version))))

(define (layer-shell-action-command action)
  "Return the argv that runs @var{action}, without running it.

The action is a script file and one word - the verb - so what a task runs is
readable as a list: the shell, the path the script is written at, and the verb.
Returning the argv rather than a command line is what keeps a verb from being
spliced into text a shell would have to parse."
  (list "bash" (layer-shell-script-path) action))

(define (install-layer-shell-build-script)
  "Write the launcher at @code{layer-shell-script-path}, mode 0755.

A launcher rather than a task and a half: the recipe is the program a task runs,
and a person whose build failed wants one command, not a task runner they have to
ask what it did."
  (let* ((path (layer-shell-script-path))
         (dir (dirname path)))
    (ensure-directory-tree! dir)
    (install-config-file! #:name (basename path)
                          #:dir dir
                          #:contents (layer-shell-build-script)
                          #:perms 493)
    path))

(define (layer-shell-action action)
  "Install the launcher, run @var{action}, and stop with its exit code.

This is what a task calls, so that a task and a shell line are the same recipe:
the launcher is written first, which means a build that fails in the middle leaves
the machine with the command that finishes it.  @var{action} is @code{build} or
@code{check}.  "
  (install-layer-shell-build-script)
  (exit (status:exit-val
         (apply system* (layer-shell-action-command action)))))

;;; layer-shell.scm ends here
