;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The gtk4-layer-shell recipe, as a program.
;;
;; This was a bash script rendered from a string, and the spec read the text
;; back.  The recipe is a module now: the tag, the prefix and the version floor
;; are settings, every command is an argv, and the versions it compares are
;; numbers rather than two lines fed to @command{sort -V}.  The spec runs it
;; against stubs that record what they were called with, which is the only way to
;; see that the linker is asked before the package database and that the check
;; happens after the install.
;;
;; It imports @code{(heks-linux command)} and no other module of this tree's: it
;; runs on a machine whose payload carries guile and these two files and not
;; scriba.  @code{(heks-linux layer-shell)}'s @code{layer-shell-build-script} is
;; the shell that finds the interpreter; @code{build} and @code{check} are still
;; the whole interface.
;;
;; The root refusal lives here rather than in the launcher because it is about
;; the build: the tree is cloned into the person's cache, the compiler writes
;; files they own, and only the install borrows the privilege.  A build started as
;; root leaves a cache nothing but root can delete.

;;; Code:

(define-module (heks-linux layer-shell-build)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:export (layer-shell-build-main
            layer-shell-verbs
            layer-shell-usage
            layer-shell-version-at-least?
            layer-shell-upstream-version
            layer-shell-default-url
            layer-shell-default-tag
            layer-shell-default-prefix
            layer-shell-default-minimum-version
            layer-shell-default-build-dir))

;; The verbs, in the order the usage line prints them.
(define layer-shell-verbs
  '("build" "check"))

;; The recipe's settings, kept here and not in @code{(heks-linux layer-shell)}:
;; this module runs with nothing but @command{guile} and @code{(heks-linux
;; command)}, so the Debian job runs it with no arguments and would never read a
;; pin written in the renderer.  The renderer's parameters default to these, so
;; each value has one home.
(define layer-shell-default-url
  "https://github.com/wmww/gtk4-layer-shell.git")

;; The pin is a tag and not a branch: the library is a bug fix two programs were
;; written against, and v1.2.0 is the first release carrying the session-lock
;; entry points loka links and the layer-surface fix Bálkr needs under wlroots
;; 0.18.
(define layer-shell-default-tag
  "v1.2.0")

;; @file{/usr/local} is the prefix a hand-built library belongs in: the loader
;; reads it, no package manager owns it, and @file{/usr/local/lib/pkgconfig}
;; comes before @file{/usr/lib}.
(define layer-shell-default-prefix
  "/usr/local")

;; The floor is loka's own control file's: a check against a version and not
;; against an install, because the distribution's 1.0.4 answers
;; @command{pkg-config} perfectly well and then crashes.
(define layer-shell-default-minimum-version
  "1.2")

;; A cache under the account's home, cleaned before every run.
(define layer-shell-default-build-dir
  (format #f "~a/.cache/heks-linux/gtk4-layer-shell"
          (or (getenv "HOME") "/tmp")))

(define (layer-shell-usage port)
  "Write the usage line to @var{port}."
  (format port "usage: heks-layer-shell-build [~a]~%"
          (string-join layer-shell-verbs "|")))

(define (layer-shell-say port line)
  "Write one step of the recipe to @var{port}, with the prefix the record uses."
  (format port "==> ~a~%" line))

(define (layer-shell-run! argv)
  "Run @var{argv} and leave the program with its status when it failed."
  (let ((status (command-run argv)))
    (unless (zero? status)
      (exit status))))

(define (layer-shell-succeeds? argv)
  "Return @code{#t} when @var{argv} ran and exited zero."
  (zero? (car (command-capture argv))))

;; ===========================================
;; Versions
;; ===========================================

(define (layer-shell-version-parts text)
  "Return @var{text} as the numbers its dot-separated components start with.

A component that is not a number - a release candidate's @code{rc1}, a
distribution's suffix - counts as zero.  This is not a general version algebra:
it is the comparison the two versions this recipe meets need, and a component
that is not numeric is a version upstream has not shipped for this library.
  "
  (map (lambda (part)
         (let ((digits (list->string
                        (take-while char-numeric? (string->list part)))))
           (or (and (not (string-null? digits)) (string->number digits))
             0)))
       (string-split text #\.)))

(define (layer-shell-version-at-least? version minimum)
  "Return @code{#t} when @var{version} is the same as or newer than @var{minimum}.

Version order, not string order: @code{1.10} is newer than @code{1.2} and sorts
before it.  A missing component counts as zero, so @code{1.2} and @code{1.2.0}
are the same version, which is what the reader of a version number means.

@example
(layer-shell-version-at-least? \"1.10.0\" \"1.2\")
@result{} #t
@end example"
  (and (string? version)
    (string? minimum)
    (let loop ((ours (layer-shell-version-parts version))
               (theirs (layer-shell-version-parts minimum)))
      (cond
        [(null? ours) (every zero? theirs)]
        [(null? theirs) #t]
        [(< (car ours) (car theirs)) #f]
        [(> (car ours) (car theirs)) #t]
        [else (loop (cdr ours) (cdr theirs))]))))

(define (layer-shell-upstream-version text)
  "Return the upstream version from a package manager's spelling of it.

xbps writes @code{1.3.0_2} and dpkg @code{1.0.4-2}; the release number is the
distribution's and the comparison is about upstream's.

@example
(layer-shell-upstream-version \"1.3.0_2\")
@result{} \"1.3.0\"
@end example"
  (cond
    [(string-match "_[0-9]+$" text) => match:prefix]
    [(string-match "-[^-]*$" text) => match:prefix]
    [else text]))

(define (layer-shell-installed-version)
  "Return the version the distribution's package database has, or @code{#f}.

The package manager is the second answer, not the first: a library built into
the prefix is the one the build links, whatever the database still believes it
installed.  The database answers when no @file{.pc} file is installed at all.
  "
  (cond
    [(command-on-path? "xbps-query")
     (let ((raw (command-output (list "xbps-query" "-p" "pkgver"
                                      "gtk4-layer-shell"))))
       (and raw (layer-shell-upstream-version raw)))]
    [(command-on-path? "dpkg-query")
     (let ((raw (command-output (list "dpkg-query" "-W" "-f=${Version}"
                                      "libgtk4-layer-shell0"))))
       (and raw (layer-shell-upstream-version raw)))]
    [else #f]))

(define (layer-shell-current-version)
  "Return the version on the linker's path, or the one the database has.

The linker's answer first: @command{pkg-config} is the build's own question, and
a machine that already ran this recipe has the prefix's version installed and an
older one in the database.  Asking the database first would rebuild a library
that is already there.
  "
  (let ((linked (command-output (list "pkg-config" "--modversion"
                                      "gtk4-layer-shell-0"))))
    (if (and linked (not (string-null? linked)))
      linked
      (layer-shell-installed-version))))

;; ===========================================
;; The steps
;; ===========================================

(define (layer-shell-tools! port)
  "Refuse to start without the programs the build reads, naming what carries them."
  (let ((missing (filter (lambda (tool) (not (command-on-path? tool)))
                         '("meson" "ninja" "pkg-config" "cc" "git"))))
    (unless (null? missing)
      (layer-shell-say port
                       (format #f "missing build tools: ~a"
                               (string-join missing " ")))
      (layer-shell-say port "on Debian 13 (trixie), these carry them:")
      (layer-shell-say
       port
       (format #f "    sudo apt-get install -y ~a"
               (string-join '("build-essential" "meson" "ninja-build"
                              "pkg-config" "git" "libgtk-4-dev"
                              "libwayland-dev" "wayland-protocols")
                            " ")))
      (exit 1))))

(define (layer-shell-fetch! port root tag url)
  "Clone the pinned @var{tag} into a tree that did not exist a moment ago.

A clean tree every time: a clone that half-finished and a build directory from an
older tag are the two ways a second run finds a tree that is not the pin it asked
for, and the cache is this recipe's own to delete.
  "
  (layer-shell-say port (format #f "fetching ~a" tag))
  (layer-shell-run! (list "rm" "-rf" "--" root))
  (layer-shell-run! (list "mkdir" "-p" "--" root))
  (layer-shell-run! (list "git" "clone" "--depth" "1" "--branch" tag
                          url (format #f "~a/src" root))))

(define (layer-shell-compile! port root prefix)
  "Configure and compile the tree under @var{root} for @var{prefix}."
  (let ((source (format #f "~a/src" root))
        (build (format #f "~a/src/build" root)))
    (layer-shell-say port (format #f "configuring for ~a" prefix))
    (layer-shell-run! (list "meson" "setup" build source
                            (format #f "--prefix=~a" prefix)
                            "--libdir=lib"
                            "-Dvapi=false"
                            "-Dintrospection=false"))
    (layer-shell-say port "compiling")
    (layer-shell-run! (list "meson" "compile" "-C" build))))

(define (layer-shell-install! port root prefix)
  "Install the built library into @var{prefix} and tell the loader it arrived."
  (let ((build (format #f "~a/src/build" root)))
    (layer-shell-say port (format #f "installing into ~a" prefix))
    (layer-shell-run! (list "sudo" "meson" "install" "-C" build))
    ;; The loader reads a prefix's lib directory only once it has been told the
    ;; file arrived there; without this the library is installed and nothing links.
    (layer-shell-run! (list "sudo" "ldconfig"))))

(define (layer-shell-verify! port prefix minimum)
  "Ask @command{pkg-config} what the prefix carries, and refuse an old library.

The module is @code{gtk4-layer-shell-0}, not @code{gtk4-layer-shell}: that is the
filebase upstream's meson passes to @code{pkgconfig.generate}.  The shorter name
is asked for as a fallback, because a distribution that renames the module would
otherwise fail a check on a library that is there.
  "
  (let* ((path (format #f "~a/lib/pkgconfig" prefix))
         (before (getenv "PKG_CONFIG_PATH")))
    (dynamic-wind
      (lambda ()
        (setenv "PKG_CONFIG_PATH"
                (if before (format #f "~a:~a" path before) path)))
      (lambda ()
        (let ((name (if (layer-shell-succeeds?
                         (list "pkg-config" "--exists" "gtk4-layer-shell-0"))
                      "gtk4-layer-shell-0"
                      "gtk4-layer-shell")))
          (unless (layer-shell-succeeds? (list "pkg-config" "--exists" name))
            (layer-shell-say
             port
             "gtk4-layer-shell is not on the pkg-config path: run the build verb first")
            (exit 1))
          (let ((version (command-output (list "pkg-config" "--modversion" name))))
            (layer-shell-say
             port
             (format #f "pkg-config reports gtk4-layer-shell ~a in ~a" version prefix))
            (unless (layer-shell-version-at-least? version minimum)
              (layer-shell-say
               port
               (format #f "gtk4-layer-shell ~a is older than the ~a loka links against"
                       version minimum))
              (exit 1))
            (layer-shell-say
             port
             (format #f "gtk4-layer-shell ~a is at least ~a" version minimum))
            (layer-shell-say port "so loka and balkr are unblocked"))))
      (lambda ()
        (if before
          (setenv "PKG_CONFIG_PATH" before)
          (unsetenv "PKG_CONFIG_PATH"))))))

;; ===========================================
;; The program
;; ===========================================

(define* (layer-shell-build-main args
                                 #:key
                                 (root layer-shell-default-build-dir)
                                 (prefix layer-shell-default-prefix)
                                 (url layer-shell-default-url)
                                 (tag layer-shell-default-tag)
                                 (min-version layer-shell-default-minimum-version)
                                 (port (current-error-port)))
  "Run the gtk4-layer-shell recipe, and exit with the status of what it did.

@var{args} is @code{(command-line)}: the verb is its second element, and a bare
invocation is @code{build}.  Every setting has a default - the module's own
@code{layer-shell-default-*} values - so a machine with @command{guile} and this
tree's @code{src} runs the recipe with no arguments at all; the renderer passes
them explicitly because the launcher on a person's machine carries the cache
directory that machine chose.

A machine whose distribution - or whose earlier run of this recipe - already
carries a new enough library has nothing to build, and building anyway would
shadow it with an older copy outside the package manager.  The version asked is
the floor the packaging states, not this program's opinion.

@example
(layer-shell-build-main (list \"heks-layer-shell-build\" \"check\")
                        #:root \"/home/me/.cache/heks-linux/gtk4-layer-shell\")
@end example"
  (when (zero? (getuid))
    (layer-shell-say
     port
     (string-append "refusing to run as root: run it as yourself,"
                    " it escalates with sudo itself"))
    (exit 1))
  (let ((action (if (and (pair? (cdr args)) (not (string-null? (cadr args))))
                  (cadr args)
                  "build")))
    (cond
      [(string=? action "build")
       (let ((current (layer-shell-current-version)))
         (when (and current
                 (layer-shell-version-at-least? current min-version))
           (layer-shell-say
            port
            (format #f "gtk4-layer-shell ~a is already ~a or newer" current min-version))
           (layer-shell-say port "nothing to build on this machine")
           (exit 0)))
       (layer-shell-tools! port)
       (layer-shell-fetch! port root tag url)
       (layer-shell-compile! port root prefix)
       (layer-shell-install! port root prefix)
       (layer-shell-verify! port prefix min-version)]
      [(string=? action "check")
       (layer-shell-verify! port prefix min-version)]
      [else (layer-shell-usage port) (exit 2)]))
  (exit 0))

;;; layer-shell-build.scm ends here
