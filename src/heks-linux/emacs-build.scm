;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Emacs recipe, as a program.
;;
;; This was a bash script rendered from a string: the settings spliced into the
;; text, the six verbs in a @code{case}, and a spec that read the text back.  A
;; text assertion cannot see the order two commands ran in, the argument vector a
;; program was handed, or whether a @code{$} in a prefix became the shell's - and
;; a rendered script is a program the tree cannot type-check.  The recipe is a
;; module now: every command is an argv, the verbs are data, and the spec runs it
;; against stubs that record what they were called with.
;;
;; It imports @code{(heks-linux command)} and no other module of this tree's.  It
;; runs on a medium, whose payload carries guile and these two files and not
;; scriba: @code{(heks-linux emacs)}'s @code{emacs-build-script} is the shell that
;; finds the interpreter, and the same six verbs are still the whole interface.

;;; Code:

(define-module (heks-linux emacs-build)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:export (emacs-build-main
            emacs-build-verbs
            emacs-build-usage
            emacs-build-dependency-argv
            emacs-build-clean-argv
            emacs-build-jobs
            emacs-build-manager))

;; The verbs, in the order the usage line prints them.  A verb this list does
;; not name is a usage error, so it is the interface as well as the text.
(define emacs-build-verbs
  '("build" "rebuild" "reinstall" "uninstall" "clean" "status"))

(define (emacs-build-usage port)
  "Write the usage line to @var{port}."
  (format port "usage: heks-emacs-build [~a]~%"
          (string-join emacs-build-verbs "|")))

;; ===========================================
;; The recipe's own vocabulary
;; ===========================================

(define (emacs-build-say port line)
  "Write one step of the recipe to @var{port}, with the prefix the record uses."
  (format port "==> ~a~%" line))

(define (emacs-build-jobs)
  "Return how many compiler jobs to run at once.

@env{JOBS} wins when it names a positive whole number, which is a person saying
the machine knows better than the probe; otherwise every processor, and two when
the probe cannot answer."
  (define (positive text)
    (let ((number (and text (string->number text))))
      (and number (exact? number) (> number 0) number)))
  (or (positive (getenv "JOBS"))
    (let ((count (current-processor-count)))
      (and (exact? count) (> count 0) count))
    2))

(define (emacs-build-escalation)
  "Return the words that borrow root, or none when this process is root."
  (if (zero? (getuid)) '() (list "sudo")))

(define (emacs-build-file? path)
  "Return @code{#t} when @var{path} is a regular file that exists."
  (and (file-exists? path) (eq? 'regular (stat:type (stat path)))))

(define (emacs-build-run! argv)
  "Run @var{argv} and leave the program with its status when it failed.

The shell this replaced ran under @code{set -e}, and the promise is the same:
the first command that does not work is the one the caller hears about."
  (let ((status (command-run argv)))
    (unless (zero? status)
      (exit status))))

(define (emacs-build-run-in! directory argv)
  "Run @var{argv} inside @var{directory}, and leave with its status when it failed."
  (let ((status (command-run-in directory argv)))
    (unless (zero? status)
      (exit status))))

;; ===========================================
;; Packages, in the manager's words
;; ===========================================

(define (emacs-build-dependency-argv manager packages)
  "Return the argv lists that install @var{packages} with @var{manager}.

A package name is one argument, not a word in a line: the list is checked where
it is declared and handed to @code{system*} as it stands, so no shell can split
it again.  The answer is a list of commands because apt has two - refresh the
index, then install - and xbps has one."
  (let ((names (or packages '())))
    (case manager
      [(xbps) (list (append (list "xbps-install" "-Sy") names))]
      [(apt) (list (list "apt-get" "update" "-qq")
                   (append (list "apt-get" "install" "-y"
                                 "--no-install-recommends")
                           names))]
      [else '()])))

(define (emacs-build-clean-argv manager packages)
  "Return the argv lists that remove @var{packages} with @var{manager}.

xbps gets the whole list in one transaction, with @option{-R}: the build's
packages depend on each other - `automake' on `autoconf', `libgccjit-devel' on
`gcc' - and the manager installed the headers between them too (`cups-devel' and
`pango-devel' came with `gtk+3-devel').  Asked one name at a time, a transaction
aborts on a package the list is about to remove itself - `autoconf-2.73_1 in
transaction breaks installed pkg automake-1.16.5_1' - and the image built for
11.32.1 kept `gcc', `autoconf' and ten `-devel' packages the clean was meant to
take.  One transaction lets xbps order the removals, and @option{-R} takes what
it installed for them and nothing else needs.

@option{-R} removes dependencies, not reverse dependencies: a library an
*installed* package still needs stays, and so does one installed by name - which
is why @code{emacs-void-runtime-packages} is on the image's own list.  The
editor is not a Void package, so nothing in xbps' database says it links
`libgccjit' or `tree-sitter', and a recursive removal would take them.

apt is still one name at a time: Debian's medium does not name the editor's
runtime libraries, and @code{--auto-remove} would take them the way @option{-R}
would here.  A removal that fails is the caller's to report - the status is not
checked here."
  (let ((names (or packages '())))
    (case manager
      [(xbps) (if (null? names)
                '()
                (list (append (list "xbps-remove" "-R" "-y") names)))]
      [(apt) (map (lambda (package)
                    (list "apt-get" "remove" "-y" package))
                  names)]
      [else '()])))

(define (emacs-build-manager target)
  "Return the package manager @var{target} asks for, or @code{#f}.

@var{target} is the distribution a render was made for: @code{void} and
@code{debian} name theirs, and @code{any} - a person's own machine - asks the one
on @env{PATH}.  A manager that is not there answers @code{#f}, and the recipe
says to install the dependencies by hand rather than starting a command the
machine does not have."
  (case target
    [(void) (and (command-on-path? "xbps-install") 'xbps)]
    [(debian) (and (command-on-path? "apt-get") 'apt)]
    [else (cond
            [(command-on-path? "xbps-install") 'xbps]
            [(command-on-path? "apt-get") 'apt]
            [else #f])]))

(define (emacs-build-deps! port target void-packages debian-packages)
  "Install the build dependencies of @var{target}, or say how to do it by hand."
  (let ((manager (emacs-build-manager target)))
    (if manager
      (for-each (lambda (argv)
                  (emacs-build-run! (append (emacs-build-escalation) argv)))
                (emacs-build-dependency-argv
                 manager
                 (if (eq? manager 'apt) debian-packages void-packages)))
      (emacs-build-say
       port
       "no package manager this script knows: install the build dependencies by hand"))))

;; ===========================================
;; The source tree
;; ===========================================

(define (emacs-build-fetch! port source url)
  "Fetch master into @var{source}: reset when there is a tree, clone when not."
  (if (file-exists? (format #f "~a/.git" source))
    (begin
      (emacs-build-say port "fetching master")
      (emacs-build-run! (list "git" "-C" source "fetch" "--depth" "1"
                              "origin" "master"))
      (emacs-build-run! (list "git" "-C" source "reset" "--hard" "FETCH_HEAD")))
    (begin
      (unless (and (string? url) (not (string-null? url)))
        (emacs-build-say port "no repository to clone from: this launcher was rendered wrong")
        (exit 2))
      (emacs-build-say port (format #f "cloning master into ~a" source))
      (emacs-build-run! (list "mkdir" "-p" "--" (dirname source)))
      (emacs-build-run! (list "git" "clone" "--depth" "1" url source)))))

(define (emacs-build-configured? source)
  "Return @code{#t} when @var{source} already carries an executable @command{configure}."
  (let ((configure (format #f "~a/configure" source)))
    (and (emacs-build-file? configure)
      (access? configure X_OK))))

(define (emacs-build-build! port source prefix flags jobs)
  "Configure and compile the tree at @var{source} for @var{prefix}.

@command{configure} writes its @file{Makefile} where it is run, so it is run
inside the tree; @command{autogen.sh} is what makes a fresh clone's configure
script, and a tree that has one is not asked again.

@code{--with-mailutils} is asked for only where @command{movemail} exists:
Mailutils is Debian's, Void packages none, and a configure flag names a
requirement rather than a preference - a machine without it stops the build
instead of skipping the feature."
  (unless (emacs-build-configured? source)
    (emacs-build-say port "generating the configure script (autogen.sh)")
    (emacs-build-run-in! source (list "./autogen.sh")))
  (emacs-build-say port (format #f "configuring for ~a" prefix))
  (emacs-build-run-in! source
                       (append (cons "./configure" (or flags '()))
                               (if (command-on-path? "movemail")
                                 (list "--with-mailutils")
                                 '())))
  (emacs-build-say port
                   (format #f "compiling with ~a jobs: this is the half that takes a while"
                           jobs))
  (emacs-build-run! (list "make" "-C" source "-j" (number->string jobs))))

(define (emacs-build-version prefix)
  "Return the first line the built editor at @var{prefix} answers, or @code{#f}."
  (let ((output (command-output
                 (list (format #f "~a/bin/emacs" prefix) "--version"))))
    (and output
      (let ((line (car (string-split output #\newline))))
        (and (not (string-null? line)) line)))))

(define (emacs-build-install! port source prefix)
  "Install the built editor, then print the version it says it is."
  (emacs-build-say port "installing")
  (emacs-build-run! (append (emacs-build-escalation)
                            (list "make" "-C" source "install")))
  (let ((version (emacs-build-version prefix)))
    (when version
      (display version)
      (newline))))

(define (emacs-build-mountpoint? path)
  "Return @code{#t} when @var{path} is a mountpoint, and @code{#f} when nothing says.

@command{mountpoint} is the question, and a machine that does not have it answers
the same as a path that is not mounted: the clean removes the tree."
  (zero? (car (command-capture (list "mountpoint" "-q" path)))))

(define (emacs-build-clean! port source target void-packages debian-packages keep)
  "Remove the build dependencies and the tree, leaving @var{keep}.

The build-only packages go and the runtime libraries stay: a manager keeps a
library another package depends on, but neither knows this editor exists, so a
removal that would take libgccjit would take native compilation with it.  The
tree is the caller's when it is mounted in, which is what makes the next build
minutes instead of the hour."
  (let ((manager (emacs-build-manager target)))
    (when manager
      (for-each (lambda (argv)
                  (command-run (append (emacs-build-escalation) argv)))
                (emacs-build-clean-argv
                 manager
                 (lset-difference string=?
                                  (if (eq? manager 'apt)
                                    (or debian-packages '())
                                    (or void-packages '()))
                                  (or keep '()))))))
  (if (emacs-build-mountpoint? source)
    (emacs-build-say
     port
     (format #f
             "the build tree is kept: ~a belongs to the caller, \
not the medium"
             source))
    (command-run (list "rm" "-rf" "--" source)))
  (emacs-build-say port "the build dependencies are gone; the editor stays"))

;; ===========================================
;; The program
;; ===========================================

(define* (emacs-build-main args
                           #:key
                           source
                           (prefix "/usr/local")
                           url
                           (target 'any)
                           (keep '())
                           (void-packages '())
                           (debian-packages '())
                           (flags '())
                           (port (current-error-port)))
  "Run the Emacs recipe, and exit with the status of what it did.

@var{args} is @code{(command-line)}: the verb is its second element, and a bare
invocation is @code{build}.  The settings are the launcher's - the source
directory, the prefix, the repository, the distribution the render was made for,
the packages the caller keeps and the configure line - because the program that
runs on the machine cannot read @code{(heks-linux emacs)}'s parameters.

@example
(emacs-build-main (list \"heks-emacs-build\" \"status\")
                  #:source \"/home/me/Hacking/emacs-master\")
@end example"
  (unless (and (string? source) (not (string-null? source)))
    (emacs-build-say port "no source directory was given: this launcher was rendered wrong")
    (exit 2))
  (let ((action (if (and (pair? (cdr args)) (not (string-null? (cadr args))))
                  (cadr args)
                  "build")))
    (cond
      [(string=? action "build")
       (emacs-build-deps! port target void-packages debian-packages)
       (emacs-build-fetch! port source url)
       (emacs-build-build! port source prefix flags (emacs-build-jobs))
       (emacs-build-install! port source prefix)]
      [(string=? action "rebuild")
       (emacs-build-fetch! port source url)
       (when (emacs-build-file? (format #f "~a/Makefile" source))
         (command-run (list "make" "-C" source "clean")))
       (emacs-build-build! port source prefix flags (emacs-build-jobs))
       (emacs-build-install! port source prefix)]
      [(string=? action "reinstall")
       (unless (emacs-build-file? (format #f "~a/Makefile" source))
         (emacs-build-say port
                          (format #f "no build tree at ~a: run 'build' instead"
                                  source))
         (exit 1))
       (emacs-build-install! port source prefix)]
      [(string=? action "uninstall")
       (unless (emacs-build-file? (format #f "~a/Makefile" source))
         (emacs-build-say port
                          (format #f "no build tree at ~a: nothing to uninstall from"
                                  source))
         (exit 1))
       (emacs-build-run! (append (emacs-build-escalation)
                                 (list "make" "-C" source "uninstall")))
       (emacs-build-say
        port
        (string-append "the built editor is gone; emacs on PATH is the"
                       " distribution one, if any"))]
      [(string=? action "clean")
       (emacs-build-clean! port source target void-packages debian-packages keep)]
      [(string=? action "status")
       (emacs-build-say port (format #f "source:    ~a" source))
       (emacs-build-say port (format #f "prefix:    ~a" prefix))
       (emacs-build-say port
                        (format #f "on path:   ~a"
                                (if (command-on-path? "emacs")
                                  "emacs"
                                  "no emacs on PATH")))
       (let ((version (emacs-build-version prefix)))
         (when version
           (display version)
           (newline)))]
      [else (emacs-build-usage port) (exit 2)]))
  (exit 0))

;;; emacs-build.scm ends here
