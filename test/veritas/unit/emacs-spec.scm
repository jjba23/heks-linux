;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux emacs) and (heks-linux emacs-build).
;;
;; The editor is built by one program, and the program is the whole recipe: the
;; source it fetches, the flags it configures with, the install prefix, and the
;; six things it can be asked to do.  The cases run it - the launcher is written
;; into a scratch machine's @file{bin}, `guile' is the real interpreter, and
;; `git', `make', `sudo' and the package managers are stubs that record their
;; argv - because a recipe that is wrong is discovered forty minutes into a
;; compiler run rather than at a test, and a text assertion cannot see the order
;; two commands ran in or the argument vector a program was handed.

;;; Code:

(define-module (veritas unit emacs-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux emacs-build)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (root-user?)
  "Return @code{#t} when the recipe runs as root, as a pipeline does."
  (zero? (getuid)))

(define (escalation)
  "Return the words the recipe borrows root with on this machine."
  (if (root-user?) '() (list "sudo")))

(define (program-of call)
  "Return the program a call runs, which is the second word when sudo is first."
  (if (string=? (car call) "sudo") (cadr call) (car call)))

(define (calls-named machine name)
  "Return the calls @var{machine} recorded to the program @var{name}."
  (filter (lambda (call) (string=? (program-of call) name))
          (machine-calls machine)))

(define (call-named machine name)
  "Return the first call @var{machine} recorded to @var{name}, or @code{#f}."
  (find (lambda (call) (string=? (program-of call) name))
        (machine-calls machine)))

(define (made-machine name)
  "Return a scratch machine whose @file{bin} is the source tree and its prefix.

The source tree is the machine's @file{bin} and the prefix is the machine's
root: every program the recipe runs is then a stub in one place, including
@command{configure} - which the recipe runs as @code{./configure} inside the
tree - and the editor at @code{PREFIX/bin/emacs} it asks for its version.
  "
  (let ((machine (test-machine name)))
    (mkdir (format #f "~a/.git" (machine-bin machine)))
    machine))

(define* (launcher machine #:key (target 'any) (keep '()) (keep-source? #t))
  "Write @var{machine}'s launcher and return its path."
  (parameterize ((emacs-build-dir (machine-bin machine))
                 (emacs-prefix (machine-root machine)))
    (render-script! machine "heks-emacs-build"
                    (emacs-build-script #:target target
                                        #:keep keep
                                        #:keep-source? keep-source?))))

(define* (run machine path verb #:key (stubs '()) (environment '()) (without '()))
  "Run @var{verb} on the launcher at @var{path}, with the checkout on its path."
  (machine-run machine path (list verb)
               #:stubs stubs
               #:env (append (list (string-append "HEKS_LINUX_CLONE=" (getcwd))
                                   "JOBS=4")
                             environment)
               #:without without))

(define (build-stubs)
  "Return the stubs a build runs, and the editor the version line asks for."
  '(("git" "exit 0")
    ("mkdir" "exit 0")
    ("configure" "exit 0")
    ("make" "exit 0")
    ("sudo" "exit 0")
    ("xbps-install" "exit 0")
    ("emacs" "printf 'GNU Emacs 31.0.50\\n'")))

(define (manager-stubs)
  "Return the stubs a clean runs: both managers, and the tree's own tools."
  '(("xbps-install" "exit 0")
    ("xbps-remove" "exit 0")
    ("apt-get" "exit 0")
    ("sudo" "exit 0")
    ("mountpoint" "exit 1")
    ("rm" "exit 0")))

(define (recipe-cases)
  "Return the cases for the commands the recipe runs, in the order it runs them."
  (let* ((machine (made-machine "emacs-build"))
         (path (launcher machine #:target 'void))
         (run (run machine path "build" #:stubs (build-stubs))))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "The build finishes")
     (assert-equal #:expect
       '("xbps-install" "git" "git" "configure" "make" "make" "emacs")
       #:got (map program-of (machine-calls machine))
       #:name "Dependencies, fetch, configure, compile, install, version")

     ;; The dependency step is the manager's own argument vector, not a line.
     (let ((install (call-named machine "xbps-install")))
       (assert-equal #:expect
         (append (escalation) (list "xbps-install" "-Sy"))
         #:got (take install (+ 2 (length (escalation))))
         #:name "Void's render asks xbps first, borrowing root only where it must")
       (assert-true (if (member "libgccjit-devel" install) #t #f)
         #:name "With the compiler native compilation needs")
       (assert-true (if (member "gtk+3-devel" install) #t #f)
         #:name "And the toolkit the pgtk build links against")
       (assert-true (not (member "libgtk-3-dev" install))
         #:name "And none of Debian's spellings"))

     (let ((fetch (calls-named machine "git")))
       (assert-equal #:expect
         (list "git" "-C" (machine-bin machine) "fetch" "--depth" "1"
               "origin" "master")
         #:got (first fetch)
         #:name "A tree that is there is fetched shallowly")
       (assert-equal #:expect
         (list "git" "-C" (machine-bin machine) "reset" "--hard" "FETCH_HEAD")
         #:got (second fetch)
         #:name "And reset to what was fetched, which is where master is"))

     (let ((configure (call-named machine "configure")))
       (assert-equal #:expect (format #f "--prefix=~a" (machine-root machine))
         #:got (second configure)
         #:name "The prefix is an argument of configure's")
       (assert-true (if (member "--with-pgtk" configure) #t #f)
         #:name "Which builds the pure GTK editor")
       (assert-true (if (member "--with-tree-sitter" configure) #t #f)
         #:name "With the parser structural editing needs")
       (assert-true (if (member "--with-native-compilation=aot" configure) #t #f)
         #:name "And native compilation ahead of time"))

     (assert-equal #:expect
       (list "make" "-C" (machine-bin machine) "-j" "4")
       #:got (call-named machine "make")
       #:name "The compile is make in the tree, as many jobs as JOBS says")
     (assert-equal #:expect
       (append (escalation) (list "make" "-C" (machine-bin machine) "install"))
       #:got (last (calls-named machine "make"))
       #:name "The install borrows root and installs from the same tree")
     (assert-true (contains? (cdr run) "GNU Emacs 31.0.50")
       #:name "And the version the built editor answers is printed"))))

(define (source-cases)
  "Return the cases for a cold clone and a warm fetch."
  (let* ((cold (test-machine "emacs-cold"))
         (cold-path (launcher cold #:target 'void))
         (cold-run (run cold cold-path "build" #:stubs (build-stubs)))
         (warm (made-machine "emacs-warm"))
         (warm-path (launcher warm #:target 'void)))
    (run warm warm-path "build" #:stubs (build-stubs))
    (list
     (assert-equal #:expect 0
       #:got (car cold-run)
       #:name "A machine with no tree builds")
     (assert-equal #:expect
       (list "git" "clone" "--depth" "1" (emacs-source-url)
             (machine-bin cold))
       #:got (call-named cold "git")
       #:name "By cloning the repository this tree names, shallowly")
     (assert-true (not (any (lambda (call)
                              (and (string=? (car call) "git")
                                (member "clone" call)))
                            (machine-calls warm)))
       #:name "A tree that is there is not cloned again"))))

(define (rebuild-cases)
  "Return the cases for the verbs that read the tree that is already there."
  (let* ((machine (made-machine "emacs-rebuild"))
         (path (launcher machine #:target 'void)))
    (call-with-output-file (format #f "~a/Makefile" (machine-bin machine))
                           (lambda (port) (display "all:" port)))
    (let ((result (run machine path "rebuild" #:stubs (build-stubs))))
      (list
       (assert-equal #:expect 0
         #:got (car result)
         #:name "A rebuild finishes")
       (assert-equal #:expect
         (list "make" "-C" (machine-bin machine) "clean")
         #:got (call-named machine "make")
         #:name "It cleans the tree before it configures it, without borrowing root")
       (assert-equal #:expect
         '("git" "git" "make" "configure" "make" "make" "emacs")
         #:got (map program-of (machine-calls machine))
         #:name "Fetch, clean, configure, compile, install, version")))))

(define (refusal-cases)
  "Return the cases for the verbs that need a tree and must not invent one."
  (let* ((machine (made-machine "emacs-refusal"))
         (path (launcher machine #:target 'void))
         (reinstall (run machine path "reinstall" #:stubs (build-stubs)))
         (uninstall (run machine path "uninstall" #:stubs (build-stubs))))
    (list
     (assert-equal #:expect 1
       #:got (car reinstall)
       #:name "A reinstall with no build tree fails")
     (assert-true (contains? (cdr reinstall) "run 'build' instead")
       #:name "And says which verb to run")
     (assert-equal #:expect '()
       #:got (machine-calls machine)
       #:name "Without running anything")
     (assert-equal #:expect 1
       #:got (car uninstall)
       #:name "An uninstall with no build tree fails")
     (assert-true (contains? (cdr uninstall) "nothing to uninstall from")
       #:name "And says there is nothing to take back"))))

(define (installed-verb-cases)
  "Return the cases for the verbs that run on a tree that is there."
  (let* ((machine (made-machine "emacs-installed"))
         (path (launcher machine #:target 'void)))
    (call-with-output-file (format #f "~a/Makefile" (machine-bin machine))
                           (lambda (port) (display "all:" port)))
    (let* ((reinstall (run machine path "reinstall" #:stubs (build-stubs)))
           (reinstall-calls (machine-calls machine))
           (uninstall (run machine path "uninstall" #:stubs (build-stubs))))
      (list
       (assert-equal #:expect 0
         #:got (car reinstall)
         #:name "A reinstall installs again")
       (assert-equal #:expect
         (append (escalation) (list "make" "-C" (machine-bin machine) "install"))
         #:got (car reinstall-calls)
         #:name "From the tree that is there")
       (assert-equal #:expect 0
         #:got (car uninstall)
         #:name "An uninstall takes the editor back")
       (assert-equal #:expect
         (append (escalation) (list "make" "-C" (machine-bin machine) "uninstall"))
         #:got (call-named machine "make")
         #:name "With make uninstall, which leaves the distribution's copy alone")
       (assert-true (contains? (cdr uninstall) "the built editor is gone")
         #:name "And says what is left on PATH")))))

(define (clean-cases)
  "Return the cases for the clean verb: one transaction, and the tree."
  (let* ((machine (made-machine "emacs-clean"))
         (path (launcher machine #:target 'void #:keep '("git"))))
    (let ((result (run machine path "clean" #:stubs (manager-stubs))))
      (list
       (assert-equal #:expect 0
         #:got (car result)
         #:name "The clean finishes")
       (assert-equal #:expect 1
         #:got (length (calls-named machine "xbps-remove"))
         #:name "The build packages go in one transaction, so xbps orders them")
       (assert-equal #:expect
         (append (escalation)
                 (list "xbps-remove" "-R" "-y")
                 (remove (lambda (name) (string=? name "git"))
                         (emacs-void-build-packages)))
         #:got (first (calls-named machine "xbps-remove"))
         #:name "With -R, so the headers the build pulled in go with them")
       (assert-true (not (any (lambda (call) (member "git" call))
                              (calls-named machine "xbps-remove")))
         #:name "And the package the caller keeps is not removed")
       (assert-equal #:expect
         (list "rm" "-rf" "--" (machine-bin machine))
         #:got (call-named machine "rm")
         #:name "A tree the caller does not keep is deleted")
       (assert-true (contains? (cdr result) "the build dependencies are gone")
         #:name "And the editor is left in place")))))

(define (kept-tree-cases)
  "Return the case for a build tree the caller hands over as a mount."
  (let* ((machine (made-machine "emacs-mounted"))
         (path (launcher machine #:target 'void))
         (run (run machine path "clean"
                   #:stubs '(("xbps-install" "exit 0")
                             ("xbps-remove" "exit 0")
                             ("sudo" "exit 0")
                             ("mountpoint" "exit 0")))))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "The clean finishes")
     (assert-true (not (call-named machine "rm"))
       #:name "And does not delete a tree that belongs to the caller")
     (assert-true (contains? (cdr run) "the build tree is kept")
       #:name "It says the tree is kept, rather than keeping a compiler quietly"))))

(define (distribution-cases)
  "Return the cases for a render made for one distribution.

A render for one target names that target's manager and no other: the Debian
medium carries a launcher, and a medium whose build instructions include
xbps-remove is a medium that asks for a command it does not have.
  "
  (let* ((debian (made-machine "emacs-debian"))
         (debian-path (launcher debian #:target 'debian))
         (debian-run (run debian debian-path "clean" #:stubs (manager-stubs)))
         (void (made-machine "emacs-void"))
         (void-path (launcher void #:target 'void))
         (either (made-machine "emacs-either"))
         (either-path (launcher either #:target 'any)))
    (run void void-path "clean" #:stubs (manager-stubs))
    (run either either-path "clean" #:stubs (manager-stubs))
    (list
     (assert-equal #:expect 0
       #:got (car debian-run)
       #:name "The Debian clean finishes")
     (assert-true (if (call-named debian "apt-get") #t #f)
       #:name "It removes with apt")
     (assert-true (not (call-named debian "xbps-remove"))
       #:name "And never asks a Debian machine for xbps-remove")
     (assert-true (not (call-named void "apt-get"))
       #:name "A Void render names no Debian command")
     (assert-equal #:expect
       (append (escalation) (list "apt-get" "remove" "-y" "build-essential"))
       #:got (call-named debian "apt-get")
       #:name "One Debian removal per name, in Debian's words")
     (assert-true (if (call-named either "xbps-remove") #t #f)
       #:name
       (string-append "A machine that names no distribution asks xbps first,"
                      " as it is the one on PATH")))))

(define (space-cases)
  "Return the case for a prefix with a space in it.

The old script quoted the value into a shell word; the argument vector needs no
quoting, and the proof is that configure receives the prefix as one argument.
  "
  (let* ((machine (made-machine "emacs-spaced"))
         (prefix (format #f "~a/emacs build" (machine-root machine))))
    (parameterize ((emacs-build-dir (machine-bin machine))
                   (emacs-prefix prefix))
      (let* ((path (render-script! machine "heks-emacs-build"
                                   (emacs-build-script #:target 'void)))
             (run (run machine path "build" #:stubs (build-stubs))))
        (list
         (assert-equal #:expect 0
           #:got (car run)
           #:name "A build with a space in the prefix finishes")
         (assert-true (if (member (format #f "--prefix=~a" prefix)
                                  (call-named machine "configure"))
                        #t #f)
           #:name "And configure is handed the prefix as one argument"))))))

(define (status-cases)
  "Return the cases for the verb that only reports."
  (let* ((machine (made-machine "emacs-status"))
         (path (launcher machine #:target 'void))
         (run (run machine path "status" #:stubs (build-stubs))))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "Status finishes")
     (assert-true (contains? (cdr run) (machine-bin machine))
       #:name "And names the source tree")
     (assert-true (contains? (cdr run) "GNU Emacs 31.0.50")
       #:name "And the version the built editor answers")
     (assert-equal #:expect '()
       #:got (append (calls-named machine "git") (calls-named machine "make"))
       #:name "Without building anything"))))

(define (throwaway-cases)
  "Return the case for the render an image carries."
  (let* ((machine (made-machine "emacs-throwaway"))
         (path (launcher machine #:target 'void #:keep-source? #f))
         (run (run machine path "status" #:stubs (build-stubs))))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "The image's launcher runs")
     (assert-true (contains? (cdr run) "/var/tmp/")
       #:name "And builds in a directory the medium can throw away"))))

(define (data-cases)
  "Return the cases for the lists the renderer owns and the program reads."
  (let ((void (emacs-void-build-packages))
        (debian (emacs-debian-build-packages))
        (flags (emacs-configure-flags)))
    (list
     (assert-true (contains? (emacs-source-url) "emacs-mirror/emacs")
       #:name "The source is the mirror on GitHub, the one that answers")
     (assert-equal #:expect "/usr/local"
       #:got (emacs-prefix)
       #:name "The editor installs into /usr/local, where it wins over the distribution's")
     (assert-equal #:expect
       (format #f "~a/bin/emacs" (emacs-prefix))
       #:got (emacs-command)
       #:name "And the command that runs it is the prefix's")
     (assert-true (if (member "--prefix=/usr/local" flags) #t #f)
       #:name "The configure line names the prefix")
     (assert-true (if (member "--with-native-compilation=aot" flags) #t #f)
       #:name "Native compilation ahead of time")
     (assert-true (if (member "--with-tree-sitter" flags) #t #f)
       #:name "Tree-sitter, for structural editing")
     (assert-true (if (member "--with-pgtk" flags) #t #f)
       #:name "The pure GTK build, so the session needs no Xwayland")
     (assert-true (if (member "libgccjit-devel" void) #t #f)
       #:name "Void's name for the compiler native compilation needs")
     (assert-true (if (member "libgccjit-14-dev" debian) #t #f)
       #:name "And Debian trixie's, which is gcc 14's")
     (assert-true (if (member "libmagick-devel" void) #t #f)
       #:name "Void splits ImageMagick, and the build asks for the headers")
     ;; What the built editor links, as the packages that carry it.  Nothing in
     ;; xbps' database says the editor needs them - it is not a Void package - so
     ;; the image's own list is what makes them installed by name, and that is
     ;; what the clean's recursive removal leaves alone.
     (assert-equal #:expect
       '("libgccjit" "tree-sitter" "gtk+3" "librsvg" "sqlite" "gnutls"
         "dbus-libs" "libmagick" "libxml2" "jansson" "libharfbuzz"
         "ncurses-libs")
       #:got (emacs-void-runtime-packages)
       #:name "The libraries the editor links are named, one per -devel package")
     (assert-equal #:expect '()
       #:got (lset-intersection string=?
                                (emacs-void-runtime-packages)
                                (emacs-void-build-packages))
       #:name "And none of them is a package the clean removes")
     (assert-true (if (member "libmagickwand-dev" debian) #t #f)
       #:name "Debian spells the whole of it in one package")
     (assert-true (if (member "mailutils" debian) #t #f)
       #:name "Mailutils is Debian's, and the program asks for it where movemail is")
     (assert-equal #:expect 1
       #:got (length (emacs-build-clean-argv 'xbps void))
       #:name "The clean is one transaction, so the order is the manager's")
     (assert-equal #:expect
       (list (list "apt-get" "update" "-qq")
             (append (list "apt-get" "install" "-y" "--no-install-recommends")
                     debian))
       #:got (emacs-build-dependency-argv 'apt debian)
       #:name "Debian's dependency step refreshes the index, then installs"))))

(define (jobs-cases)
  "Return the case for the number of compiler jobs.

The override is asserted by the build cases, which run with @env{JOBS}=4 and read
@code{-j 4} from the argument vector.  This is the fallback, and it has to answer
a number whether or not the machine answers: a value that is not one is not a
reason to stop the build.
  "
  (list (assert-true (if (> (emacs-build-jobs) 0) #t #f)
          #:name "A machine that is asked for jobs answers with one or more")))

(define (action-cases)
  "Return the cases for the file a task installs and runs."
  (let ((home (or (getenv "HOME") "/tmp")))
    (list
     (assert-equal #:expect (format #f "~a/.local/bin/heks-emacs-build" home)
       #:got (emacs-build-script-path)
       #:name "The launcher is written into ~/.local/bin, where the session looks")
     (assert-equal #:expect "heks-emacs-build"
       #:got (emacs-build-script-filename)
       #:name "Under the name a task writes")
     (assert-true (string-prefix? "#!/usr/bin/env bash" (emacs-build-script))
       #:name "And it is the launcher every other program of this tree wears")
     (assert-true (contains? (emacs-build-script) "emacs-build-main")
       #:name "Which names the program it runs"))))

(define (spec)
  ;; Sequential, and not for speed: the suite parameterizes the build directory
  ;; and the prefix, and a parameterized environment is not fiber-local - two
  ;; cases at once would each render with the other's prefix.
  (veritas-run #:concurrent? #f
    (suite "GNU Emacs from master" #:concurrent? #f
      (test "The Recipe Runs In The Order It Must" (recipe-cases))
      (test "A Cold Tree Is Cloned, A Warm One Fetched" (source-cases))
      (test "A Rebuild Cleans The Tree It Has" (rebuild-cases))
      (test "A Verb With No Tree Refuses" (refusal-cases))
      (test "The Verbs On A Tree That Is There" (installed-verb-cases))
      (test "The Clean Is One Package At A Time" (clean-cases))
      (test "A Mounted Tree Is Kept" (kept-tree-cases))
      (test "A Render Names One Distribution" (distribution-cases))
      (test "A Prefix With A Space Is One Argument" (space-cases))
      (test "Status Says Where The Editor Is" (status-cases))
      (test "An Image Builds In A Throwaway Directory" (throwaway-cases))
      (test "The Data The Renderer Owns" (data-cases))
      (test "Jobs" (jobs-cases))
      (test "The File A Task Installs" (action-cases)))))

;;; emacs-spec.scm ends here
