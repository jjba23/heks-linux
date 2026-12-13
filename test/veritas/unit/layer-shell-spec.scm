;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux layer-shell) and (heks-linux layer-shell-build).
;;
;; The library is built by one program, and the program is the whole recipe: the
;; tag it fetches, the prefix it installs into, the tools it refuses without, and
;; the version check it ends on.  These cases run it - the launcher goes into a
;; scratch machine's @file{bin}, `guile' is the real interpreter, and
;; `pkg-config', `meson', `sudo' and the package databases are stubs that record
;; their argv - because a recipe that is wrong is discovered by @command{loka}
;; failing to link, or by Bálkr crashing under wlroots, not by reading a string
;; back.  Nothing here installs into @file{/usr/local}: the stubs are the machine.

;;; Code:

(define-module (veritas unit layer-shell-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux layer-shell)
  #:use-module (heks-linux layer-shell-build)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (call-named machine name)
  "Return the first call @var{machine} recorded whose first word is @var{name}."
  (find (lambda (call) (string=? (car call) name))
        (machine-calls machine)))

(define (calls-named machine name)
  "Return the calls @var{machine} recorded to @var{name}."
  (filter (lambda (call) (string=? (car call) name))
          (machine-calls machine)))

(define (call-to machine program)
  "Return the first call @var{machine} recorded that names @var{program} anywhere.

An install goes through @command{sudo}, so the program is the second word of the
call; the escalation is part of the vector under test.
  "
  (find (lambda (call) (member program call))
        (machine-calls machine)))

(define (index-of-call machine predicate)
  "Return the position of the first call @var{machine} matching @var{predicate}."
  (list-index predicate (machine-calls machine)))

;; The pkg-config stub answers with the version of the library that is on the
;; linker's path: the one installed by an earlier run of this recipe (the marker
;; file the sudo stub creates), else the one the case says is there, else
;; nothing.  A real pkg-config prints the version of a .pc file; this is the same
;; question with the file replaced by the answer.
(define (pkg-config-stub)
  "case \"$*\" in
    *--exists*) exit 0 ;;
    *--modversion*)
      if [ -f \"$HEKS_SPEC_INSTALLED\" ]; then
        printf '%s\\n' \"$HEKS_SPEC_AFTER\"
      elif [ -n \"${HEKS_SPEC_BEFORE:-}\" ]; then
        printf '%s\\n' \"$HEKS_SPEC_BEFORE\"
      else
        exit 1
      fi
      ;;
esac
exit 0")

(define* (build-stubs machine #:key (database "1.0.4_2"))
  "Return the stubs a build runs, with the database answering @var{database}.

The database stub is the second answer @code{layer-shell-current-version} falls
back on, and its spelling carries the distribution's release suffix - which the
recipe strips before it compares.
  "
  `(("meson" "exit 0")
    ("ninja" "exit 0")
    ("cc" "exit 0")
    ("git" "exit 0")
    ("sudo" ,(string-append
              "if [ \"$1\" = meson ] && [ \"$2\" = install ]; then"
              " touch \"$HEKS_SPEC_INSTALLED\"; fi; exit 0"))
    ("ldconfig" "exit 0")
    ("pkg-config" ,(pkg-config-stub))
    ("xbps-query" ,(format #f "printf '%s\\n' ~a" database))
    ("rm" "exit 0")
    ("mkdir" "exit 0")))

(define (constructed-machine name)
  "Return a scratch machine with a cache directory for the build tree."
  (let ((machine (test-machine name)))
    (mkdir (format #f "~a/cache" (machine-home machine)))
    machine))

(define* (launcher machine
                   #:key
                   (prefix (machine-root machine))
                   (min-version "1.2"))
  "Write @var{machine}'s launcher, with the cache under its home, and return it."
  (parameterize ((layer-shell-build-dir
                  (format #f "~a/cache" (machine-home machine)))
                 (layer-shell-prefix prefix)
                 (layer-shell-minimum-version min-version))
    (render-script! machine "heks-layer-shell-build"
                    (layer-shell-build-script))))

(define* (run machine path verb
              #:key
              (stubs '())
              (before #f)
              (installed #f)
              (after "1.2.0")
              (without '()))
  "Run @var{verb} on the launcher at @var{path}, playing a machine with @var{stubs}."
  (machine-run machine path (list verb)
               #:stubs stubs
               #:env (append (list (string-append "HEKS_LINUX_CLONE=" (getcwd))
                                   (string-append "HEKS_SPEC_AFTER=" after))
                             (if before
                               (list (string-append "HEKS_SPEC_BEFORE=" before))
                               '())
                             (if installed
                               (list (string-append "HEKS_SPEC_INSTALLED="
                                                    (machine-path machine
                                                                  "installed")))
                               '()))
               #:without without))

(define (recipe-cases)
  "Return the cases for the commands a cold build runs, in the order it runs them."
  (let* ((machine (constructed-machine "layer-shell-build"))
         (path (launcher machine))
         (run (run machine path "build"
                   #:stubs (build-stubs machine) #:installed #t)))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "The build finishes")
     ;; The linker's answer first: pkg-config is the build's own question, and
     ;; the database is only asked when no .pc file answers.  A machine that
     ;; already ran this recipe has the prefix's version installed and an older
     ;; one in the database, and asking the database first would rebuild a
     ;; library that is already there.
     (assert-equal #:expect
       '(("pkg-config" "--modversion" "gtk4-layer-shell-0")
         ("xbps-query" "-p" "pkgver" "gtk4-layer-shell"))
       #:got (take (machine-calls machine) 2)
       #:name "pkg-config is asked before the package database")
     (assert-equal #:expect
       (list "rm" "-rf" "--" (format #f "~a/cache" (machine-home machine)))
       #:got (call-named machine "rm")
       #:name "The scratch tree is cleaned before the clone")
     (assert-equal #:expect
       (list "git" "clone" "--depth" "1" "--branch" "v1.2.0"
             (layer-shell-source-url)
             (format #f "~a/cache/src" (machine-home machine)))
       #:got (call-named machine "git")
       #:name "The pinned tag is cloned, shallowly, into the recipe's own cache")
     (assert-equal #:expect
       (list "meson" "setup"
             (format #f "~a/cache/src/build" (machine-home machine))
             (format #f "~a/cache/src" (machine-home machine))
             (format #f "--prefix=~a" (machine-root machine))
             "--libdir=lib"
             "-Dvapi=false"
             "-Dintrospection=false")
       #:got (call-named machine "meson")
       #:name "The configure line is the one this tree wrote down, one word per option")
     (assert-equal #:expect
       (list "meson" "compile" "-C"
             (format #f "~a/cache/src/build" (machine-home machine)))
       #:got (second (calls-named machine "meson"))
       #:name "The compile is meson's, in the build directory it configured")
     (assert-equal #:expect
       (list "sudo" "meson" "install" "-C"
             (format #f "~a/cache/src/build" (machine-home machine)))
       #:got (call-named machine "sudo")
       #:name "The install is the one step that escalates")
     (assert-equal #:expect '("sudo" "ldconfig")
       #:got (second (calls-named machine "sudo"))
       #:name "And the loader is told the file arrived, so the programs link")
     (assert-true (contains? (cdr run) "is at least 1.2")
       #:name "The build ends on the version check, not before it")
     (assert-true (contains? (cdr run) "loka and balkr are unblocked")
       #:name "And says the two programs this recipe exists for are unblocked"))))

(define (fresh-cases)
  "Return the case for a machine whose library is already new enough."
  (let* ((machine (constructed-machine "layer-shell-fresh"))
         (path (launcher machine))
         (run (run machine path "build" #:stubs (build-stubs machine)
                   #:before "1.3.0")))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "A machine with a new enough library succeeds")
     (assert-true (contains? (cdr run) "nothing to build on this machine")
       #:name "And says there is nothing to build")
     (assert-true (not (call-named machine "git"))
       #:name "So nothing is fetched")
     (assert-true (not (call-named machine "meson"))
       #:name "And nothing is compiled"))))

(define (tool-cases)
  "Return the case for a machine that cannot build: the tools come first."
  (let* ((machine (constructed-machine "layer-shell-tools"))
         (path (launcher machine))
         (run (run machine path "build"
                   #:stubs (filter (lambda (stub)
                                     (not (string=? (car stub) "meson")))
                                   (build-stubs machine))
                   #:without '("meson"))))
    (list
     (assert-equal #:expect 1
       #:got (car run)
       #:name "A machine without meson fails")
     (assert-true (contains? (cdr run) "missing build tools: meson")
       #:name "Naming the tool first")
     (assert-true (contains? (cdr run) "sudo apt-get install -y build-essential")
       #:name "And the Debian line that carries it, before anything is fetched")
     (assert-true (not (call-named machine "git"))
       #:name "So no tree is cloned"))))

(define (installed! machine)
  "Create the marker @code{machine-run}'s pkg-config stub reads, and return its path."
  (let ((path (machine-path machine "installed")))
    (call-with-output-file path (lambda (port) (display "this run" port)))
    path))

(define (check-cases)
  "Return the cases for the verb that only verifies."
  (let* ((fresh (constructed-machine "layer-shell-check"))
         (fresh-path (launcher fresh))
         (fresh-run (begin
                      (installed! fresh)
                      (run fresh fresh-path "check"
                           #:stubs (build-stubs fresh) #:installed #t)))
         (old (constructed-machine "layer-shell-old"))
         (old-path (launcher old))
         (old-run (begin
                    (installed! old)
                    (run old old-path "check"
                         #:stubs (build-stubs old) #:installed #t
                         #:after "1.1.0"))))
    (list
     (assert-equal #:expect 0
       #:got (car fresh-run)
       #:name "A check on a new enough library succeeds")
     (assert-equal #:expect '()
       #:got (append (calls-named fresh "git") (calls-named fresh "meson"))
       #:name "And builds nothing")
     (assert-true (contains? (cdr fresh-run) "is at least 1.2")
       #:name "It reports the version and the floor")
     (assert-equal #:expect 1
       #:got (car old-run)
       #:name "A check on an old library fails")
     (assert-true (contains? (cdr old-run) "is older than the 1.2")
       #:name "With the version and the floor in the sentence"))))

(define (version-cases)
  "Return the cases for the version comparison, which is not string order."
  (list
   (assert-true (if (layer-shell-version-at-least? "1.10" "1.2") #t #f)
     #:name "1.10 is newer than 1.2, though it sorts before it")
   (assert-true (not (layer-shell-version-at-least? "1.2" "1.10"))
     #:name "And 1.2 is older than 1.10")
   (assert-true (if (layer-shell-version-at-least? "1.2.0" "1.2") #t #f)
     #:name "A missing component is zero, so 1.2.0 is 1.2")
   (assert-true (if (layer-shell-version-at-least? "1.2" "1.2.0") #t #f)
     #:name "Which reads the other way too")
   (assert-true (not (layer-shell-version-at-least? "1.0.4" "1.2"))
     #:name "The release Debian 13 carries is short of the floor")
   (assert-true (not (layer-shell-version-at-least? #f "1.2"))
     #:name "A version nothing answered is not new enough")
   (assert-equal #:expect "1.3.0"
     #:got (layer-shell-upstream-version "1.3.0_2")
     #:name "xbps writes the release after an underscore")
   (assert-equal #:expect "1.0.4"
     #:got (layer-shell-upstream-version "1.0.4-2")
     #:name "And dpkg after a dash")
   (assert-equal #:expect "1.2.0"
     #:got (layer-shell-upstream-version "1.2.0")
     #:name "An upstream version is already upstream's")))

(define (space-cases)
  "Return the case for a prefix with a space in it.

The old script quoted the prefix into a shell word; the argument vector needs no
quoting, and the proof is that meson receives it as one argument.
  "
  (let* ((machine (constructed-machine "layer-shell-spaced"))
         (prefix (format #f "~a/opt/layer shell" (machine-root machine)))
         (path (launcher machine #:prefix prefix))
         (run (run machine path "build"
                   #:stubs (build-stubs machine) #:installed #t)))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "The build with a space in the prefix finishes")
     (assert-true (if (member (format #f "--prefix=~a" prefix)
                              (call-named machine "meson"))
                    #t #f)
       #:name "And the prefix is one argument of meson's"))))

(define (data-cases)
  "Return the cases for the settings the renderer owns."
  (let ((script (layer-shell-build-script)))
    (list
     (assert-equal #:expect "v1.2.0"
       #:got (layer-shell-tag)
       #:name "The tag is pinned, and the pin is v1.2.0")
     (assert-true (contains? (layer-shell-source-url)
                             "github.com/wmww/gtk4-layer-shell")
       #:name "The source is upstream's own repository, not a mirror")
     (assert-equal #:expect "/usr/local"
       #:got (layer-shell-prefix)
       #:name "The prefix is /usr/local, which is what wins over Debian's copy")
     (assert-equal #:expect "1.2"
       #:got (layer-shell-minimum-version)
       #:name "The floor is 1.2, which is what loka's control file demands")
     (assert-true (contains? script "layer-shell-build-main")
       #:name "The launcher names the program it runs")
     (assert-true (string-prefix? "#!/usr/bin/env bash" script)
       #:name "And is the launcher every program of this tree wears")
     (assert-equal #:expect
       (format #f "~a/.local/bin/heks-layer-shell-build"
               (or (getenv "HOME") "/tmp"))
       #:got (layer-shell-script-path)
       #:name "The launcher is written into ~/.local/bin")
     (assert-equal #:expect
       (list "bash" (layer-shell-script-path) "check")
       #:got (layer-shell-action-command "check")
       #:name "The check action is the script run with check as its argument")
     (assert-equal #:expect "build"
       #:got (car (last-pair (layer-shell-action-command "build")))
       #:name "And the build action is the same script with build"))))

(define (action-cases)
  "Return the cases for the two verbs, and nothing else being offered."
  (list
   (assert-equal #:expect '("build" "check")
     #:got layer-shell-verbs
     #:name "The two verbs are the interface")
   (assert-true (contains? (layer-shell-build-script) "layer-shell-build-main")
     #:name "A bare invocation builds, which is the cold path")))

(define (workflow-cases)
  "Return the cases for the Debian job that builds this same library.

The job used to carry its own copy of the seven commands, with a @code{shortcut:}
comment saying that rendering the launcher needed libraries trixie does not
carry.  The recipe is @code{(heks-linux layer-shell-build)} now - guile and
@code{(heks-linux command)}, nothing else - so the job runs the program, and
these cases are what would notice it drifting back into a second copy: the
configure line, the fetch and the pin are the module's and appear nowhere in
the workflow.
  "
  (let ((workflow (file-text ".github/workflows/debian.yml")))
    (list
     (assert-true (contains? workflow "layer-shell-build-main")
       #:name "The Debian job runs the program this module defines")
     (assert-true (contains? workflow "guile --no-auto-compile")
       #:name "Through the interpreter, and not a rendered launcher")
     (assert-true (not (contains? workflow "meson setup"))
       #:name "It carries no copy of the configure line")
     (assert-true (not (contains? workflow "git clone"))
       #:name "Nor of the fetch, so the tag it builds comes from the module")
     (assert-true (not (contains? workflow (layer-shell-tag)))
       #:name "And the pin has one home, which is not the job")
     (assert-true (contains? workflow "useradd")
       #:name "The recipe refuses to run as root, so the job makes a person"))))

(define (file-text path)
  "Return everything @var{path} holds, as a string."
  (let ((port (open-input-file path)))
    (let loop ((lines '()) (line (read-line port)))
      (if (eof-object? line)
        (begin (close-port port) (string-concatenate-reverse lines))
        (loop (cons (string-append line "\n") lines) (read-line port))))))

(define (spec)
  ;; The recipe refuses to run as root, and a pipeline runs the suite as root:
  ;; the cases that run it are asked only where a person can.  Everything that
  ;; does not run it - the version comparison, the settings, the page - is asked
  ;; everywhere.
  (veritas-run
    (suite "gtk4-layer-shell from upstream" #:concurrent? #f
      (if (zero? (getuid))
        #f
        (test "The Recipe Fetches, Builds And Installs" (recipe-cases)))
      (if (zero? (getuid))
        #f
        (test "A New Enough Library Is Not Built Again" (fresh-cases)))
      (if (zero? (getuid))
        #f
        (test "The Guards Refuse Before Anything Is Fetched" (tool-cases)))
      (if (zero? (getuid))
        #f
        (test "The Check Verb Verifies And Nothing Else" (check-cases)))
      (test "Versions Are Compared As Versions" (version-cases))
      (if (zero? (getuid))
        #f
        (test "A Prefix With A Space Is One Argument" (space-cases)))
      (test "The Data The Renderer Owns" (data-cases))
      (test "The Action Runs The Verb It Is Given" (action-cases))
      (test "The Debian Job Runs The Recipe" (workflow-cases)))))

;;; layer-shell-spec.scm ends here
