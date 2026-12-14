;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for @code{(heks-linux compile)}, the program `maak compile' runs.
;;
;; The compile used to be a shell script rendered from a string, and the cases
;; read the text back: that a `for' loop existed, that a `wait' was there.  A
;; string assertion cannot see whether the workers were handed one file each, or
;; whether their bytecode was merged where the next run looks for it.  So the
;; program is run instead, on a machine whose @command{guild} is a stub that
;; records its argv and writes the @file{.go} a compiler would have written -
;; and the cases read the calls and the tree that came out of them.

;;; Code:

(define-module (veritas unit compile-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux compile)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module ((system base compile) #:select (compiled-file-name))
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (and (string-contains haystack needle) #t))

(define (calls-named machine name)
  "Return the calls @var{machine} recorded to @var{name}."
  (filter (lambda (call) (string=? (car call) name))
          (machine-calls machine)))

(define (cache-abi)
  "Return the ABI directory Guile keeps this tree's bytecode in.

The stub writes where a compiler would, and a compiler names its directory after
the ABI of the Guile that runs it - so the case asks this Guile rather than
spelling a version and hoping."
  (let loop ((parts (string-split (compiled-file-name "./src/heks-linux/about.scm")
                                  #\/)))
    (cond
      [(null? parts) "3.0-spec"]
      [(string=? (car parts) "ccache") (cadr parts)]
      [else (loop (cdr parts))])))

(define (program machine)
  "Render the program that compiles the tree on @var{machine}, and return its path."
  (render-script! machine "heks-compile-tree"
                  (format #f "exec guile --no-auto-compile -L ~a -c \
'((@ (heks-linux compile) main) (command-line))'"
                          (source-tree "heks-linux/compile"))))

;; The stub writes what a compiler writes and nothing else: one `.go' under its
;; worker's own cache, in the layout the merge walks.  `$XDG_CACHE_HOME' is that
;; cache - the whole reason a job carries it as an environment word - and `$5' is
;; the file, from `guild compile -L ./src -W3 FILE'.  The bytecode goes beside
;; the file it belongs to, at whatever depth that is: the module under
;; `src/heks-linux/packages' is compiled into `packages/', which is where the
;; next run looks for it.
(define (guild-stub)
  "Return the body of the fake compiler, writing where the real one writes."
  (format #f "cache=\"$XDG_CACHE_HOME/guile/ccache/~a/$(p=$(pwd -P); echo ${p#/})/src\"
go=\"$cache/${5#./src/}.go\"
mkdir -p \"$(dirname \"$go\")\"
printf 'bytecode of %s\\n' \"$5\" > \"$go\""
          (cache-abi)))

(define (machine-cache-env machine)
  "Return the environment words that keep @var{machine}'s bytecode its own.

Guile spells the cache from the account running it and not from @env{HOME}, so a
case that left it alone would compile into, and read back, the account running
the suite."
  (list (format #f "XDG_CACHE_HOME=~a/.cache" (machine-home machine))))

(define (merged-cache machine)
  "Return the shared cache @var{machine}'s compile merges its workers into."
  (format #f "~a/.cache/guile/ccache/~a/~a/src/heks-linux"
          (machine-home machine)
          (cache-abi)
          (string-drop (getcwd) 1)))

(define (compiled? path)
  "Return @code{#t} when @var{path} holds the bytecode a stub wrote."
  (and (file-exists? path)
    (contains? (call-with-input-file path get-string-all) "bytecode of")))

(define (tree-cases)
  "Return the cases for what is out of date, which is asked of the compiler's tree."
  (let ((files (compile-source-files)))
    (list
     (assert-true (pair? files)
       #:name "The tree has modules to compile")
     (assert-equal #:expect '()
       #:got (remove (lambda (file)
                       (and (string-prefix? "./src/heks-linux/" file)
                         (string-suffix? ".scm" file)
                         (file-exists? file)))
                     files)
       #:name "Every one of them is a module of src/heks-linux that is there")
     (assert-true (if (every (lambda (file) (member file files)) (compile-targets))
                    #t
                    #f)
       #:name "What needs compiling is a subset of what is there")
     (assert-true
       (if (and (member "./src/heks-linux/packages/nix.scm" files)
             (member "./src/heks-linux/image/debian.scm" files))
         #t
         #f)
       #:name "And the modules in packages/ and image/ are the tree's too"))))

(define (group-cases)
  "Return the cases for the split, which is contiguous and as even as it can be."
  (let ((files (map (lambda (number) (format #f "f~a" number)) (iota 7))))
    (list
     (assert-equal #:expect '(("f0" "f1") ("f2" "f3") ("f4" "f5") ("f6"))
       #:got (split-into-groups files 4)
       #:name "Seven files in four groups are two each, and the rest in the last")
     (assert-equal #:expect (list files)
       #:got (split-into-groups files 1)
       #:name "One group is every file, in order")
     (assert-true (<= 1 (compile-worker-count 3) 3)
       #:name "A worker per file, up to the machine's own count")
     (assert-equal #:expect 1
       #:got (compile-worker-count 0)
       #:name "An empty tree still asks for one worker")
     (assert-true (<= (compile-worker-count 100) compile-worker-limit)
       #:name "And a wide tree is capped rather than one worker per file"))))

(define (argv-cases)
  "Return the cases for the two argv a run is made of."
  (list
   (assert-equal #:expect
     '("env" "XDG_CACHE_HOME=/tmp/work/1" "guild" "compile" "-L" "./src"
       "-W3" "./src/heks-linux/power.scm")
     #:got (compile-job-argv "/tmp/work/1" "./src/heks-linux/power.scm")
     #:name "A job is one file, and its cache is one environment word")
   (assert-equal #:expect
     '("guile" "--no-auto-compile" "-L" "./src" "-c"
       "((@ (heks-linux compile) work) (cdr (command-line)))" "/tmp/work/1"
       "./src/heks-linux/power.scm")
     #:got (compile-worker-argv "/tmp/work/1" '("./src/heks-linux/power.scm"))
     #:name "A worker is the module, its cache, and the files it was given")
   (assert-true (not (string-prefix? "/" (project-path)))
     #:name "The project is spelled the way the cache spells it")
   (assert-true (string-prefix? (compile-cache-directory)
                                (compiled-file-name "./src/heks-linux/about.scm"))
     #:name "And the merge lands in the cache the compiler reads")))

(define (merge-cases)
  "Return the cases for the merge, over a cache tree laid out by the case."
  (let* ((machine (test-machine "compile-merge"))
         (worker (format #f "~a/work/1" (machine-root machine)))
         (shared (format #f "~a/.cache/guile/ccache" (machine-home machine)))
         (built (format #f "~a/guile/ccache/3.0-spec/home/me/project/src"
                        worker))
         (target (format #f "~a/3.0-spec/home/me/project/src" shared))
         (wrote (format #f "~a/heks-linux/power.scm.go" built)))
    (create-directory (dirname wrote))
    (call-with-output-file wrote
                           (lambda (port) (display "bytecode of power" port)))
    (list
     (assert-equal #:expect (list (cons built target))
       #:got (compile-cache-merges (list worker) shared "home/me/project")
       #:name "A worker's cache is merged where the cache spells the project")
     (assert-equal #:expect '()
       #:got (compile-cache-merges (list (format #f "~a/work/2" (machine-root machine)))
                                   shared
                                   "home/me/project")
       #:name "A worker that wrote nothing contributes nothing")
     (let ((merge (car (compile-cache-merges (list worker) shared "home/me/project"))))
       (copy-directory-tree (car merge) (cdr merge))
       (assert-true (compiled? (format #f "~a/heks-linux/power.scm.go" target))
         #:name "And the file it wrote is in the shared cache afterwards")))))

(define (build-cases)
  "Return the cases for a run: the workers, the merge, and a tree that is compiled."
  (let* ((machine (test-machine "compile-build"))
         (script (program machine))
         (run (machine-run machine script '()
                           #:stubs (list (list "guild" (guild-stub)))
                           #:env (machine-cache-env machine)))
         (files (compile-source-files))
         (calls (calls-named machine "guild")))
    (list
     (assert-equal #:expect 0
       #:got (car run)
       #:name "The compile finishes")
     (assert-equal #:expect (length files)
       #:got (length calls)
       #:name "Every module is compiled, one guild invocation each")
     (assert-true (if (every (lambda (call)
                               (and (= 6 (length call))
                                 (member (last call) files)))
                             calls)
                    #t
                    #f)
       #:name "And each invocation is the compile line this recipe states, for one file")
     (assert-true (compiled? (format #f "~a/about.scm.go" (merged-cache machine)))
       #:name "The workers' bytecode is merged where the next run reads it")
     (assert-equal #:expect '()
       #:got (filter (lambda (name) (string-prefix? "heks-compile-" name))
                     (scandir (machine-path machine "tmp")))
       #:name "And no worker's cache is left behind"))))

(define (fresh-cases)
  "Return the case for a compile of a tree that is already compiled."
  (let* ((machine (test-machine "compile-fresh"))
         (script (program machine))
         (first (machine-run machine script '()
                             #:stubs (list (list "guild" (guild-stub)))
                             #:env (machine-cache-env machine)))
         (second (machine-run machine script '()
                              #:stubs (list (list "guild" (guild-stub)))
                              #:env (machine-cache-env machine))))
    (list
     (assert-equal #:expect 0
       #:got (car first)
       #:name "The first run compiles the tree")
     (assert-equal #:expect 0
       #:got (car second)
       #:name "The second one succeeds without doing the work again")
     (assert-true (contains? (cdr second) "every module is up to date")
       #:name "Saying so")
     (assert-equal #:expect '()
       #:got (calls-named machine "guild")
       #:name "And it does not start a compiler at all"))))

(define (failure-cases)
  "Return the cases for a worker that fails, which is a red compile."
  (let* ((machine (test-machine "compile-failure"))
         (script (program machine))
         (run (machine-run machine script '()
                           #:stubs (list (list "guild"
                                               (format #f "~a
if [ \"$5\" = ~a ]; then exit 1; fi"
                                                       (guild-stub)
                                                       (last (compile-source-files)))))
                           #:env (machine-cache-env machine))))
    (list
     (assert-equal #:expect 1
       #:got (car run)
       #:name "A worker that failed makes the compile fail")
     (assert-true (contains? (cdr run) "a worker did not finish")
       #:name "And says the tree is not compiled")
     (assert-true (compiled? (format #f "~a/about.scm.go" (merged-cache machine)))
       #:name "What the other workers produced is still merged"))))

(define (warning-cases)
  "Return the cases for a compiler that warns, which is a red compile.

@command{guild compile} exits zero when it warns, and the warning is the compiler
saying something in the file is wrong - a variable that is not bound, a format
string it cannot read.  A gate that read only the status passed a tree whose code
failed at run time, which is how a missing import survived every compile this
tree ran."
  (let* ((machine (test-machine "compile-warning"))
         (script (program machine))
         (run (machine-run machine script '()
                           #:stubs (list (list "guild"
                                               (format #f "~a
echo ';;; warning: possibly unbound variable' >&2" (guild-stub))))
                           #:env (machine-cache-env machine))))
    (list
     (assert-equal #:expect 1
       #:got (car run)
       #:name "A warning makes the compile fail")
     (assert-true (contains? (cdr run) "possibly unbound variable")
       #:name "And what the compiler said is what is printed")
     (assert-true (contains? (cdr run) "a worker did not finish")
       #:name "Naming the compile that did not finish"))))

(define (spec)
  (veritas-run
    (suite "The compile, as steps and not as a script" #:concurrent? #f
      (test "What Is Out Of Date Is The Tree's Own Files" (tree-cases))
      (test "The Split Is Contiguous And Even" (group-cases))
      (test "A Job Is An Argument Vector" (argv-cases))
      (test "The Merge Is A Walk Of The Workers' Caches" (merge-cases))
      (test "A Run Compiles Every File Once And Merges The Caches" (build-cases))
      (test "A Tree That Is Compiled Is Not Compiled Again" (fresh-cases))
      (test "A Worker That Failed Fails The Compile" (failure-cases))
      (test "A Warning From The Compiler Fails The Compile" (warning-cases)))))

;;; compile-spec.scm ends here
