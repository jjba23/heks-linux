;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The compile a reconfigure runs first, as steps and not as a script.
;;
;; `maak compile' used to render a shell script: a `compile_group' function, one
;; background `guild compile' per group, a `wait' per worker and a globbing loop
;; that merged the private caches.  Nothing type-checked it - a mistyped variable
;; became an empty path, and the only reader was a shell - and the spec could only
;; check that the text still held a word.
;;
;; This module is the same work with each step as an argument vector.  The workers
;; are child processes of this one, each running one `guild compile' per file with
;; a bytecode cache of its own, and the merge is `cp -a' over a cache tree the
;; spec lays out.  A worker gets its own cache through `env', not through a shell
;; word, and it is a process rather than a thread because the compiler it runs
;; forks in turn - see `compile-worker'.
;;
;; What is not here is the question of what to compile: `maak' asks it in its own
;; process, because a tree that has not changed should cost nothing at all, and
;; paying for the pinned render shell to be told "nothing to do" is the six
;; seconds a reconfigure used to spend proving it.
;;
;; Two details are load-bearing, and they are the ones the shell had.  A compiling
;; Guile *loads* the modules it imports while other workers may be writing their
;; bytecode, and a worker reading a half-written @file{.go} fails the run; a
;; private cache makes every read see either a finished file or no file at all.
;; One file per invocation, rather than one invocation per group, is what keeps a
;; worker from compiling a module in the same call that loads it: `guild compile
;; a.scm b.scm' where one depends on the other is the other way to get an
;; unbound-variable error out of a cold cache.

;;; Code:

(define-module (heks-linux compile)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 threads)
  #:use-module (srfi srfi-1)
  #:use-module ((system base compile) #:select (compiled-file-name))
  #:use-module (heks-linux command)
  #:export (compile-worker-limit
            compile-worker-count
            compile-work-directory
            compile-cache-directory
            project-path
            compile-source-files
            compile-targets
            split-into-groups
            compile-job-argv
            compile-group?
            compile-worker-argv
            work
            compile-worker
            reap-worker
            cache-directories
            compile-cache-merges
            create-directory
            copy-directory-tree
            remove-directory-tree
            compile-files
            build
            main))

;;; How many `guild compile' workers one compile may run at once.  Measured
;;; rather than guessed: on twelve cores, eight workers took 2.6s and twelve took
;;; 1.9s, because each worker parses its file and the modules it imports from
;;; scratch.  The cap only keeps a very wide machine from starting a Guile per
;;; core for twenty-odd files.
(define compile-worker-limit
  16)

(define (compile-worker-count file-count)
  "Return how many workers to start, for @var{file-count} files.

At least one, at most @code{compile-worker-limit}, and never one per file when
the machine has fewer cores than that."
  (max 1 (min compile-worker-limit (current-processor-count) file-count)))

(define (compile-work-directory)
  "Return the directory this run's workers keep their caches in.

It is one directory per process under @env{TMPDIR}, because a worker's cache is
deleted when the run is over and nothing else may be reading it while it exists."
  (format #f "~a/heks-compile-~a"
          (or (getenv "TMPDIR") "/tmp")
          (getpid)))

(define (compile-cache-directory)
  "Return the cache Guile keeps this tree's bytecode in.

It is the directory a compiled file of this tree already names, and not a second
spelling of the same layout: Guile derives the account's cache from its own rules
- the passwd entry, @env{XDG_CACHE_HOME}, what @command{guix shell} sets up - and
a merge that guessed differently would copy the workers' bytecode somewhere the
next run does not read.  @code{compiled-file-name} is what
@code{compile-targets} reads too, so the two answers cannot disagree."
  (let* ((compiled (compiled-file-name "./src/heks-linux/command.scm"))
         (marker "/guile/ccache/")
         (at (string-contains compiled marker)))
    (or (and at (substring compiled 0 (1- (+ at (string-length marker)))))
      (error "compile: Guile's bytecode cache is not laid out as guile/ccache"
             compiled))))

(define (project-path)
  "Return the working directory the way the bytecode cache spells it.

The cache mirrors the source tree without its leading slash -
@file{$XDG_CACHE_HOME/guile/ccache/@var{abi}/home/me/project/src} - so a merge
that names the project with a slash in front of it copies into nothing."
  (let ((directory (getcwd)))
    (if (string-prefix? "/" directory)
      (substring directory 1)
      directory)))

(define (split-into-groups files groups)
  "Split @var{files} into at most @var{groups} contiguous groups of equal size.

A group is one worker's queue: the worker compiles its files in that order, so
the split is contiguous rather than round-robin to keep related modules together."
  (let ((size (ceiling (/ (length files) groups))))
    (let loop
      ((rest files)
       (acc '()))
      (if (null? rest)
        (reverse acc)
        (let ((count (min size
                          (length rest))))
          (loop (drop rest count)
                (cons (take rest count) acc)))))))

(define (compile-job-argv cache file)
  "Return the argv that compiles @var{file} with @var{cache} as its cache.

@command{env} is how a child gets an environment of its own without a shell: the
variable belongs to one worker and not to the other fifteen, and a shell line
built from a path is what this build stopped writing.

@example
(compile-job-argv \"/tmp/work/1\" \"./src/heks-linux/power.scm\")
@result{} (\"env\" \"XDG_CACHE_HOME=/tmp/work/1\" \"guild\" \"compile\"
          \"-L\" \"./src\" \"-W3\" \"./src/heks-linux/power.scm\")
@end example"
  (list "env" (format #f "XDG_CACHE_HOME=~a" cache)
        "guild" "compile" "-L" "./src" "-W3" file))

(define (compile-warning? output)
  "Return @code{#t} when the compiler's @var{output} holds a warning."
  (not (eq? #f (string-contains output "warning:"))))

(define (compile-file? cache file)
  "Compile @var{file} with @var{cache}, and answer whether it compiled clean.

Clean means the compiler exited zero and said nothing: @command{guild compile}
exits zero when it warns, and a warning is the compiler saying something in the
file is wrong - a variable that is not bound, a format string it cannot read.  A
gate that read only the status passed a tree whose code failed at run time.

What the compiler said is printed on this process's standard error either way, so
a warning is still read by the person at the terminal - it is now also the reason
the compile is red.  The stub that stands in for the compiler in the spec prints
its own line, and that is printed here too rather than swallowed."
  (let* ((result (command-capture (compile-job-argv cache file)
                                  #:stderr "/dev/fd/1"))
         (output (cdr result)))
    (unless (string-null? output)
      (display output (current-error-port))
      (force-output (current-error-port)))
    (and (zero? (car result))
      (not (compile-warning? output)))))

(define (compile-group? cache files)
  "Compile @var{files} one at a time, and return @code{#t} when every one did.

The first failure ends the group and not the run: the other workers are still
compiling, and the summary at the end is the one place that says a worker did.  A
file the compiler warned about is one of the failures."
  (every (lambda (file) (compile-file? cache file)) files))

(define (compile-worker-argv cache files)
  "Return the argv that compiles @var{files} as one worker with @var{cache}.

The worker is a @command{guile} of its own and not a thread: a worker runs a
compiler that forks in turn, and a fork made from inside a thread is the one the
notes in @file{HACKING.org} warn about.  A process of its own is also what makes
the private cache private - the modules a worker loads are read, and written,
where nobody else is looking.

@example
(compile-worker-argv \"/tmp/work/1\" '(\"./src/heks-linux/power.scm\"))
@end example"
  (append (list "guile" "--no-auto-compile" "-L" "./src" "-c"
                "((@ (heks-linux compile) work) (cdr (command-line)))"
                cache)
          files))

(define (work args)
  "Compile one worker's queue and leave with its status.

@var{args} is @code{(command-line)}'s tail: the worker's cache directory and then
the files it was given.  It is the entry point of a worker process, which is a
program and not a library call - see @code{compile-worker-argv}."
  (exit (if (compile-group? (car args) (cdr args)) 0 1)))

(define (compile-worker cache files)
  "Start a worker for @var{files} with @var{cache} as its cache, and return its pid.

The parent starts every worker before waiting for any, which is what makes them
run at once; the streams are the ones this process has, so a compiler's warnings
arrive as they are written."
  (force-output)
  (let ((argv (compile-worker-argv cache files)))
    (let ((pid (primitive-fork)))
      (if (zero? pid)
        (begin
          (catch #t
                 (lambda () (apply execlp (car argv) argv))
                 (lambda (key . args) (primitive-exit 127)))
          (primitive-exit 127))
        pid))))

(define (reap-worker pid)
  "Wait for @var{pid} and return @code{#t} when it exited zero."
  (let ((code (status:exit-val (cdr (waitpid pid 0)))))
    (and code (zero? code))))

(define (cache-directories directory)
  "Return the ABI directories under @var{directory}, sorted.

A cache is one directory per Guile ABI - @file{3.0-LE-8-4.7} and the like - and a
directory with no @file{src} under the project is a worker that wrote nothing
there."
  (let ((ccache (format #f "~a/guile/ccache" directory)))
    (if (file-exists? ccache)
      (sort (filter (lambda (name)
                      (not (member name '("." ".."))))
                    (scandir ccache))
            string<?)
      '())))

(define (compile-source-files)
  "Return the project's module files, sorted, as paths from the project root.

Every module of the tree, at whatever depth it sits.  The modules under
@file{src/heks-linux/packages} and @file{src/heks-linux/image} are compiled by
this same gate: a walk that stopped at the top level left the nine files the
reconfiguration and the media builders live in out of every compile, so a
mistyped variable in them was never read by anything."
  (sort (let walk
          ((directory "./src/heks-linux"))
          (append-map (lambda (name)
                        (let ((path (format #f "~a/~a" directory name)))
                          (if (eq? 'directory (stat:type (stat path)))
                            (walk path)
                            (if (string-suffix? ".scm" name)
                              (list path)
                              '()))))
                      (remove (lambda (name) (member name '("." "..")))
                              (scandir directory))))
        string<?))

(define (compile-targets)
  "Return the module files whose bytecode is missing or out of date.

A file is out of date when its compiled form is older than the newest source in
the tree, and not merely when it is older than itself.  A macro change is a
change to every file that expands it, and Guile does not record what a compiled
file was built from - so one edit recompiles the tree rather than leaving a stale
importer behind.  Nothing edited means nothing to compile, which is the state a
reconfigure is usually in: that is the six seconds it used to spend proving it.

The answer is this process's own - @code{compiled-file-name} spells the cache the
way the Guile asking spells it - which is why the question is asked here, in the
shell that compiles, and not by the task runner: a cache is laid out per ABI, and
the runner's Guile is not the compiler's."
  (let* ((files (compile-source-files))
         (newest (apply max
                        (map (compose stat:mtime stat) files))))
    (filter (lambda (file)
              (let ((go (compiled-file-name file)))
                (or (not (file-exists? go))
                  (< (stat:mtime (stat go)) newest))))
            files)))

(define (create-directory path)
  "Create @var{path} and its parents, the way @command{mkdir} -p does.

Guile's @code{mkdir} makes one directory and needs the parent to be there, so a
worker's cache path is made a component at a time."
  (unless (file-exists? path)
    (let ((parent (dirname path)))
      (unless (string=? parent path)
        (create-directory parent)))
    (catch 'system-error
           (lambda () (mkdir path))
           (lambda (key . args) #f))))

(define (copy-file-atomic source target)
  "Copy @var{source} over @var{target} by writing beside it and renaming it there.

A plain copy truncates the target before writing it, and the process doing the
merge is the one that loaded this tree's modules from the very cache it is
writing: Guile maps a compiled file when it loads it, so a file truncated under a
live mapping is a program executing whatever is in that file now.  A rename swaps
the directory entry instead, which leaves the mapping of the old file whole."
  (let ((temporary (format #f "~a.heks-~a" target (getpid))))
    (copy-file source temporary)
    (rename-file temporary target)))

(define (copy-directory-tree source target)
  "Copy every file under @var{source} into @var{target}, making it as it goes.

This is the merge's whole file-manipulation step, and it is Scheme rather than
`cp -a' on purpose: a fork made by a process that has already forked its workers
is what the notes in @file{HACKING.org} warn about, and a walk of a cache tree is
a case a spec can lay out and read back."
  (create-directory target)
  (for-each (lambda (name)
              (let ((from (format #f "~a/~a" source name))
                    (to (format #f "~a/~a" target name)))
                (if (eq? 'directory (stat:type (stat from)))
                  (copy-directory-tree from to)
                  (copy-file-atomic from to))))
            (filter (lambda (name)
                      (not (member name '("." ".."))))
                    (scandir source))))

(define (remove-directory-tree path)
  "Delete @var{path} and everything below it."
  (if (eq? 'directory (stat:type (stat path)))
    (begin
      (for-each (lambda (name)
                  (unless (member name '("." ".."))
                    (remove-directory-tree (format #f "~a/~a" path name))))
                (scandir path))
      (rmdir path))
    (delete-file path)))

(define (compile-cache-merges caches cache project)
  "Return the @code{(built . target)} pairs that merge the workers into @var{cache}.

Each worker compiled into a cache of its own so that no two of them read a
half-written file; the shared cache is what every later run reads, so what each
worker produced is copied into it.  @var{project} is the working directory in the
form the cache spells it - see @code{project-path}."
  (append-map (lambda (directory)
                (append-map (lambda (abi)
                              (let ((built (format #f "~a/guile/ccache/~a/~a/src"
                                                   directory abi project))
                                    (target (format #f "~a/~a/~a/src" cache abi project)))
                                (if (file-exists? built)
                                  (list (cons built target))
                                  '())))
                            (cache-directories directory)))
              caches))

(define* (compile-files files #:key (port (current-output-port)))
  "Compile @var{files} in parallel workers, merge their caches, and answer #t
when every worker compiled every file it was given.

The return value is the run's result and not a printed line: `main' asks for it
to decide its exit status, and the workers' own output - the warnings and the
errors of a compiler - goes to the terminal as it is written."
  (let* ((count (compile-worker-count (length files)))
         (groups (split-into-groups files count))
         (work (compile-work-directory))
         (caches (map (lambda (index) (format #f "~a/~a" work index))
                      (iota count 1))))
    (for-each create-directory (cons work caches))
    (let* ((pids (map compile-worker caches groups))
           ;; Every worker is waited for before anything else happens: a merge
           ;; that went ahead of one still compiling would copy a half-written
           ;; cache and then delete it under the worker.
           (results (map reap-worker pids))
           (ok? (every (lambda (result) result) results)))
      (for-each (lambda (merge)
                  (copy-directory-tree (car merge) (cdr merge)))
                (compile-cache-merges caches (compile-cache-directory) (project-path)))
      (remove-directory-tree work)
      (unless ok?
        (format port
                "compile: a worker did not finish, so the tree is not compiled~%"))
      ok?)))

(define* (build #:key (port (current-output-port)))
  "Compile what is out of date, and answer whether the tree is compiled.

Nothing to do is the usual answer: a reconfigure runs this first, and a tree
whose sources are untouched has nothing to compile."
  (let ((stale (compile-targets)))
    (if (null? stale)
      (begin
        (format port "compile: every module is up to date~%")
        #t)
      (begin
        (format port "compile: ~a of ~a module(s) need it~%"
                (length stale)
                (length (compile-source-files)))
        (compile-files stale #:port port)))))

(define (main args)
  "Compile the tree and leave with the status of the compile.

@var{args} is @code{(command-line)}: the status is the whole answer, because the
program prints the workers' output itself."
  (exit (if (build) 0 1)))

;;; compile.scm ends here
