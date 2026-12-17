;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A machine to run a rendered program on.
;;
;; Half of this tree is shell rendered from strings, and a string assertion
;; passes on a script that would not run: it cannot see the order two commands
;; ran in, the argument vector a program was handed, or whether the exit status
;; was the one the caller checks.  So the program is run instead - with a PATH
;; of stubs in front of it, a scratch @env{HOME} beside it, and a log that says
;; what each stub was called with.
;;
;; snapshots-spec and capture-spec each grew their own copy of that machinery.
;; This is the shared one: @code{test-machine} makes the directories,
;; @code{stub!} writes a program that records its own argv, @code{machine-run}
;; runs a script against them and answers the status and the output, and
;; @code{machine-calls} reads back the calls in the order they were made.
;;
;; Two details are not decoration.  The stub's shebang names bash by absolute
;; path, because the pinned test shell is a Guix container where
;; @file{/usr/bin/env} does not exist and a stub that cannot start records
;; nothing.  And the machine's directories are per case and per process, because
;; the suites run as concurrent tasks and two cases sharing a log is a failure
;; that moves between runs.

;;; Code:

(define-module (veritas support)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (srfi srfi-13)
  #:export (test-machine
            test-machine?
            machine-root
            machine-home
            machine-bin
            machine-log
            machine-path
            render-script!
            stub!
            machine-calls
            machine-calls-until
            machine-run
            find-bash
            make-directories
            source-tree
            with-environment))

(define-record-type <test-machine>
  (%test-machine root)
  test-machine?
  (root machine-root))

(define machine-counter 0)

;; ===========================================
;; The environment a case is handed

(define (with-environment settings thunk)
  "Call @var{thunk} with each variable in @var{settings} set, and put them back.

@var{settings} is an alist of @code{(NAME . VALUE)}; a @code{#f} value takes the
variable out of the environment for as long as @var{thunk} runs.

The variables are put back from a @code{catch} handler and not from a
@code{dynamic-wind}: the runner runs the suite as concurrent fibers, a winder
fires on a fiber switch, and a winder that put @env{PATH} back restored the
machine's real path in the middle of a case that was asking about a machine
without an editor - one run in eight, in a case that passed alone.  A handler
runs when the case is over, which is the only moment the case is over."
  (define (apply-settings pairs)
    (for-each (lambda (setting)
                (if (cdr setting)
                  (setenv (car setting) (cdr setting))
                  (unsetenv (car setting))))
              pairs))
  (let ((before (map (lambda (setting)
                       (cons (car setting) (getenv (car setting))))
                     settings)))
    (apply-settings settings)
    (catch #t
           (lambda ()
             (let ((result (thunk)))
               (apply-settings before)
               result))
           (lambda (key . args)
             (apply-settings before)
             (apply throw key args)))))

(define (make-directories path)
  "Create @var{path} and its parents when they are not there already."
  (unless (file-exists? path)
    (make-directories (dirname path))
    (catch 'system-error
           (lambda () (mkdir path #o700))
           (lambda (key . args) #f))))

(define (test-machine name)
  "Return a scratch machine called @var{name}.

The machine is a directory with @code{home}, @code{bin}, @code{run} and
@code{tmp} in it, and a log of its own.  The counter in the path is not
decoration: the suites run as concurrent tasks, and two cases that asked for one
name would record into one log.

@example
(test-machine \"power\")
@result{} #<test-machine>
@end example"
  (set! machine-counter (+ machine-counter 1))
  (let ((root (format #f "/tmp/heks-spec-~a/~a-~a"
                      (getpid) name machine-counter)))
    (for-each (lambda (directory)
                (make-directories (format #f "~a/~a" root directory)))
              '("home" "bin" "run" "tmp"))
    (%test-machine root)))

(define (machine-home machine)
  "Return @var{machine}'s home directory - the @env{HOME} its programs see."
  (format #f "~a/home" (machine-root machine)))

(define (machine-bin machine)
  "Return @var{machine}'s stub directory - the first entry of its @env{PATH}."
  (format #f "~a/bin" (machine-root machine)))

(define (machine-log machine)
  "Return the file @var{machine}'s stubs record their calls into."
  (format #f "~a/calls.log" (machine-root machine)))

(define (machine-path machine name)
  "Return the path of @var{name} inside @var{machine}'s scratch directory."
  (format #f "~a/~a" (machine-root machine) name))

(define (find-bash)
  "Return the bash this environment can run, by absolute path.

The pinned test shell is a Guix container: @file{/usr/bin/env} is not there, so
a stub whose shebang names it cannot start and records nothing."
  (let loop ((directories (string-split (or (getenv "PATH") "") #\:)))
    (cond
      [(null? directories) "bash"]
      [(file-exists? (format #f "~a/bash" (car directories)))
       (format #f "~a/bash" (car directories))]
      [else (loop (cdr directories))])))

(define (shell-word text)
  "Return @var{text} as one single-quoted shell word."
  (string-append "'"
                 (string-replace-substring text "'" "'\\''")
                 "'"))

(define* (render-script! machine name contents #:key (perms #o755))
  "Write @var{contents} into @var{machine}'s bin as @var{name}.

@var{perms} defaults to @code{#o755}, because the point of these cases is to run
the script: a file the kernel will not execute is a program the suite never
tested.  The bin is where the machine looks for a program, so a script rendered
here is also a script a stub can run by name.

@example
(render-script! (test-machine \"power\") \"heks-power\" (power-script))
@end example"
  (let ((path (format #f "~a/~a" (machine-bin machine) name)))
    (call-with-output-file path
                           (lambda (port)
                             (set-port-encoding! port "UTF-8")
                             (display contents port)))
    (chmod path perms)
    path))

(define (stub! machine name . body)
  "Write a stub called @var{name} into @var{machine}'s bin and return its path.

Every call is appended to the machine's log as NUL-separated words - the name,
then each argument - and an empty word ends the call, so an argument that is a
paragraph keeps its newlines instead of being read as several calls.  A case
therefore asserts the argument vector a program was handed rather than the text
the program printed.  @var{body}, when given, is the shell the stub runs after
recording the call, and the log's path is in @env{HEKS_SPEC_LOG} for it.

The record is one @command{printf} and not two, and that matters where two stubs
are children of one pipeline: a pipeline's stages run at the same time, and two
processes appending a call each in two writes were two processes whose bytes could
interleave - a case then read a call with another program's arguments in the middle
of it, or a call with no name at all.  The trailing empty argument is what ends the
record, so one write carries the name, the arguments and the end of the call.

@example
(stub! machine \"loginctl\" \"exit 1\")
@end example"
  (render-script! machine name
                  (format #f "#!~a
printf '%s\\0' ~a \"$@\" \"\" >> \"$HEKS_SPEC_LOG\"
~a"
                          (find-bash)
                          (shell-word name)
                          (string-join body "\n"))))

(define (split-calls words)
  "Return @var{words} grouped into calls: an empty word ends a call.

The log is one stream of NUL-separated words rather than a line per call, because
an argument may hold a newline - the About window's body does - and a line-based
log would read one call as several.
"
  (let loop ((rest words) (call '()) (calls '()))
    (cond
      [(null? rest)
       (reverse (if (null? call) calls (cons (reverse call) calls)))]
      [(string-null? (car rest))
       (loop (cdr rest) '()
             (if (null? call) calls (cons (reverse call) calls)))]
      [else (loop (cdr rest) (cons (car rest) call) calls)])))

(define (machine-calls machine)
  "Return the calls @var{machine} has recorded, oldest first, as lists of words.

Each word is one argument as the stub received it, so a path with a space in it
is one word here too - which is the question a quoting bug would change - and a
word that holds a newline is still one word.

@example
(machine-calls machine)
@result{} ((\"loginctl\" \"reboot\"))
@end example"
  (let ((log (machine-log machine)))
    (if (file-exists? log)
      (split-calls (string-split (call-with-input-file log get-string-all)
                                 (integer->char 0)))
      '())))

(define* (machine-calls-until machine done? #:key (tries 100))
  "Return the calls @var{machine} records, waiting for @var{done?} to hold.

A script that detaches its work - the bar's menus all do, because Rofi reads
their standard output as its list of rows - exits before the program it started
has run, so the log fills a moment after the answer comes back.  @var{done?} is
asked of the call list on every try, up to @var{tries} of twenty milliseconds;
the last answer is returned either way, so a case that never sees the call
fails on the assertion rather than hanging.

@example
(machine-calls-until machine (lambda (calls) (pair? calls)))
@end example"
  (let loop ((remaining tries))
    (let ((calls (machine-calls machine)))
      (cond
        [(done? calls) calls]
        [(zero? remaining) calls]
        [else (usleep 20000) (loop (1- remaining))]))))

(define (source-tree module)
  "Return the directory the module named @var{module} is loaded from.

A rendered launcher is a program that finds a tree and hands it to an interpreter,
so a case that runs one has to say which tree - and the answer is the one the
launcher itself would find, not a relative path that works from the repository
root and nowhere else.

@var{module} is the module's path below the load path, without the extension:
@code{heks-linux/power}.

@example
(source-tree (symbol->string 'heks-linux/power))
@result{} ./src
@end example"
  (or (find (lambda (directory)
              (file-exists? (format #f "~a/~a.scm" directory module)))
            %load-path)
    "src"))

(define* (machine-run machine script arguments
                      #:key (stubs '()) (env '()) (without '()))
  "Run @var{script} with @var{arguments} on @var{machine}, and answer
@code{(@var{status} . @var{output})}.

@var{stubs} is a list of @code{(@var{name} @var{body})} pairs installed first,
so a case states the machine it is playing against on the line that runs it.
The log is emptied before the run, so a case reads the calls of its own run.

@env{PATH} carries the machine's bin first, and @env{HOME}, @env{XDG_CONFIG_HOME},
@env{XDG_DATA_HOME}, @env{XDG_RUNTIME_DIR} and @env{TMPDIR} are the machine's, so
a script that writes writes into the scratch tree and never into the account
running the suite.  @var{env} adds or overrides single variables, as
@code{NAME=VALUE} words, and @var{without} names programs whose directories are
dropped from the inherited @env{PATH} - which is the only way to play a machine
that does not have one, when the machine running the suite does.  Standard error
is merged into the output, because a script that fails says why on it and that
sentence is the assertion.

@example
(machine-run machine script '(\"reboot\")
             #:stubs '((\"loginctl\" \"exit 0\")))
@end example"
  (let ((log (machine-log machine)))
    (when (file-exists? log)
      (delete-file log))
    (for-each (lambda (stub)
                (stub! machine (car stub) (cadr stub)))
              stubs)
    (let ((path (string-join
                 (cons (machine-bin machine)
                       (remove (lambda (directory)
                                 (any (lambda (program)
                                        (file-exists?
                                         (format #f "~a/~a" directory program)))
                                      without))
                               (string-split (or (getenv "PATH") "") #\:)))
                 ":"))
          (home (machine-home machine)))
      (let* ((child-environment
              (append (list (format #f "PATH=~a" path)
                            (format #f "HEKS_SPEC_LOG=~a" log)
                            (format #f "HOME=~a" home)
                            (format #f "XDG_CONFIG_HOME=~a/.config" home)
                            (format #f "XDG_DATA_HOME=~a/.local/share" home)
                            (format #f "XDG_RUNTIME_DIR=~a"
                                    (machine-path machine "run"))
                            (format #f "TMPDIR=~a" (machine-path machine "tmp")))
                      env))
             (port (apply open-pipe*
                          OPEN_READ
                          (append (list "env")
                                  child-environment
                                  ;; The script is run by bash rather than
                                  ;; through its own shebang: the pinned test
                                  ;; shell has no /usr/bin/env, and half of this
                                  ;; tree's programs name it there.  stderr is
                                  ;; merged rather than dropped, because a
                                  ;; program's own account of why it failed is
                                  ;; what a case about a failure is reading.
                                  (list (find-bash) "-c" "exec \"$@\" 2>&1" "sh"
                                        (find-bash) script)
                                  arguments)))
             (output (get-string-all port)))
        (cons (status:exit-val (close-pipe port)) output)))))
