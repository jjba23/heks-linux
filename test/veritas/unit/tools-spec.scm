;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the `heks-*' launchers.
;;
;; A launcher is a two-line idea - run this module's `main' from the checkout -
;; written out as shell, and the shell is where the idea breaks: a default path
;; with a tilde in it is not a path once it is inside a variable, and a launcher
;; that cannot find its checkout is a command that answers "no source tree" on
;; the machine it was installed on.
;;
;; Nothing here runs a launcher: they start Guix and read a checkout, and the
;; question is what the script says.

;;; Code:

(define-module (veritas unit tools-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux tools)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux launcher)
  #:use-module (veritas support)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (launcher)
  "Return the rendered launcher for `heks-audit'."
  ((@@ (heks-linux tools) tool-launcher) "audit" "heks-linux audit"))

(define (mentions? text needle)
  "Return @code{#t} when @var{text} holds @var{needle}, as a boolean."
  (and (string-contains text needle) #t))

(define (slurp-file path)
  "Return everything @var{path} holds, as a string."
  (let ((port (open-input-file path)))
    (let loop ((lines '()) (line (read-line port)))
      (if (eof-object? line)
        (begin (close-port port) (string-concatenate-reverse lines))
        (loop (cons (string-append line "\n") lines) (read-line port))))))

(define (probe-clone machine)
  "Return a checkout holding one module, for the launcher to find.

The launcher is a program that finds a tree and hands it to Guile; a case that
wants to see it do that needs a tree whose module says what happened.  This is
one, small enough to read, and it exercises the launcher rather than a copy of it.
  "
  (let* ((clone (machine-path machine "clone"))
         (src (format #f "~a/src/heks-linux" clone)))
    (system* "mkdir" "-p" src)
    (call-with-output-file (format #f "~a/probe.scm" src)
                           (lambda (port)
                             (display "(define-module (heks-linux probe)
  #:export (main))

(define (main args)
  (format #t \"ran with ~a~%\" (cdr args))
  (exit 3))
"
                                      port)))
    clone))

(define (launcher-run-cases)
  (suite "The Launcher Runs What It Names"
    (test "A Command In The Tree Is Run, And Its Status Is The Launcher's"
      ;; The break this pins: the expression looked its module up without loading
      ;; it.  `((@ (heks-linux audit) main) (command-line))' is an interface
      ;; lookup, a module nobody loaded has no `main` to look up, and every
      ;; heks-* command answered "Unbound variable: main" instead of running.
      (let* ((machine (test-machine "tool-run"))
             (clone (probe-clone machine))
             (script (render-script! machine "heks-probe"
                                     (module-launcher "heks-probe"
                                                      "heks-linux probe")))
             (run (machine-run machine script '("a" "b")
                               #:env (list (format #f "HEKS_LINUX_CLONE=~a" clone)))))
        (assert-equal #:expect 3
          #:got (car run)
          #:name "The program's own exit status is the launcher's")
        (assert-true (mentions? (cdr run) "ran with (a b)")
          #:name "And its arguments reached it, and no others")))))

(define (probe-payload machine)
  "Return a directory holding the probe module, as a payload would.

The machine launcher looks for the modules where a medium installs them before it
looks for a checkout, which is what makes a program work on a machine that has
just been installed and has no network yet.
  "
  (let* ((payload (machine-path machine "payload"))
         (src (format #f "~a/src/heks-linux" payload)))
    (system* "mkdir" "-p" src)
    (call-with-output-file (format #f "~a/probe.scm" src)
                           (lambda (port)
                             (display "(define-module (heks-linux probe)
  #:export (main))

(define (main args)
  (format #t \"ran with ~a~%\" (cdr args))
  (exit 3))
"
                                      port)))
    (format #f "~a/src" payload)))

(define (broken-clone machine)
  "Return a checkout whose module the machine's own guile cannot load.

The fallback a launcher takes is for exactly this machine: a tree whose modules
need something the interpreter on the @env{PATH} does not have.  A checkout is a
directory and a file, so one that says so is three lines.
  "
  (let* ((clone (machine-path machine "broken-clone"))
         (src (format #f "~a/src/heks-linux" clone)))
    (system* "mkdir" "-p" src)
    (call-with-output-file (format #f "~a/probe.scm" src)
                           (lambda (port)
                             (display "(define-module (heks-linux probe)
  #:use-module (heks-linux a-module-this-machine-does-not-have)
  #:export (main))

(define (main args) (exit 0))
"
                                      port)))
    clone))

(define (launcher-fallback-cases)
  (suite "The Launcher Falls Back To The Manifest Shell"
    (test "A Tree The Plain Guile Cannot Load Is Run In The Pinned Shell"
      ;; The path nobody develops on: a machine whose own `guile' is older than
      ;; this tree, or has none of its libraries.  It is one `if' away from being
      ;; checked, and it was the only branch of the launcher without a case.
      (let* ((machine (test-machine "launcher-fallback"))
             (clone (broken-clone machine))
             (script (render-script! machine "heks-probe"
                                     (module-launcher "heks-probe"
                                                      "heks-linux probe")))
             (run (machine-run machine script '("an" "argument")
                               #:env (list (format #f "HEKS_LINUX_CLONE=~a" clone))
                               #:stubs '(("guix" "exit 0"))))
             (call (car (machine-calls machine))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The fallback ran")
        (assert-equal #:expect (list "guix" "time-machine"
                                     (format #f "--channels=~a/channels.scm"
                                             clone)
                                     "--" "shell" "-m"
                                     (format #f "~a/manifest-render.scm" clone)
                                     "--" "guile" "--no-auto-compile"
                                     "-L" (format #f "~a/src" clone) "-c")
          #:got (take call 13)
          #:name "In the tree's own pinned render shell, with that tree on the path")
        (assert-true (not (eq? #f (string-contains (list-ref call 13)
                                                   "(heks-linux probe)")))
          #:name "Running the module the launcher was rendered for")
        (assert-equal #:expect '("an" "argument")
          #:got (take-right call 2)
          #:name "And the program's own arguments reached it, and no others")))

    (test "An Installed Program Falls Back The Same Way"
      ;; `machine-launcher` has one more branch than the checkout launcher - the
      ;; payload - and the fallback is what it takes when neither tree's modules
      ;; load.  A machine with a payload from an older release is exactly that.
      (let* ((machine (test-machine "machine-fallback"))
             (clone (broken-clone machine))
             (payload (format #f "~a/payload/src" (machine-path machine "empty")))
             (script (render-script! machine "heks-probe"
                                     (machine-launcher "heks-probe"
                                                       "heks-linux probe"
                                                       #:payload payload)))
             (run (machine-run machine script '()
                               #:env (list (format #f "HEKS_LINUX_CLONE=~a" clone))
                               #:stubs '(("guix" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The fallback ran")
        (assert-equal #:expect "guix"
          #:got (caar (machine-calls machine))
          #:name "Through the pinned render shell")
        (assert-true (if (member (format #f "--channels=~a/channels.scm" clone)
                                 (car (machine-calls machine)))
                       #t
                       #f)
          #:name "Using the tree's own channels, not the machine's guix")))))

(define (machine-launcher-cases)
  (suite "The Program A Machine Installs Finds Its Tree"
    (test "The Payload Is Found Before Any Checkout"
      ;; The break: a power button that waited for `heks-setup' to clone the tree.
      ;; A machine installed offline has the payload and no checkout, and a menu
      ;; that does not work when it matters is the failure this case is about.
      (let* ((machine (test-machine "machine-run"))
             (payload (probe-payload machine))
             (script (render-script! machine "heks-probe"
                                     (machine-launcher "heks-probe"
                                                       "heks-linux probe"
                                                       #:payload payload)))
             (run (machine-run machine script '("now")
                               #:env '("HEKS_LINUX_CLONE=/nonexistent/clone"))))
        (assert-equal #:expect 3
          #:got (car run)
          #:name "The program in the payload ran")
        (assert-true (mentions? (cdr run) "ran with (now)")
          #:name "And its arguments reached it")))

    (test "The Load And The Program Are One Interpreter Start"
      ;; A launcher used to load the module once to ask whether this interpreter
      ;; could and then again to run the command: the same module graph twice, and
      ;; 28 ms of the 84 ms a screenshot cost on the machine it was measured on.
      ;; The load is part of the expression now, so the count is the assertion.
      (let* ((machine (test-machine "machine-one-start"))
             (payload (probe-payload machine))
             (script (render-script! machine "heks-probe"
                                     (machine-launcher "heks-probe"
                                                       "heks-linux probe"
                                                       #:payload payload)))
             (run (machine-run machine script '("now")
                               #:stubs '(("guile" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The launcher reaches its interpreter")
        (assert-equal #:expect 1
          #:got (length (filter (lambda (call) (equal? (car call) "guile"))
                                (machine-calls machine)))
          #:name "One interpreter start, and no probe beside it")))

    (test "Neither Tree Is A Sentence, Not A Crash"
      (let* ((machine (test-machine "machine-missing"))
             (script (render-script! machine "heks-probe"
                                     (machine-launcher "heks-probe"
                                                       "heks-linux probe"
                                                       #:payload "/nonexistent/payload/src")))
             (run (machine-run machine script '()
                               #:env '("HEKS_LINUX_CLONE=/nonexistent/clone"))))
        (assert-equal #:expect 2
          #:got (car run)
          #:name "A machine with neither tree is a refusal")
        (assert-true (mentions? (cdr run) "no source tree")
          #:name "Which names the tree it looked for")
        (assert-true (mentions? (cdr run) "Set HEKS_LINUX_CLONE")
          #:name "And says what a person can do about it")))))

(define (launcher-cases)
  (suite "The Launcher Finds Its Tree"
    (test "The Script Expands A Leading Tilde In The Clone Path"
      ;; `~/Hacking/heks-linux' is the parameter's default and it reaches the
      ;; script as a literal, because a parameter is a string and not a shell
      ;; word.  `src="$clone/src"' does not expand it: the script tested a
      ;; directory called `~' and every command exited 2 with "no source tree".
      ;; The launcher expands it itself, and this is the reason it has to.
      (let ((script (launcher)))
        (assert-true (mentions? script "case \"$clone\" in")
          #:name "The clone path is looked at before it is used")
        (assert-true (mentions? script "clone=\"$HOME/")
          #:name "And a tilde at the front is replaced with the home directory")))
    (test "An Absolute Clone Path Is Left Alone"
      ;; A machine that set HEKS_LINUX_CLONE has already answered the question.
      (let ((script (parameterize ((heks-linux-clone-dir "/opt/heks-linux"))
                      (launcher))))
        (assert-true (mentions? script "/opt/heks-linux")
          #:name "The configured path reaches the script")
        (assert-true (not (mentions? script "~/Hacking/heks-linux"))
          #:name "And the default is not beside it")))
    (test "The Launcher Names The Module The Tool Lives In"
      ;; Every tool was written with `(heks-linux)' where the module is
      ;; `(heks-linux audit)', so `heks-audit' and its five siblings ended in a
      ;; Guile error on every machine that installed them.  The row is
      ;; `(NAME heks-linux MODULE)' and the installer has to pass the whole of it,
      ;; so this asks the installer rather than the renderer.
      (let* ((directory (format #f "/tmp/heks-tools-~a" (getpid)))
             (written (string-append directory "/heks-audit")))
        (parameterize ((heks-tools-dir directory))
          (install-heks-tools))
        (let ((script (slurp-file written)))
          (assert-true (mentions? script "(heks-linux audit)")
            #:name "The launcher asks for the module the command is defined in")
          (assert-true (not (mentions? script "(heks-linux) main)"))
            #:name "And not the bare group the modules live under"))))
    (test "The Tool Receives Its Own Arguments And No Others"
      ;; Guile hands `(command-line)' the words after `-c EXPR', and it keeps a
      ;; literal `--' among them: the launcher passed one, so every command saw
      ;; an option it had never been offered and answered "unknown option --".
      (let ((script (launcher)))
        (assert-true (not (mentions? script "-c \"$expr\" -- "))
          #:name "No separator is handed to the tool as an argument")))
    (test "The Script Parses"
      ;; It is generated shell, and this is the only reading it gets before a
      ;; machine runs it.
      (let ((path "/tmp/heks-tool-launcher-check"))
        (call-with-output-file path
                               (lambda (port) (display (launcher) port)))
        (assert-equal #:expect 0
          #:got (status:exit-val (system* "bash" "-n" path))
          #:name "The launcher parses")))))

(define (spec)
  (veritas-run (launcher-cases) (launcher-run-cases)
    (machine-launcher-cases) (launcher-fallback-cases)))
