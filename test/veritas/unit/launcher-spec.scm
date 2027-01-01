;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux launcher): the shell that finds a tree and hands it
;; to an interpreter.
;;
;; A launcher carries a Scheme expression in a shell variable, and that expression
;; is built from this tree's settings - a startup command, a sandbox grant, a
;; path.  Written into a double-quoted shell word, every @code{$}, backtick and
;; lone backslash in it was the shell's to read: the command substitution ran
;; while the launcher started and the program was handed a value nobody rendered.
;; The break is silent, so the case renders the script and runs it against a
;; @code{guile} stub that records its argv: the assertion is the expression the
;; interpreter was handed, not the text of the script.

;;; Code:

(define-module (veritas unit launcher-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (side-effect-path)
  "Return the path a carried command substitution would write."
  (format #f "~a/launcher-spec-pwned-~a"
          (or (getenv "TMPDIR") "/tmp") (getpid)))

(define (carried-expression)
  "Return a form whose data a shell would expand, were it allowed to read it."
  (string-append
   "(run (command-line) #:arg \"$HOME/a $(touch " (side-effect-path)
   ") `id` it's\")"))

(define (guile-expression-given machine)
  "Return the value of the last @code{-c} argument @var{machine}'s guile was given."
  (let* ((calls (filter (lambda (call) (equal? (car call) "guile"))
                        (machine-calls machine)))
         (argv (and (pair? calls) (car (reverse calls)))))
    (and argv
      (list-ref argv (+ 1 (list-index (lambda (word) (string=? word "-c"))
                                      argv))))))

(define (scratch-clone machine)
  "Make a checkout under @var{machine}'s home, and return its path."
  (let ((clone (format #f "~a/clone" (machine-home machine))))
    (mkdir clone)
    (mkdir (format #f "~a/src" clone))
    (mkdir (format #f "~a/src/heks-linux" clone))
    clone))

(define (machine-launcher-suite)
  (suite "The machine launcher"
    (test "The Carried Expression Reaches Guile Unchanged"
      ;; The break: `expr=~s' put the expression in double quotes, so the shell
      ;; expanded it while the launcher was starting.  A startup command, a
      ;; sandbox grant or a path carrying a dollar sign arrived at the program as
      ;; whatever the shell made of it, and a command substitution ran once more
      ;; than the one place it was written for.
      (let* ((machine (test-machine "launcher-machine"))
             (clone (scratch-clone machine))
             (script (parameterize ((heks-linux-clone-dir clone))
                       (machine-launcher "heks-probe" "heks-linux audit"
                                         #:form (carried-expression))))
             (path (render-script! machine "heks-probe" script))
             (run (machine-run machine path '("--verbose")
                               #:stubs '(("guile" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The launcher reaches its interpreter")
        (assert-true (string-suffix? (carried-expression)
                                     (guile-expression-given machine))
          #:name "And the expression it was handed is the one that was rendered")
        (assert-true (not (file-exists? (side-effect-path)))
          #:name "Nothing inside the expression ran in the launcher's own shell")))

    (test "The Launcher Says Which Checkout It Found"
      ;; The tree is resolved once, by the launcher's own shell, and a program
      ;; that asks the working directory instead walks wherever the shell was:
      ;; `heks-model index' typed in a home directory read the home.  The
      ;; checkout the launcher found travels in HEKS_LINUX_CLONE.
      (let* ((machine (test-machine "launcher-clone"))
             (clone (scratch-clone machine))
             (script (parameterize ((heks-linux-clone-dir clone))
                       (machine-launcher "heks-probe" "heks-linux audit")))
             (path (render-script! machine "heks-probe" script))
             (run (machine-run machine path '()
                               #:stubs '(("guile"
                                          "printf '%s' \"$HEKS_LINUX_CLONE\"")))))
        (assert-equal #:expect clone
          #:got (string-trim-both (cdr run))
          #:name "And the program it starts reads it in its environment")))

    (test "The Module And The Command Are One Interpreter Start"
      ;; The checkout launcher probed the tree with one `guile' and ran the command
      ;; with a second: the same module graph twice, for every `heks-*' command on
      ;; a machine whose tree is a checkout.  The load is inside the expression
      ;; now, guarded so that a tree this interpreter cannot load is `78' rather
      ;; than a command somebody has to watch fail.
      (let* ((machine (test-machine "launcher-checkout"))
             (script (module-launcher "heks-probe" "heks-linux audit"))
             (path (render-script! machine "heks-probe" script))
             (run (machine-run machine path '("--verbose")
                               #:stubs '(("guile" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The launcher starts")
        (assert-equal #:expect 1
          #:got (length (filter (lambda (call) (equal? (car call) "guile"))
                                (machine-calls machine)))
          #:name "One interpreter start, and no probe beside it")
        (assert-equal #:expect
          (string-append "(catch #t (lambda () (use-modules (heks-linux audit)))"
                         " (lambda args (exit 78)))"
                         " ((@ (heks-linux audit) main) (command-line))")
          #:got (guile-expression-given machine)
          #:name "And the expression loads the module before it calls it")
        (assert-equal #:expect "--verbose"
          #:got (last (car (machine-calls machine)))
          #:name "With the command's own arguments after the expression")))))

(define (spec)
  (veritas-run (machine-launcher-suite)))
