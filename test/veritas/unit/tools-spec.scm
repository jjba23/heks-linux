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
  (veritas-run (launcher-cases)))
