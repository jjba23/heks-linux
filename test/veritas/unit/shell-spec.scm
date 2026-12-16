;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux shell).
;;
;; The shell and the editor come from two checkouts of their own, so the
;; questions here are about the order and about the machine: is the editor asked
;; for by name or by `command -v' (a machine that built one from master must not
;; get a second copy), is the package the one this distribution calls a windowed
;; Emacs, and are the two projects run by their own tasks rather than by a copy
;; of what they do.
;;
;; The plan, not the install: `shell-install-plan' answers with the argument
;; vectors, so nothing here writes a file or runs a package manager.

;;; Code:

(define-module (veritas unit shell-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux shell)
  #:use-module (heks-linux services)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (plan-lines)
  "Return the plan as text, one command per line."
  (map (lambda (argv) (string-join argv " ")) (shell-install-plan)))

(define (plan-occurs? fragment)
  "Return @code{#t} when a command in the plan holds @var{fragment}."
  (any (lambda (line) (contains? line fragment)) (plan-lines)))

(define (with-emacs present? thunk)
  "Call @var{thunk} with an @env{PATH} that does or does not hold an Emacs.

The plan asks `command -v', so the test asks it the same way: a directory with a
stub @command{emacs} in front of the real path, or one with nothing in it.

The path is put back by a `catch' and not by a `dynamic-wind': the runner runs
the suite as concurrent fibers, a winder fires on a fiber switch, and the one
`dynamic-wind' handler that put @env{PATH} back therefore restored the *real*
path - which holds this repository's Emacs - in the middle of the case that asks
whether a machine without an editor builds one.  One run in eight failed on
that, in a case that had passed a moment before."
  (let* ((directory (format #f "/tmp/heks-shell-spec-~a-~a"
                            (if present? "with" "without") (getpid)))
         (path (or (getenv "PATH") "")))
    (unless (file-exists? directory)
      (mkdir directory))
    (if present?
      (let ((stub (format #f "~a/emacs" directory)))
        (unless (file-exists? stub)
          (call-with-output-file stub
                                 (lambda (port)
                                   (display "#!/bin/sh\nexit 0\n" port)))
          (chmod stub #o755))
        (setenv "PATH" (string-append directory ":" path)))
      (setenv "PATH" directory))
    (catch #t
           (lambda ()
             (let ((result (thunk)))
               (setenv "PATH" path)
               result))
           (lambda (key . args)
             (setenv "PATH" path)
             (apply throw key args)))))

(define (package-cases)
  (suite "The Editor Is The One Built From Master"
    (test "There Is One Editor, And It Is Not A Distribution Package"
      ;; Everywhere else in this tree - both media's payloads, `maak
      ;; install-emacs', the checklist's build item - the editor is GNU Emacs
      ;; built from its own master branch: native compilation, tree-sitter and
      ;; the pure GTK build are what the configuration is written for.  A machine
      ;; with no editor therefore builds that one with the script the medium ran,
      ;; rather than installing a release months behind it and leaving two
      ;; editors on two machines of the same system.
      (with-emacs #f
                  (lambda ()
                    (assert-true (plan-occurs? "heks-emacs-build build")
                      #:name "The plan runs the recipe the medium runs")
                    (assert-equal #:expect '()
                      #:got (filter (lambda (line)
                                      (or (contains? line "xbps-install")
                                        (contains? line "apt-get")))
                                    (plan-lines))
                      #:name "And no package manager is asked for an editor"))))
    (test "A Machine That Has An Editor Keeps It"
      ;; The build installs into /usr/local; a second editor beside it would be
      ;; one the configuration was not written for.  The plan asks `command -v',
      ;; so the editor a machine has is the editor it keeps.
      (with-emacs #t
                  (lambda ()
                    (assert-equal #:expect 3
                      #:got (length (shell-install-plan))
                      #:name "Only the line editor and the two configurations are left"))))))

(define (plan-cases)
  (suite "The Plan Is What Gets Run"
    (test "The Two Projects Run Their Own Tasks"
      (with-emacs #t
                  (lambda ()
                    (assert-true (plan-occurs? "maak -C ")
                      #:name "The task runner takes the checkout's directory")
                    (assert-true (plan-occurs? "heks-bash install-bash")
                      #:name "The shell is heks-bash's own install")
                    (assert-true (plan-occurs? "heks-bash install-ble-sh")
                      #:name "And the line editor it sources is installed first")
                    (assert-true (plan-occurs? "heks-emacs install-emacs-config")
                      #:name "And the editor's configuration is heks-emacs'"))))
    (test "The Shell Comes Before The Editor's Configuration"
      ;; The editor's configuration reads the shell's environment files for the
      ;; paths it puts on PATH; installing them the other way round leaves a
      ;; configuration that is right a login later.  And ble.sh comes before the
      ;; configuration that sources it: heks-bash renders a .bashrc with a line
      ;; that loads it, and the other order opens every session on a missing file
      ;; until somebody runs the other task.
      (with-emacs #t
                  (lambda ()
                    (let ((lines (plan-lines)))
                      (assert-true (and (contains? (car lines) "install-ble-sh")
                                     (contains? (cadr lines) "install-bash")
                                     (contains? (caddr lines) "heks-emacs"))
                        #:name "Three commands: ble.sh, the shell, then the editor")))))))

(define (spec)
  ;; One at a time: both suites set the process's @env{PATH} to say which Emacs
  ;; the plan is asked about, and in parallel fibers they saw each other's - and
  ;; both made the one scratch directory `with-emacs' names after the pid, which
  ;; aborts a case with `File exists' instead of failing an assertion.
  (veritas-run #:concurrent? #f (package-cases) (plan-cases)))
