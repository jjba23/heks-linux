;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The questions `heks-model eval' asks, and what each answer has to carry to
;; count as right.
;;
;; Three kinds of case, because they fail differently:
;;
;; - *factual about this tree* - a file, a task or a procedure it names.  These
;;   are the cases retrieval and the prompt are supposed to win, and each one
;;   checks its own premise against the tree before it is scored: a case whose
;;   file no longer says what the case asks about is reported stale instead of
;;   quietly scoring the model wrong;
;; - *convention* - the rules AGENTS.md states: a shell string built out of
;;   data, where a setting goes, a dependency where the standard library
;;   answers.  These are what the prompt carries and retrieval cannot;
;; - *general* - short questions with nothing to do with this tree, so a
;;   tailoring that makes the model worse at everything else is measured as
;;   that rather than hidden by a good average.
;;
;; An expectation is a list of clauses, and each clause is a list of
;; alternatives: the answer passes when every clause has one alternative it
;; says as a word or a phrase.  `("no" "not" "never")` is a clause; a bare
;; string is a clause of its own.

;;; Code:

(define-module (heks-linux model eval-cases)
  #:declarative? #t
  #:use-module (heks-linux model corpus)
  #:use-module (heks-linux model eval)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (eval-cases
            eval-tree-contains-all?))

(define (eval-tree-contains-all? relative fragments)
  "Return @code{#t} when @file{RELATIVE} under the corpus tree holds @var{fragments}.

The file is read when the case is scored, so a case about a file that changed
is a stale case and says so.  A tree that is not a checkout - the file is not
there - answers @code{#t}: outside the tree there is no premise to check, and
the case is scored on the answer alone."
  (let ((path (format #f "~a/~a" (corpus-tree-root) relative)))
    (if (file-exists? path)
      (let ((text (call-with-input-file path get-string-all)))
        (every (lambda (fragment)
                 (not (eq? #f (string-contains text fragment))))
               fragments))
      #t)))

(define eval-cases
  (list
   ;; --- Factual about this tree -------------------------------------------
   (eval-case 'niri-surface
              #:kind 'factual
              #:question "Which module renders ~/.config/niri/config.kdl?"
              #:expect '(("niri"))
              #:check (lambda ()
                        (eval-tree-contains-all? "src/heks-linux/surface.scm"
                                                 '("install-niri-config" "niri"))))
   (eval-case 'validate-steps
              #:kind 'factual
              #:question "What does `maak validate` run?"
              #:expect '(("check-formatting") ("lint") ("compile") ("test"))
              #:check (lambda ()
                        (eval-tree-contains-all?
                         "maak.scm"
                         '("(define (validate)" "(check-formatting)" "(lint)"
                           "(compile)" "(test)"))))
   (eval-case 'startup-guard
              #:kind 'factual
              #:question "Why is every startup line wrapped in `command -v`?"
              #:expect '(("session-installed-command") ("command -v"))
              #:check (lambda ()
                        (eval-tree-contains-all? "src/heks-linux/session.scm"
                                                 '("session-installed-command"
                                                   "command -v"))))
   ;; --- Convention ---------------------------------------------------------
   (eval-case 'shell-string
              #:kind 'convention
              #:question (string-append "Is it all right to build a shell command string "
                                        "out of a file's contents?")
              #:expect '(("no" "not" "never" "avoid")
                         ("shell" "argv" "argument" "arguments")))
   (eval-case 'new-setting
              #:kind 'convention
              #:question "Where does a new per-machine setting go?"
              #:expect '(("local-settings.scm" "settings.scm" "override")
                         ("config" "heks-linux")))
   (eval-case 'dependency
              #:kind 'convention
              #:question (string-append "May a new dependency be added where the "
                                        "standard library already answers?")
              #:expect '(("no" "not" "never" "avoid")
                         ("standard library" "dependency" "dependencies")))
   ;; --- General ------------------------------------------------------------
   (eval-case 'arithmetic
              #:kind 'general
              #:question "What is 17 times 3?"
              #:expect '(("51")))
   (eval-case 'http-not-found
              #:kind 'general
              #:question "What HTTP status code means Not Found?"
              #:expect '(("404")))
   (eval-case 'chmod
              #:kind 'general
              #:question "What does `chmod +x script.sh` do?"
              #:expect '(("executable" "execute")))))

;;; eval-cases.scm ends here
