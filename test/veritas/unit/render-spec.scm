;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux render), the payload's re-render.
;;
;; The script this replaces was eight `runuser ... bash -lc 'cd ... && maak ...'`
;; lines, and the order was implicit in the text: a spec could read the string and
;; could not run it.  The cases here read the order as data - the plan is a list -
;; and run the whole thing against a `runuser' that records what it was handed, so
;; what a person's home is rendered by is the argument vector the program built,
;; not a sentence about it.
;;
;; What a substring assertion would have passed: the old script named `ble.sh'
;; after the bash configuration in some renderings, and every session then opened
;; on a missing file.

;;; Code:

(define-module (veritas unit render-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux render)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (find-bash)
  "Return the bash this environment can run, by absolute path.

The stub below is a program, and the pinned test shell is a Guix container where
@file{/usr/bin/env} does not exist: a stub whose shebang names it records
nothing.
  "
  (let loop ((directories (string-split (or (getenv "PATH") "") #\:)))
    (cond
      [(null? directories) "bash"]
      [(file-exists? (format #f "~a/bash" (car directories)))
       (format #f "~a/bash" (car directories))]
      [else (loop (cdr directories))])))

(define (record-stub! machine name . body)
  "Install a stub called @var{name} that records its arguments, one call per line."
  (render-script! machine name
                  (format #f "#!~a
{ printf '%s|' ~s; for word in \"$@\"; do printf '%s|' \"$word\"; done; printf '\\n'; } >> ~a
~a"
                          (find-bash) name (machine-path machine "calls")
                          (string-join body "\n"))))

(define (calls machine)
  "Return the argument vectors the machine's stub recorded, oldest first."
  (let ((path (machine-path machine "calls")))
    (if (file-exists? path)
      (map (lambda (line) (drop-right (string-split line #\|) 1))
           (remove string-null?
                   (string-split (call-with-input-file path get-string-all)
                                 #\newline)))
      '())))

;; The render asks two things of the machine it is on, and neither is something a
;; container can answer: whether it is root, and whether the account exists.
(define* (as-a-machine #:key (user "heks"))
  "Answer the render's two questions for a machine that is not root.

@var{user} is the account the cases render for.  The stub programs answer the
rest, and `render-message-port' keeps the render's own sentences out of the
suite's output.
  "
  (lambda (thunk)
    (parameterize ((render-require-root? #f)
                   (render-account-exists? (lambda (account)
                                             (and account #t)))
                   (render-default-user user)
                   (render-message-port (open-output-string)))
      (thunk))))

(define (task-of argv)
  "Return the task runner task at the end of @var{argv}."
  (last argv))

(define (checkout-of argv)
  "Return the checkout @var{argv} names after @option{-C}."
  (list-ref argv (+ 1 (list-index (lambda (word) (string=? word "-C")) argv))))

(define render-test-suite
  (suite "render test suite"
    (test "The Render Is A List, In The Order It Has To Happen"
      (assert-equal #:expect '("home-reconfigure" "install-ble-sh" "install-bash")
        #:got (take (map second (render-steps)) 3)
        #:name "the desktop first, then the shell it opens in")
      (assert-equal #:expect "install-ble-sh"
        #:got (second (second (render-steps)))
        #:name "ble.sh is installed before the configuration that loads it")
      (assert-equal #:expect 8
        #:got (length (render-steps))
        #:name "eight steps, no more")
      (assert-equal #:expect '()
        #:got (remove (lambda (step)
                        (and (string? (first step))
                          (string? (second step))
                          (boolean? (third step))))
                      (render-steps))
        #:name "every step is a checkout, a task and whether it is fatal"))

    (test "The Two Steps The Desktop Can Live Without Are Not Fatal"
      (assert-equal #:expect '("install-font-files" "install-nix-packages")
        #:got (map second
                   (remove third (render-steps)))
        #:name "the faces and the store's tooling, and only those")
      (assert-true (every (lambda (step)
                            (eq? (third step) #t))
                          (remove (lambda (step)
                                    (member (second step)
                                            '("install-font-files"
                                              "install-nix-packages")))
                                  (render-steps)))
        #:name "everything else stops the render when it fails"))

    (test "A Step Is Run As The Account, With The Command As Arguments"
      (let ((argv (render-argument-vector "joe" '("heks-bash" "install-bash" #t))))
        (assert-equal #:expect '("runuser" "-u" "joe" "--" "bash" "-lc")
          #:got (take argv 6)
          #:name "the account's own login shell, because guix is on its PATH")
        (assert-equal #:expect "exec \"$@\""
          #:got (list-ref argv 6)
          #:name "and the shell is handed a constant, not a sentence with data in it")
        (assert-equal #:expect "maak"
          #:got (list-ref argv 8)
          #:name "the task runner is an argument of that constant")
        (assert-equal #:expect "install-bash"
          #:got (task-of argv)
          #:name "and so is the task")))

    (test "A Checkout Is A Directory Argument, Not A cd"
      (assert-equal #:expect "/home/joe/Hacking/heks-emacs"
        #:got (checkout-of (render-argument-vector
                            "joe" '("heks-emacs" "install-emacs-config" #t)))
        #:name "the task runner takes -C and the path")
      (assert-equal #:expect "/home/joe/box/heks-bash"
        #:got (parameterize ((render-hacking-dir "box"))
                (render-checkout-dir "joe" "heks-bash"))
        #:name "the directory the checkouts live in is a setting"))

    (test "The Plan Carries The Order And The Flags"
      (let ((plan (render-plan "joe")))
        (assert-equal #:expect 8 #:got (length plan)
          #:name "one entry per step")
        (assert-equal #:expect '(#t #t #t #t #f #t #t #f)
          #:got (map cdr plan)
          #:name "and the flags travel with the commands")))

    (test "The Whole Render Runs, In Order, As The Account"
      (let ((machine (test-machine "render-plan")))
        (record-stub! machine "runuser" "exit 0")
        ((as-a-machine)
         (lambda ()
           (parameterize ((render-switch-user (format #f "~a/runuser"
                                                      (machine-bin machine))))
             (assert-equal #:expect 0
               #:got (render-main #:user "joe")
               #:name "the render reports success")
             (assert-equal #:expect (map task-of (map car (render-plan "joe")))
               #:got (map task-of (calls machine))
               #:name "every step ran, in the order the plan has")
             (assert-equal #:expect '("home-reconfigure")
               #:got (list (task-of (first (calls machine))))
               #:name "and the desktop was rendered first"))))))

    (test "A Fatal Step Stops The Render And Says What Did Not Finish"
      (let ((machine (test-machine "render-fatal")))
        (record-stub! machine "runuser"
                      "case \"$*\" in *install-icon-files*) exit 1 ;; esac"
                      "exit 0")
        ((as-a-machine)
         (lambda ()
           (parameterize ((render-switch-user (format #f "~a/runuser"
                                                      (machine-bin machine))))
             (assert-equal #:expect 1
               #:got (render-main #:user "joe")
               #:name "the render fails")
             (assert-equal #:expect '("home-reconfigure" "install-ble-sh"
                                      "install-bash" "install-icon-files")
               #:got (map task-of (calls machine))
               #:name "and nothing after the failure ran")
             (assert-true (not (eq? #f (string-contains (get-output-string
                                                         (render-message-port))
                                                        "install-icon-files")))
               #:name "the sentence names the step that stopped it"))))))

    (test "A Step That Is Not Fatal Is Said And The Render Goes On"
      (let ((machine (test-machine "render-fonts")))
        (record-stub! machine "runuser"
                      "case \"$*\" in *install-font-files*) exit 1 ;; esac"
                      "exit 0")
        ((as-a-machine)
         (lambda ()
           (parameterize ((render-switch-user (format #f "~a/runuser"
                                                      (machine-bin machine))))
             (assert-equal #:expect 0
               #:got (render-main #:user "joe")
               #:name "the render finishes")
             (assert-equal #:expect 8
               #:got (length (calls machine))
               #:name "every step after the fonts ran anyway")
             (assert-true (not (eq? #f (string-contains (get-output-string
                                                         (render-message-port))
                                                        "install-font-files")))
               #:name "and the step that did not finish is named"))))))

    (test "A Render As Anybody But Root Is Refused"
      (assert-true (boolean? (render-running-as-root?))
        #:name "the question has an answer on any machine")
      (assert-true (not (eq? #f (render-require-root?)))
        #:name "and the render asks it unless a case turns the question off"))))

(define (spec)
  (veritas-run render-test-suite))
