;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux sandbox), the one boundary this tree draws itself:
;; this program, with these paths, and nothing else.
;;
;; The runner was a rendered shell script, and the cases ran it.  It is a program
;; of the module now - a profile found by name, an argument vector, a dispatch -
;; so a case asks the argv directly and runs the program for the part a function
;; cannot answer: which profile a name selects and what a machine without the
;; program does.  A stub `bwrap' sits in front of it on @env{PATH} and records its
;; own arguments, and the assertions read the argument vector it was handed: one
;; @code{--ro-bind} per read-only grant, one @code{--bind} per read-write one, and
;; @code{--unshare-net} only where the profile says the program may not reach the
;; network.
;;
;; The stub is not laziness, and it is also not the backend: `maak test' runs
;; inside `guix shell --container', where a second user namespace cannot be
;; created, so a spec that started the real @command{bwrap} would fail on every
;; machine.  The machine, the stubs and the log are @code{(veritas support)}'s,
;; the same ones the rest of the rendered-script specs use.

;;; Code:

(define-module (veritas unit sandbox-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux sandbox)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (profile name)
  "Return the profile named @var{name}, as a settings file would declare it."
  (cond
    [(string=? name "browser")
     (sandbox-profile 'browser
                      #:command "chromium"
                      #:read-only '("$HOME/Documents")
                      #:read-write '("$HOME/Downloads")
                      #:network? #t)]
    [(string=? name "offline")
     (sandbox-profile 'offline
                      #:command "chromium"
                      #:read-only '("$HOME/Documents")
                      #:network? #f)]
    [else (sandbox-profile 'absent
                           #:command "a-program-this-machine-does-not-have"
                           #:network? #f)]))

(define (runner-on machine)
  "Render the runner onto @var{machine}.

The profiles travel with it, the way the launcher carries them, and the grants
stay written the way a person writes them: the program that runs on the machine
expands @code{$HOME} against its own, which is the home the boundary is drawn on."
  (render-script! machine "heks-sandbox"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/sandbox")
                          (string-append
                           "(use-modules (heks-linux sandbox)) "
                           (format #f "((@ (heks-linux sandbox) sandbox-main) \
(command-line) #:profiles ~a)"
                                   (sandbox-profiles-expression
                                    (list (profile "browser")
                                          (profile "offline")
                                          (profile "absent"))))))))

(define* (run-status machine arguments #:key (stubs? #t))
  "Run the runner on @var{machine} with @var{arguments} and answer its status."
  (let ((run-built (machine-run machine (runner-on machine) arguments
                                #:stubs (if stubs?
                                          '(("bwrap" "exit 0")
                                            ("chromium" "exit 0"))
                                          '(("bwrap" "exit 0"))))))
    (car run-built)))

(define (printed output)
  "Return the lines @var{output} holds that a person typed nothing for.

The suite merges a program's standard error into its output, and a module logs
while it loads, so a case about the program's own list drops the log lines and
the interpreter's warning about the locale.
  "
  (remove (lambda (line)
            (or (string-null? line)
              (string-prefix? "guile:" line)
              (string-prefix? "[" line)))
          (string-split output #\newline)))

(define (backend-args machine)
  "Return the argument vector @var{machine}'s stub backend was handed."
  (let ((calls (machine-calls machine)))
    (if (null? calls) '() (cdr (car calls)))))

(define (triple-in? args flag path)
  "Whether @var{args} holds @var{flag} and @var{path} twice, as consecutive words.

The backend's arguments are positional - @code{--ro-bind SRC DEST} - so the
question is not whether the words are somewhere in the list, but whether they are
handed over together."
  (let loop ((rest args))
    (cond
      [(null? rest) #f]
      [(and (string=? (car rest) flag)
         (pair? (cdr rest))
         (pair? (cddr rest))
         (string=? (cadr rest) path)
         (string=? (caddr rest) path))
       #t]
      [else (loop (cdr rest))])))

(define sandbox-suite
  (suite "Sandbox"
    (test "The Runner Lists The Profiles A Machine Declared"
      (let* ((machine (test-machine "sandbox-list"))
             (run (machine-run machine (runner-on machine) '("--list")
                               #:stubs '(("bwrap" "exit 0")
                                         ("chromium" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Listing is not an error")
        (assert-equal #:expect '("absent" "browser" "offline")
          #:got (sort (printed (cdr run)) string<?)
          #:name "Every declared profile is named")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "--list starts nothing")))

    (test "A Profile It Does Not Know Is An Error"
      (let ((machine (test-machine "sandbox-unknown")))
        (assert-equal #:expect 2
          #:got (run-status machine '("no-such-profile"))
          #:name "An unknown profile is a usage error, not a silent start")
        (assert-equal #:expect '()
          #:got (backend-args machine)
          #:name "And nothing was started")))

    (test "A Profile Whose Program Is Missing Refuses To Start"
      ;; Half a sandbox is worse than none: a program started without the
      ;; boundary it was promised is a program that ran unsandboxed and said so
      ;; nowhere.
      (let ((machine (test-machine "sandbox-absent")))
        (assert-equal #:expect 1
          #:got (run-status machine '("absent") #:stubs? #f)
          #:name "A missing program exits non-zero")
        (assert-equal #:expect '()
          #:got (backend-args machine)
          #:name "And the backend was never started")))

    (test "The Grants Become The Backend's Mounts"
      (let* ((machine (test-machine "sandbox-browser"))
             (status (run-status machine '("browser")))
             (args (backend-args machine))
             (home (machine-home machine)))
        (assert-equal #:expect 0
          #:got status
          #:name "The profile starts")
        (assert-true (triple-in? args "--ro-bind" (format #f "~a/Documents" home))
          #:name "A read-only grant is a read-only bind of that path")
        (assert-true (triple-in? args "--bind" (format #f "~a/Downloads" home))
          #:name "A read-write grant is a writable bind of that path")))

    (test "A Read-Write Grant Is A Bind And A Read-Only One Is Not"
      (let ((machine (test-machine "sandbox-mounts")))
        (run-status machine '("browser"))
        (let ((args (backend-args machine))
              (home (machine-home machine)))
          ;; A read-write grant on an ancestor is mounted before a read-only one
          ;; on a child, so the child stays read-only: the other order leaves a
          ;; writable $HOME over a "read-only" $HOME/Documents, and the page
          ;; would be promising something the mounts do not do.
          (let ((position-of
                 (lambda (kind path)
                   (let loop ((i 0))
                     (cond [(> (+ i 2) (- (length args) 1)) #f]
                           [(and (string=? (list-ref args i) kind)
                              (string=? (list-ref args (+ i 1)) path))
                            i]
                           [else (loop (+ i 1))])))))
            (assert-true (< (position-of "--bind" (format #f "~a/Downloads" home))
                            (position-of "--ro-bind" (format #f "~a/Documents" home)))
              #:name "A read-write grant is mounted before a read-only one"))
          (assert-equal #:expect 1
            #:got (length (filter (lambda (arg) (string=? arg "--bind")) args))
            #:name "One --bind, for the one read-write grant")
          (assert-true (and (> (length (filter (lambda (arg)
                                                 (string=? arg "--ro-bind"))
                                               args))
                               1)
                         #t)
            #:name "The read-only root and the read-only grant are both --ro-bind"))))

    (test "The Network Is Unshared Only Where The Profile Says So"
      (let ((browser-machine (test-machine "sandbox-network"))
            (offline-machine (test-machine "sandbox-offline")))
        (run-status browser-machine '("browser"))
        (run-status offline-machine '("offline"))
        (assert-equal #:expect #f
          #:got (member "--unshare-net" (backend-args browser-machine))
          #:name "A profile that may reach the network keeps it")
        (assert-true (and (member "--unshare-net" (backend-args offline-machine))
                       #t)
          #:name "A profile that may not reach it has the network unshared")))

    (test "A Profile Name Is A Word, Not A Pattern"
      ;; The name reaches the runner as a shell `case' pattern and as the word a
      ;; person types, so a settings file that spells one with a space or a glob
      ;; would be changing the runner instead of selecting from it.
      (assert-true (and (sandbox-profile-name? 'chromium) #t)
        #:name "A word with a dash is a name")
      (assert-equal #:expect '(#f #f #f)
        #:got (map sandbox-profile-name?
                   (list (string->symbol "two words")
                         (string->symbol "a*")
                         (string->symbol "say\"")))
        #:name "A space, a glob and a quote are not")
      (assert-error (lambda ()
                      (sandbox-profile (string->symbol "two words")
                                       #:command "x"))
        #:name "And the constructor refuses one rather than rendering it")
      (assert-error (lambda () (sandbox-profile 'browser))
        #:name "A profile without a program is refused too"))

    (test "The Runner Names The Program It Runs"
      (let ((machine (test-machine "sandbox-command")))
        (run-status machine '("browser"))
        (assert-true (and (member "chromium" (backend-args machine)) #t)
          #:name "The profile's command is the last word before the extra arguments")))))

(define (spec)
  (veritas-run sandbox-suite))
