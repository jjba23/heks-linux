;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the one part of (maak) that is not a task: the preflight that
;; asks for root once, before an image build, and renews that answer until the
;; build ends.
;;
;; The behaviour worth pinning is all in the answers rather than in the code
;; around them, so every case here runs a fake escalation command - a shell
;; script that writes each call to a log beside it - and asks what it was told:
;;
;;   was a machine that never prompts asked anything?
;;   was a warm timestamp taken as an answer rather than tested with a prompt?
;;   did the renewal renew, and did stopping it stop it?
;;   and was the password asked for exactly once, before the build?
;;
;; The last one is the whole point of the change this file came with: an image
;; build is an hour of privileged commands, and the second one to ask asks at the
;; worst moment in it.  Nothing here runs sudo, and nothing here builds an image.

;;; Code:

(define-module (veritas unit maak-spec)
  #:use-module (veritas veritas)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:export (spec))

;; (maak) is reached through `(@@ (maak) ...)' rather than imported: the module
;; carries tasks called `test', `docs' and `lint', and a wholesale import puts
;; maak's `test' beside the suite's, which is a spec that runs nothing.

(define (scratch-directory)
  "Return a directory for this process's fakes, made if it is not there."
  (let ((directory (format #f "/tmp/heks-maak-~a" (getpid))))
    (catch #t (lambda () (mkdir directory)) (lambda arguments #f))
    directory))

(define* (fake-escalation name #:key (answers? #f))
  "Return a fake escalation command as (PROGRAM . LOG).

ANSWERS? is whether the non-interactive question - @samp{-n true}, which is what
the preflight and the renewal ask - succeeds: a warm timestamp says yes, a cold
one says no, and a cold one that is asked anything else has been asked for a
password and answered it.  Every call is one line of LOG, in order, so a case can
count what a build asked for."
  (let* ((directory (scratch-directory))
         (program (format #f "~a/~a" directory name))
         (log (format #f "~a/~a.log" directory name)))
    (when (file-exists? log)
      (delete-file log))
    (call-with-output-file program
                           (lambda (port)
                             (format port "#!/bin/sh
# A fake escalation command: every call is one line of the log beside it, and the
# non-interactive question answers the way this machine's would.
printf '%s\\n' \"$*\" >> '~a'
[ \"$*\" = '-n true' ] && exit ~a
exit 0
"
                                     log (if answers? 0 1))))
    (chmod program #o755)
    (cons program log)))

(define (calls log)
  "Return the calls the fake escalation command LOG recorded, oldest first."
  (if (file-exists? log)
    (call-with-input-file log
                          (lambda (port)
                            (let loop ((line (read-line port)) (lines '()))
                              (if (eof-object? line) (reverse lines) (loop (read-line port) (cons line lines))))))
    '()))

(define (read-text path)
  "Return the whole of @var{path} as one string."
  (call-with-input-file path
                        (lambda (port)
                          (let loop ((line (read-line port)) (lines '()))
                            (if (eof-object? line)
                              (string-concatenate (reverse lines))
                              (loop (read-line port)
                                    (cons (string-append line "\n") lines)))))))

(define (without-comments text)
  "Return @var{text} without its comment lines.

What the manifest says and what it says about itself are different: the comment
that explains why an Emacs is not in a render's shell names the Emacs, and a
case that searched the file for the word would find it there."
  (string-join (remove (lambda (line)
                         (string-prefix? ";" (string-trim line char-whitespace?)))
                       (string-split text #\newline))
               "\n"))

(define (render-shell-cases)
  "Return the cases for the shell a render runs in.

A machine rendering its own home used to build the development manifest first -
the test suite, the formatter, the documentation tools and an Emacs with PGTK -
and it stopped on a channel package whose checkout would not fetch: an hour of
work that had nothing to do with the desktop, failing before the first
configuration file was written.  The render asks for its own manifest now, and
these cases hold it to what that manifest is for."
  (let* ((manifest (without-comments (read-text ((@@ (maak) render-manifest)))))
         (tasks (read-text "maak.scm")))
    (list
     (assert-equal #:expect "manifest-render.scm"
       #:got ((@@ (maak) render-manifest))
       #:name "A render names its own manifest")
     (assert-true (file-exists? ((@@ (maak) render-manifest)))
       #:name "Which the tree carries")
     (assert-true
       (let ((compile (string-contains
                       tasks
                       "(time-machine-render-shell (list \"sh\" \"-c\"")))
         (and compile (number? compile)))
       #:name "And the compile a reconfigure runs first asks for it")
     (assert-equal #:expect '()
       #:got (remove (lambda (needle) (string-contains manifest needle))
                     '("guile-3.0-latest" "guile-json-4" "guile-lib"
                       "jtf:guile-scriba" "gnu-gettext"))
       #:name "It carries the compiler, the modules' libraries and msgfmt")
     (assert-equal #:expect '()
       #:got (filter (lambda (needle) (string-contains manifest needle))
                     '("emacs-pgtk" "guile-veritas" "sift" "guile-dokgen" "guile-dbi"))
       #:name "And nothing a render has no use for"))))

(define (asked-for-a-password log)
  "Return the calls in LOG that ran a command rather than asking `-n'."
  (remove (lambda (call) (string=? call "-n true")) (calls log)))

(define (nothing-to-ask)
  (suite "A Machine That Cannot Prompt"
    (test "It Has Nothing To Ask For, And Nothing To Renew"
      (parameterize (((@@ (maak) elevation-command) ""))
        (assert-true (not ((@@ (maak) elevation-asks?)))
          #:name "An empty escalation command asks nothing")
        (assert-true ((@@ (maak) elevation-valid?))
          #:name "And an answer that nobody keeps is already valid")
        (assert-true (eq? #t ((@@ (maak) with-elevation-asked) (lambda () #t)))
          #:name "The build runs, and nothing is kept alive for an answer")))))

(define (answers)
  (suite "The Answer Root Was Given"
    (test "A Cold Machine Says So Instead Of Asking"
      (let ((fake (fake-escalation "sudo-cold")))
        (parameterize (((@@ (maak) elevation-command) (car fake)))
          (assert-true (not ((@@ (maak) elevation-valid?)))
            #:name "The preflight is answered no, so a prompt is wanted")
          (assert-equal #:expect '("-n true")
            #:got (calls (cdr fake))
            #:name "And it asked the question a cold timestamp answers"))))
    (test "A Warm One Is Taken As An Answer"
      (let ((fake (fake-escalation "sudo-warm" #:answers? #t)))
        (parameterize (((@@ (maak) elevation-command) (car fake)))
          (assert-true ((@@ (maak) elevation-valid?))
            #:name "The preflight is answered yes")
          (assert-equal #:expect '()
            #:got (asked-for-a-password (cdr fake))
            #:name "So no password was wanted"))))
    (test "A Stopped Renewal Renews Nothing More"
      (let ((fake (fake-escalation "sudo-renew" #:answers? #t)))
        (parameterize (((@@ (maak) elevation-command) (car fake)))
          (let ((stop ((@@ (maak) elevation-keep-alive) #:seconds 0.05)))
            (usleep 600000)
            (stop)
            ;; The renewal that was already running when the loop was killed
            ;; lands anyway - it is a child of a process that is gone, and it is
            ;; one line.  The grace period is what tells that line apart from a
            ;; loop that never stopped, which is the question here.
            (usleep 300000)
            (let ((renewed (length (calls (cdr fake)))))
              (assert-true (> renewed 1)
                #:name "The renewal asks the question again and again")
              (usleep 500000)
              (assert-equal #:expect renewed
                #:got (length (calls (cdr fake)))
                #:name "And stopping it stops it"))))))))

(define (asked-once)
  (suite "The Password, Once"
    (test "A Cold Build Asks Before The Build, And Not Again"
      (let* ((fake (fake-escalation "sudo-build"))
             (log (cdr fake))
             (built? (vector #f)))
        (parameterize (((@@ (maak) elevation-command) (car fake)))
          ((@@ (maak) with-elevation-asked)
           (lambda ()
             (vector-set! built? 0 #t)
             ;; A build sleeps; the renewal is what keeps an answer across it,
             ;; and this is the same wait with a shorter clock.
             (usleep 200000))
           #:what "the spec's build")
          (assert-true (vector-ref built? 0)
            #:name "The build the password was asked for is the build that ran")
          (assert-equal #:expect 1
            #:got (length (asked-for-a-password log))
            #:name "The password was asked for exactly once")
          (assert-equal #:expect '("true")
            #:got (asked-for-a-password log)
            #:name "And it was the one command that proves the answer"))))
    (test "A Warm Build Is Asked Nothing At All"
      (let ((fake (fake-escalation "sudo-warm-build" #:answers? #t)))
        (parameterize (((@@ (maak) elevation-command) (car fake)))
          ((@@ (maak) with-elevation-asked) (lambda () #t) #:what "the spec's build")
          (assert-equal #:expect '()
            #:got (asked-for-a-password (cdr fake))
            #:name "No password, because this machine already had one"))))))

(define (render-shell)
  (suite "The Shell A Render Runs In"
    (test "A Render Asks For Its Own Manifest, Not The Development One"
      (render-shell-cases))))

(define (spec)
  (veritas-run (nothing-to-ask) (answers) (asked-once) (render-shell)))
