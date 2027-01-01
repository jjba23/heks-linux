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
  #:use-module (veritas support)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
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
                              (if (eof-object? line)
                                (reverse lines)
                                (loop (read-line port) (cons line lines))))))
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
       (let ((compile (string-contains tasks "\"((@ (heks-linux compile) main)")))
         (and compile (number? compile)))
       #:name "And the compile a reconfigure runs first is the module that compiles")
     (assert-true
       (let ((shell (string-contains tasks "\"shell\" \"-m\" (render-manifest)")))
         (and shell (number? shell)))
       #:name "Which that task runs in the render shell, where the compiler is")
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
  (suite "A Machine That Cannot Prompt" #:concurrent? #f
    (test "It Has Nothing To Ask For, And Nothing To Renew"
      (parameterize (((@@ (maak) elevation-command) ""))
        (assert-true (not ((@@ (maak) elevation-asks?)))
          #:name "An empty escalation command asks nothing")
        (assert-true ((@@ (maak) elevation-valid?))
          #:name "And an answer that nobody keeps is already valid")
        (assert-true (eq? #t ((@@ (maak) with-elevation-asked) (lambda () #t)))
          #:name "The build runs, and nothing is kept alive for an answer")))))

(define (answers)
  (suite "The Answer Root Was Given" #:concurrent? #f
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
  (suite "The Password, Once" #:concurrent? #f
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

(define (expression-form expression)
  "Return the form inside EXPRESSION, the quoted string the shell evaluates.

`run-heks-expression' hands Guile the string itself, so the single quotes around
it are the shell's and what Guile reads is the form between them."
  (cadr (read (open-input-string expression))))

(define (expands? form)
  "Return @code{#t} when Guile can expand FORM, and @code{#f} when it cannot.

Expanding is not evaluating: nothing FORM names is called.  A malformed
@code{@} form is a syntax violation here, which is the same one the shell
reports, so a case can ask the question without installing anything."
  (catch #t
         (lambda ()
           (macroexpand form)
           #t)
         (lambda (key . arguments) #f)))

(define (keyword-value form keyword)
  "Return the value FORM gives KEYWORD, or @code{#f} when it carries none.

A keyword that is not among the call's own arguments is what a form with the
halves written in the wrong place looks like, so answering @code{#f} makes that
a failed assertion rather than an error in the case."
  (let ((pair (memq keyword form)))
    (and pair (cadr pair))))

(define (apps-expression-cases)
  "Return the cases for the expression `maak install-apps' hands Guile.

The task builds one string and Guile evaluates it, so the string is the
production code: a form that reads but cannot expand is a command that dies with
\"source expression failed to match any pattern\" before anything is installed.
That is what happened here - the two halves were written inside the `@' form,
which takes a module and a name and nothing else - so the cases ask the two
questions separately: is the form one Guile can expand, and does it still say
which halves were asked for."
  (let* ((both (expression-form ((@@ (maak) install-apps-expression) '())))
         (packages (expression-form ((@@ (maak) install-apps-expression)
                                     '("packages"))))
         (flatpak (expression-form ((@@ (maak) install-apps-expression)
                                    '("flatpak")))))
    (list
     (assert-true (expands? both)
       #:name "No half named is a form Guile can expand")
     (assert-true (expands? flatpak)
       #:name "And so is one half named")
     (assert-equal #:expect #t
       #:got (keyword-value both #:distribution?)
       #:name "Both halves is the distribution's own")
     (assert-equal #:expect #t
       #:got (keyword-value both #:flatpak?)
       #:name "And the account's")
     (assert-equal #:expect #t
       #:got (keyword-value packages #:distribution?)
       #:name "`packages' asks for the distribution's half")
     (assert-equal #:expect #f
       #:got (keyword-value packages #:flatpak?)
       #:name "And leaves the Flatpak ones out")
     (assert-equal #:expect #f
       #:got (keyword-value flatpak #:distribution?)
       #:name "`flatpak' leaves the distribution's half out")
     (assert-equal #:expect #t
       #:got (keyword-value flatpak #:flatpak?)
       #:name "And asks for the account's"))))

(define (font-face-cases)
  "Return the cases for the faces `maak install-font-files' installs.

The three faces are settings, and this task is the thing that puts them on the
machine: a setting renamed in one place and not the other is a desktop drawn in
whatever fontconfig falls back to - the menu bar and the launcher in Arial, Emacs
in the distribution's monospace - which is a failure nothing else notices, because
a missing font is not an error anywhere.

The checksums are checked for their shape rather than for their value: 64
characters, on a file that ends in `.ttf'.  A pin typed short is a download that
fails `sha256sum' at install time, and the cheapest place to catch it is here."
  (let ((faces (@@ (maak) desktop-font-faces))
        (settings (map (lambda (setting) (setting))
                       (list heks-linux-mono-font
                             heks-linux-sans-font
                             heks-linux-serif-font))))
    (list
     (assert-equal #:expect (sort settings string<?)
       #:got (sort (map car faces) string<?)
       #:name "The faces the desktop configures are the faces this installs")
     (assert-equal #:expect '()
       #:got (remove (lambda (face) (string-prefix? "https://" (caddr face)))
                     faces)
       #:name "Every face is fetched over https")
     (assert-equal #:expect '()
       #:got (append-map (lambda (face)
                           (remove (lambda (file)
                                     (and (string-suffix? ".ttf" (car file))
                                       (= 64 (string-length (cdr file)))))
                                   (cdddr face)))
                         faces)
       #:name "Every file is a TrueType file pinned by a 64-character checksum"))))

(define (render-shell)
  (suite "The Shell A Render Runs In" #:concurrent? #f
    (test "A Render Asks For Its Own Manifest, Not The Development One"
      (render-shell-cases))))

(define (description-tree-cases)
  "Return the cases for the Debian description's renderer trees.

live-build runs as root and writes in auto/ and config/.  A build that stopped
before handing them back leaves files this account cannot remove, and the next
render is an `rm' refused; the task claims them back before it renders."
  (let* ((directory (format #f "/tmp/heks-maak-trees-~a" (getpid)))
         (nested (format #f "~a/config/hooks/live" directory))
         (path (format #f "~a/x.hook.chroot" nested)))
    (catch #t (lambda () (mkdir directory)) (lambda arguments #f))
    (system* "mkdir" "-p" nested)
    (call-with-output-file path (lambda (port) (display "" port)))
    (list
     (assert-true (not ((@@ (maak) file-tree-foreign-owner?)
                        (getuid) directory))
       #:name "A tree this account owns is its own")
     (assert-true ((@@ (maak) file-tree-foreign-owner?)
                   (+ (getuid) 1) directory)
       #:name "A file under another owner is found through the directories")
     (assert-true (not ((@@ (maak) file-tree-foreign-owner?)
                        (getuid) (format #f "~a/not-there" directory)))
       #:name "A tree that is not there is not somebody else's"))))

(define (the-clean-up)
  (suite "What The Clean-Up Unmounts" #:concurrent? #f
    (test "A Busy Mount Is Detached, And One That Stays Stops"
      (image-clean-cases))))

(define (description-trees)
  (suite "The Debian Description's Renderer Trees" #:concurrent? #f
    (test "A Tree Another Account Owns Is Found"
      (description-tree-cases))))

(define (the-applications)
  (suite "The Expression The Applications Are Installed With" #:concurrent? #f
    (test "The Halves Are Arguments Of The Call, Not Of The Module Form"
      (apps-expression-cases))))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (image-clean-machine name umount-body)
  "Return a machine that has one mount under its description, and the path of it.

The mount table is a file the `findmnt` stub prints and the `umount` stub edits:
what is left in it when the script asks a second time is what the script thinks
is still mounted.  @var{umount-body} is the shell the `umount` stub runs, so a
case says whether the mount comes off or stays.
"
  (let* ((machine (test-machine name))
         (base (format #f "~a/dist/image" (machine-root machine)))
         (target (format #f "~a/work-rootfs/dev" base))
         (mounts (machine-path machine "mounts")))
    (make-directories target)
    (call-with-output-file mounts
                           (lambda (port) (display (format #f "~a\n" target) port)))
    (stub! machine "findmnt" (format #f "cat ~a 2>/dev/null || true" mounts))
    (stub! machine "mountpoint" "exit 0")
    (stub! machine "umount" (format #f umount-body mounts mounts mounts mounts))
    (stub! machine "rm" "exit 0")
    (list machine base target mounts)))

(define (image-clean-cases)
  "Return the cases for what `maak image-clean' unmounts, and what it refuses.

A build that is interrupted leaves the host's /dev, /proc and /sys bound into its
work directory, and `rm -rf' of a tree with a bind mount inside it deletes the
filesystem on the other end.  The mount that would not come off was the one that
stopped the clean-up: @code{umount -R -f} on a bind mount a process still has
open answers @samp{target is busy}, and the task stopped there with the tree
where it was."
  (list
   (let* ((parts (image-clean-machine
                  "clean-busy"
                  "if [ \"$2\" = \"-l\" ]; then
    grep -v -F \"$3\" ~a > ~a.tmp; mv ~a.tmp ~a; exit 0
fi
echo 'target is busy' >&2
exit 32"))
          (machine (car parts))
          (base (cadr parts))
          (target (caddr parts))
          (run (machine-run machine
                            (render-script! machine "heks-image-clean"
                                            ((@@ (maak) image-clean-script)))
                            (list base)))
          (calls (machine-calls machine)))
     (list
      (assert-equal #:expect 0
        #:got (car run)
        #:name "A mount that is busy does not stop the clean-up")
      (assert-true (not (eq? #f (member (list "umount" "-R" target) calls)))
        #:name "It is asked to come off the ordinary way first")
      (assert-true (not (eq? #f (member (list "umount" "-R" "-l" target) calls)))
        #:name "And detached when the kernel says it is busy")
      (assert-true (if (any (lambda (call)
                              (and (equal? (car call) "rm")
                                (member "--one-file-system" call)))
                            calls)
                     #t
                     #f)
        #:name "Then the work tree is removed, still one filesystem at a time")))
   (let* ((parts (image-clean-machine
                  "clean-stuck"
                  "echo 'target is busy' >&2
exit 32"))
          (machine (car parts))
          (base (cadr parts))
          (target (caddr parts))
          (run (machine-run machine
                            (render-script! machine "heks-image-clean"
                                            ((@@ (maak) image-clean-script)))
                            (list base)))
          (calls (machine-calls machine)))
     (list
      (assert-equal #:expect 1
        #:got (car run)
        #:name "A mount that stays mounted stops the task")
      (assert-true (contains? (cdr run) "still mounted")
        #:name "It says what is still mounted")
      (assert-true (contains? (cdr run) target)
        #:name "It names the mount")
      (assert-true (not (any (lambda (call) (equal? (car call) "rm")) calls))
        #:name "And nothing was removed under it")))))

(define (the-faces)
  (suite "The Faces The Desktop Is Drawn In" #:concurrent? #f
    (test "The Settings Are What Gets Installed, And Every Pin Is A Pin"
      (font-face-cases))))

(define (render-expression-cases)
  "Return the cases for the expression `render-configs' hands Guile.

`render-configs!' renders the GTK pass, runs the dconf writers and writes the
rest as one transaction, and its writers are a keyword argument.  A third
positional list is what Guile reads as a keyword - the tree had one, and every
`maak home-reconfigure' died in `render-configs!' with
@samp{Invalid keyword: (...)} before a single file was written.  The expression
is read as data and applied to a lambda with the same signature, so the check is
what the machine will call rather than what the source says."
  (let* ((expression ((@@ (maak) render-configs-expression)
                      '((gtk gtk3) (dconf dconf))
                      #:locale? #t))
         (datum (call-with-input-string expression read))
         (call (caddr datum))
         (arguments (map (lambda (form) (eval form (current-module)))
                         (cdr call)))
         (recorded (apply (lambda* (gtk others #:key (scripts '()))
                            (list gtk others scripts))
                          arguments)))
    (list
     (assert-equal #:expect 'begin
       #:got (car datum)
       #:name "One expression, in the render's own process")
     (assert-equal #:expect '((@ (heks-linux prelude) install-locale-catalogue))
       #:got (cadr datum)
       #:name "The catalogue comes first, before any surface")
     (assert-equal #:expect #:scripts
       #:got (list-ref call 3)
       #:name "The dconf writers are a keyword, not a third argument")
     (assert-equal #:expect ((@@ (maak) dconf-writer-paths))
       #:got (caddr recorded)
       #:name "And the two writers are what the render runs between the passes")
     (assert-equal #:expect '((dconf dconf))
       #:got (cadr recorded)
       #:name "The rest of the surfaces come after them"))))

(define (the-render-expression)
  (suite "The Render Expression" #:concurrent? #f
    (test "The Dconf Writers Are A Keyword, Not A Positional List"
      (render-expression-cases))))

(define (doctor-check name status detail)
  "Return a doctor check whose probe answers @var{status} with @var{detail}."
  (list name 'common "install it where it comes from"
        (lambda () (cons status detail))))

(define (image-doctor-cases)
  "Return the cases for the doctor that asks the build machine's questions.

The questions are data and each answer is one of three - ok, missing, unknown -
so a machine that cannot be asked is never reported as ready.  The cases play
the report with checks of their own rather than asking this machine, which may
have any of the tools.
"
  (list
   (assert-equal #:expect
     '(space unshare store mounts void-mklive xbps-src caches root live-build)
     #:got (map car ((@@ (maak) image-doctor-checks)))
     #:name "The questions are asked in the documented order")
   (let* ((checks (list (doctor-check 'space 'ok "40 GB free")
                        (doctor-check 'unshare 'missing "unshare is not on PATH")))
          (report ((@@ (maak) image-doctor-report) #:checks checks)))
     (list
      (assert-equal #:expect #f
        #:got (car report)
        #:name "A machine missing one answer is not ready")
      (assert-equal #:expect '(ok missing)
        #:got (map (lambda (row) (cadr row)) (cdr report))
        #:name "Each question keeps its own answer")
      (assert-true (contains?
                    (string-join ((@@ (maak) image-doctor-lines) report) "\n")
                    "missing")
        #:name "And the report says which answer is missing")))
   (let* ((checks (list (doctor-check 'space 'unknown "df could not answer")))
          (report ((@@ (maak) image-doctor-report) #:checks checks)))
     (list
      (assert-equal #:expect #f
        #:got (car report)
        #:name "A question that could not be asked is not a yes")
      (assert-true (contains?
                    (string-join ((@@ (maak) image-doctor-lines) report) "\n")
                    "unknown")
        #:name "The report says unknown rather than ok")))
   (let* ((checks (list (doctor-check 'space 'ok "40 GB free")
                        (list 'live-build 'debian "install live-build"
                              (lambda () (cons 'missing "no live-build")))
                        (list 'void-mklive 'void "clone void-mklive"
                              (lambda () (cons 'ok "the scripts are there")))))
          (void-report ((@@ (maak) image-doctor-report)
                        #:media 'void #:checks checks)))
     (list
      (assert-equal #:expect '(space void-mklive)
        #:got (map car (cdr void-report))
        #:name "The Void medium's questions leave the Debian ones out")
      (assert-equal #:expect #t
        #:got (car void-report)
        #:name "So a Void-only machine is ready without live-build")))
   (list
    (assert-equal #:expect 'unknown
      #:got (car ((@@ (maak) image-doctor-space-status) #:free #f))
      #:name "A df that answers nothing is unknown, not adequate")
    (assert-equal #:expect 'missing
      #:got (car ((@@ (maak) image-doctor-space-status) #:free 5))
      #:name "Less room than a build needs is missing")
    (assert-equal #:expect 'ok
      #:got (car ((@@ (maak) image-doctor-space-status) #:free 40))
      #:name "Enough room is ok"))
   (let ((raised
          (catch #t
                 (lambda ()
                   ((@@ (maak) image-doctor-required!)
                    #:checks (list (doctor-check 'space 'missing "4 GB free")))
                   #f)
                 (lambda (key . args)
                   (format #f "~s" (cons key args))))))
     (assert-true (and raised (contains? raised "space")
                    (contains? raised "4 GB free"))
       #:name "A build refuses to start naming the question it is missing"))))

(define (the-image-doctor)
  (suite "The Build Machine's Doctor" #:concurrent? #f
    (test "The Questions Are Asked, Answered And Refused" (image-doctor-cases))))

(define (slurp-port port)
  "Return everything left to read on @var{port}."
  (let loop ((lines '()) (line (read-line port)))
    (if (eof-object? line)
      (string-concatenate-reverse lines)
      (loop (cons (string-append line "\n") lines) (read-line port)))))

(define (in-an-ascii-locale expression)
  "Return the standard output of @var{expression} in a Guile whose locale is C.

@command{env} sets the two variables for the child alone, because the suite has
every case in flight at once and a variable set in the parent before the fork
was another case's.  A machine whose glibc cannot resolve the locale its profile
names - a Guix profile that exports @env{GUIX_LOCPATH} to a directory holding no
locales - hands its tasks exactly this child: a Guile on @code{ANSI_X3.4-1968},
where a file it reads and an argv it passes on carry a @code{?} for every byte
of a character outside ASCII.

@var{expression} is ASCII: the child reads it as bytes, so a character written
into it would arrive as the very @code{?} the case is about."
  (let ((port (open-pipe* OPEN_READ
                          "env" "LC_ALL=C" "LANG=C"
                          "guile" "--no-auto-compile" "-L" "./src" "-L" "."
                          "-c" expression)))
    (let ((text (slurp-port port)))
      (close-pipe port)
      text)))

(define (locale-cases)
  "Return the cases for the locale a task process starts in."
  (let ((file (format #f "~a/em-dash" (scratch-directory))))
    (call-with-output-file file
                           (lambda (port)
                             (set-port-encoding! port "UTF-8")
                             (display "lambda and an em dash: λ —\n" port)))
    (list
     (assert-true
       (contains?
        (in-an-ascii-locale
         (format #f "(display ((@ (maak) slurp) ~s))" file))
        "λ —")
       #:name "A file read in an ASCII locale keeps the character it was written with")
     (assert-true
       (contains?
        (in-an-ascii-locale
         (format #f
                 "(begin ((@ (maak) slurp) ~s)
                            (system* \"printf\" \"%s\" (string #\\x3bb #\\x2014)))"
                 file))
        "λ—")
       #:name "And an argv the task passes on keeps it too"))))

(define (the-locale)
  (suite "The Locale A Task Runs In" #:concurrent? #f
    (test "Text Survives A Machine Whose Locale Cannot Be Set" (locale-cases))))

(define (spec)
  ;; Sequential, and not for speed: the cases share the elevation command
  ;; parameter and the job library, and a parameterized environment is not
  ;; fiber-local - two cases at once each renewed the other's password, and the
  ;; job library unlocked a mutex it no longer held.  The suites say so
  ;; themselves: `veritas-run' orders the suites, and a suite's own cases run
  ;; concurrently unless the suite carries the flag.
  (veritas-run #:concurrent? #f
    (nothing-to-ask) (answers) (asked-once) (render-shell) (the-clean-up)
    (description-trees) (the-applications) (the-faces)
    (the-render-expression) (the-image-doctor) (the-locale)))
