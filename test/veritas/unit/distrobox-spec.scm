;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux distrobox): the assemble manifest that creates the
;; .deb box, and the heks-deb program that drives it.
;;
;; What matters here is that the box keeps everything distrobox shares by
;; default - the host home, its Wayland socket and its PipeWire socket - and
;; that the manifest names the packages a .deb program needs before that sharing
;; reaches it: the client libraries for PipeWire and for the Mesa drivers.  The
;; manifest is a data file and a string, so those checks read the text.
;;
;; The program was rendered shell and the checks read it back.  It is a dispatch
;; over argv builders now, so a case asserts the vector a verb runs - and runs the
;; program for the part a vector cannot answer: whether a box that is already there
;; is assembled again, what a verb with no file does, and which of the two copies
;; of `put' happened.

;;; Code:

(define-module (veritas unit distrobox-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux distrobox)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (occurs? text needle)
  "Whether TEXT contains NEEDLE."
  (not (eq? #f (string-contains text needle))))

(define (scratch-dir name)
  "Return a path under /tmp for a test that has to touch the filesystem."
  (format #f "/tmp/heks-distrobox-spec-~a/~a" (getpid) name))

(define (remove-tree! path)
  "Remove PATH and whatever is below it, so a run leaves nothing behind."
  (when (file-exists? path)
    (if (eq? 'directory (stat:type (stat path)))
      (begin
        (for-each (lambda (entry)
                    (remove-tree! (format #f "~a/~a" path entry)))
                  (cddr (scandir path)))
        (rmdir path))
      (delete-file path))))

(define (nvidia-cases)
  "Return the cases for the proprietary driver flag, both ways."
  (list (parameterize ((distrobox-nvidia? #t))
          (assert-true (occurs? (distrobox-manifest) "nvidia=true")
            #:name "An NVIDIA machine integrates its drivers"))
        (parameterize ((distrobox-nvidia? #f))
          (assert-true (occurs? (distrobox-manifest) "nvidia=false")
            #:name "Every other machine leaves the drivers alone"))))

(define (vector-cases)
  "Return the cases about the argument vectors the verbs run."
  (list
   (assert-equal #:expect
     '("distrobox" "enter" "--name" "deb" "--" "apt-get" "update")
     #:got (distrobox-enter-argv '("apt-get" "update"))
     #:name "A command inside the box is named by the box and run after --")
   (assert-equal #:expect
     '("distrobox" "enter" "--name" "deb" "--" "sudo" "apt-get" "install" "-y"
       "/home/me/a b.deb" "/home/me/c.deb")
     #:got (distrobox-install-argv '("/home/me/a b.deb" "/home/me/c.deb"))
     #:name "A .deb with a space in its path is one argument of apt's")
   (assert-equal #:expect
     '("distrobox" "assemble" "create" "--file" "/home/me/heks-deb.ini")
     #:got (distrobox-assemble-argv "/home/me/heks-deb.ini")
     #:name "Assembling reads the manifest by its path")
   (assert-equal #:expect
     '(("distrobox" "enter" "--name" "deb" "--" "cp" "--" "/tmp/a" "/opt/a")
       ("distrobox" "enter" "--name" "deb" "--" "sudo" "cp" "--" "/tmp/a" "/opt/a"))
     #:got (distrobox-put-argv "/tmp/a" "/opt/a")
     #:name "A destination the box's root owns is the second attempt")
   (assert-equal #:expect
     '("distrobox" "enter" "--name" "deb" "--" "sudo" "apt-get" "remove"
       "--purge" "-y" "bitwig-studio")
     #:got (distrobox-remove-argv '("bitwig-studio"))
     #:name "Removing a package purges it inside the box")
   (assert-equal #:expect
     '("distrobox" "enter" "--name" "deb" "--" "distrobox-export" "--app"
       "taken_notes")
     #:got (distrobox-export-argv "taken_notes")
     #:name "Exporting hands the box's exporter the application")
   (assert-equal #:expect '("distrobox" "rm" "--force" "deb")
     #:got (distrobox-rm-argv)
     #:name "Deleting the box forces it, because it has programs in it")
   (assert-equal #:expect 3
     #:got (length (distrobox-doctors-argv))
     #:name "The 32-bit half is three steps: the architecture, the index, the drivers")))

(define (install-cases)
  "Install into a scratch home and return the cases about what was written."
  (let ((bin (scratch-dir "bin"))
        (config (scratch-dir "config")))
    (parameterize ((distrobox-script-dir bin)
                   (distrobox-config-dir config))
      (install-distrobox-config))
    (let* ((script (format #f "~a/~a" bin (distrobox-script-filename)))
           (manifest (format #f "~a/~a" config (distrobox-manifest-filename)))
           (cases (list
                   (assert-true (file-exists? script)
                     #:name "Installing writes the program")
                   (assert-true (file-exists? manifest)
                     #:name "Installing writes the manifest")
                   (assert-true (not (zero?
                                      (logand (stat:mode (stat script)) #o111)))
                     #:name "The program is executable")
                   (assert-equal #:expect (distrobox-manifest)
                     #:got (call-with-input-file manifest
                                                 get-string-all)
                     #:name
                     "The manifest on disk is the rendered one"))))
      (remove-tree! (dirname bin))
      (remove-tree! (dirname config))
      cases)))

(define distrobox-suite
  (suite "distrobox Suite"
    (test "The Manifest Describes The Box"
      (assert-true (occurs? (distrobox-manifest)
                            (format #f "[~a]" (distrobox-container-name)))
        #:name "The manifest names the box")
      (assert-true (occurs? (distrobox-manifest)
                            (format #f "image=~a" (distrobox-image)))
        #:name "The manifest names the image to run it from")
      (assert-true (occurs? (distrobox-manifest) "replace=false")
        #:name "Assembling an existing box must not wipe it"))

    (test "The Box Gets Audio And A GPU"
      (assert-true (occurs? (distrobox-manifest)
                            "pipewire-audio-client-libraries")
        #:name "The box carries the PipeWire client libraries")
      (assert-true (occurs? (distrobox-manifest) "libasound2-plugins")
        #:name "ALSA applications are routed to PipeWire")
      (assert-true (occurs? (distrobox-manifest) "libpulse0")
        #:name "PulseAudio applications are routed to PipeWire")
      (assert-true (occurs? (distrobox-manifest) "mesa-vulkan-drivers")
        #:name "The box carries the Mesa drivers for this GPU"))

    (test "The NVIDIA Flag Follows The Machine"
      (nvidia-cases))

    (test "A Verb Is An Argument Vector"
      (vector-cases))

    (test "Installing Writes Both Files"
      (install-cases))))

(define* (render-heks-deb machine #:key (nvidia? #f))
  "Return the path of @file{heks-deb} rendered onto @var{machine}.

The manifest's path travels in the program, so the config directory it is
rendered for is the machine's: a case that left the suite's own home there would
have the program read a file that is not its own.
  "
  (let ((config (format #f "~a/.config/distrobox" (machine-home machine))))
    (ensure-directory-tree! config)
    (call-with-output-file (format #f "~a/heks-deb.ini" config)
                           (lambda (port) (display (distrobox-manifest) port)))
    (render-script! machine
                    "heks-deb"
                    (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                            (source-tree "heks-linux/distrobox")
                            (format #f
                                    "(use-modules (heks-linux distrobox)) ~
((@ (heks-linux distrobox) distrobox-main) (command-line) ~
#:box ~s #:manifest ~s #:nvidia? ~a)"
                                    (distrobox-container-name)
                                    (format #f "~a/heks-deb.ini" config)
                                    nvidia?)))))

(define (box-present-stub)
  "Return a @command{distrobox} stub whose list names the box and whose enter
records its argv."
  "case \"$1\" in
    list) printf '%s\\n' 'ID  NAME  STATUS' 'deb deb Up' ;;
esac
exit 0")

(define (root-owned-stub)
  "Return a distrobox stub whose plain cp is refused and whose sudo cp works.

@file{/opt} inside the box belongs to its root, so the copy as the user is the
attempt that loses there and the one after it is the copy that happens.
  "
  "case \"$*\" in
    *\"sudo cp\"*) exit 0 ;;
    *\" cp -- \"*) printf 'cp: cannot create regular file: Permission denied\\n' >&2
      exit 1 ;;
    list) printf '%s\\n' 'ID  NAME  STATUS' 'deb deb Up' ;;
esac
exit 0")

(define (calls-to machine program)
  "Return every call @var{machine} recorded to @var{program}."
  (filter (lambda (call) (equal? (car call) program))
          (machine-calls machine)))

(define (printed output)
  "Return the lines @var{output} holds that the program itself printed.

The suite merges a program's standard error into its output, and a module logs
while it loads, so a case about the doctor's findings drops the log lines and the
interpreter's warning about the locale.
  "
  (remove (lambda (line)
            (or (string-null? line)
              (string-prefix? "guile:" line)
              (string-prefix? "[" line)))
          (string-split output #\newline)))

(define (dispatching)
  (suite "The Program, Executed"
    (test "Running A Command Enters The Box It Names"
      ;; The break: a verb that reaches distrobox without `--name`, which enters
      ;; whichever box distrobox feels like, or one that assembles a box that is
      ;; already there - which is a rebuild over somebody's installed programs.
      (let* ((machine (test-machine "deb-run"))
             (script (render-heks-deb machine))
             (run (machine-run machine script '("run" "apt-get" "update")
                               #:stubs (list (list "distrobox"
                                                   (box-present-stub))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The command ran")
        (assert-equal #:expect
          '(("distrobox" "list")
            ("distrobox" "enter" "--name" "deb" "--" "apt-get" "update"))
          #:got (machine-calls machine)
          #:name "The box is checked, named, and the command is one word per argument")))

    (test "A Box That Is Not There Is Assembled, From The Manifest"
      (let* ((machine (test-machine "deb-create"))
             (script (render-heks-deb machine))
             (run (machine-run machine script '("create")
                               #:stubs '(("distrobox" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The box was created")
        (assert-equal #:expect
          (list '("distrobox" "list")
                (list "distrobox" "assemble" "create" "--file"
                      (format #f "~a/.config/distrobox/heks-deb.ini"
                              (machine-home machine))))
          #:got (machine-calls machine)
          #:name "It asks for the list, then assembles from the manifest the render wrote")
        (assert-true (and (member "the deb box is ready" (printed (cdr run))) #t)
          #:name "And says which box is ready")))

    (test "Install Without A File Is A Refusal, Not A Shell Line"
      (let* ((machine (test-machine "deb-install"))
             (script (render-heks-deb machine))
             (run (machine-run machine script '("install")
                               #:stubs (list (list "distrobox"
                                                   (box-present-stub))))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And nothing is installed")))

    (test "A .deb With A Space In Its Path Is Installed As One Argument"
      (let* ((machine (test-machine "deb-space"))
             (file (format #f "~a/a package.deb" (machine-home machine)))
             (script (render-heks-deb machine)))
        (call-with-output-file file (lambda (port) (display "deb" port)))
        (let ((run (machine-run machine script (list "install" file)
                                #:stubs (list (list "distrobox"
                                                    (box-present-stub))))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The file is installed")
          (assert-equal #:expect
            (list (list "distrobox" "list")
                  (list "distrobox" "enter" "--name" "deb" "--" "sudo"
                        "apt-get" "install" "-y" (canonicalize-path file)))
            #:got (calls-to machine "distrobox")
            #:name "The box is checked, then apt is handed the whole path"))))

    (test "A File The Box Does Not Have Yet Is Refused"
      (let* ((machine (test-machine "deb-missing"))
             (script (render-heks-deb machine))
             (run (machine-run machine script '("put" "/nowhere/a" "/opt/a")
                               #:stubs (list (list "distrobox"
                                                   (box-present-stub))))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And the box is not entered")))

    (test "A Directory Is Refused, Not A Crash"
      ;; The break: the answer to "is this a file" was a procedure Guile does not
      ;; have, so `heks-deb put' on a directory died with "Unbound variable"
      ;; instead of saying what was wrong.  The refusal is the program's own
      ;; sentence, which is the thing a person can act on.
      (let* ((machine (test-machine "deb-directory"))
             (script (render-heks-deb machine))
             (run (machine-run machine script
                               (list "put" (machine-home machine) "/opt/a")
                               #:stubs (list (list "distrobox"
                                                   (box-present-stub))))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-true (any (lambda (line) (occurs? line "is not a file"))
                          (printed (cdr run)))
          #:name "With the refusal the program writes, not an interpreter's backtrace")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And the box is not entered")))

    (test "A Copy The Box's Root Owns Says Nothing About The Attempt That Lost"
      ;; The break: the first attempt's cp printed "Permission denied" even
      ;; though the copy that happened was the sudo one after it, so a copy that
      ;; worked read as a failure and the file was where it was put all along.
      (let* ((machine (test-machine "deb-put-root"))
             (file (canonicalize-path
                    (let ((path (format #f "~a/thing.jar" (machine-home machine))))
                      (call-with-output-file path
                                             (lambda (port) (display "jar" port)))
                      path)))
             (script (render-heks-deb machine))
             (run (machine-run machine script (list "put" file "/opt/thing.jar")
                               #:stubs (list (list "distrobox"
                                                   (root-owned-stub))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The file is copied")
        (assert-equal #:expect #f
          #:got (any (lambda (line) (occurs? line "Permission denied"))
                     (printed (cdr run)))
          #:name "And the attempt that lost is not printed")
        (assert-equal #:expect
          (list (list "distrobox" "list")
                (list "distrobox" "enter" "--name" "deb" "--" "cp" "--"
                      file "/opt/thing.jar")
                (list "distrobox" "enter" "--name" "deb" "--" "sudo" "cp" "--"
                      file "/opt/thing.jar"))
          #:got (calls-to machine "distrobox")
          #:name "The second attempt is the one that happened")))

    (test "Exporting Names Each Application Once"
      ;; The break: the export verb handed the list of names to a builder that
      ;; takes one, so the program died in system* with "Wrong type (expecting
      ;; string)" instead of exporting anything.
      (let* ((machine (test-machine "deb-export"))
             (script (render-heks-deb machine))
             (run (machine-run machine script
                               '("export" "taken_notes" "com.bitwig.BitwigStudio")
                               #:stubs (list (list "distrobox"
                                                   (box-present-stub))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The applications are exported")
        (assert-equal #:expect
          (list (list "distrobox" "list")
                (list "distrobox" "enter" "--name" "deb" "--"
                      "distrobox-export" "--app" "taken_notes")
                (list "distrobox" "enter" "--name" "deb" "--"
                      "distrobox-export" "--app" "com.bitwig.BitwigStudio"))
          #:got (machine-calls machine)
          #:name "One exporter call per name, each naming one application")))

    (test "A Verb Nobody Taught It Is A Usage Error"
      (let* ((machine (test-machine "deb-unknown"))
             (script (render-heks-deb machine))
             (run (machine-run machine script '("frobnicate")
                               #:stubs '(("distrobox" "exit 0")))))
        (assert-equal #:expect 2
          #:got (car run)
          #:name "It is a usage error")
        (assert-true (occurs? (cdr run) "heks-deb create")
          #:name "And the usage is what it prints")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And distrobox is not asked anything")))

    (test "The Doctor Names What The Box Is Missing"
      ;; The break: a box that opens a window and plays no sound, with nothing
      ;; anywhere that says which socket the session did not share.
      (let* ((machine (test-machine "deb-doctor"))
             (script (render-heks-deb machine))
             (run (machine-run machine script '("doctor")
                               #:stubs (list (list "distrobox"
                                                   (box-present-stub))
                                             (list "podman" "exit 0"))
                               #:without '("nvidia-smi")))
             (lines (printed (cdr run))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A machine missing something answers non-zero")
        (assert-equal #:expect #f
          #:got (any (lambda (line) (occurs? line "missing: distrobox")) lines)
          #:name "The tools it found are not reported")
        (assert-equal #:expect
          (list (format #f "audio: no PipeWire socket at ~a/pipewire-0"
                        (machine-path machine "run")))
          #:got (remove (lambda (line)
                          (not (occurs? line "PipeWire socket")))
                        lines)
          #:name "The socket the session did not share is named by its path")))))

(define (spec)
  (veritas-run distrobox-suite (dispatching)))
