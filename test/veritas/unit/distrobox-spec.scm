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
;; manifest and the program are both generated text, so the checks read the text.
;;
;; Cases that have to set something up return their assertions as a list, as
;; veritas reads a body for the assertions built while it runs and a `let' whose
;; assertions are not its last form would have them optimized away.  See the
;; note at the top of image-spec.scm.

;;; Code:

(define-module (veritas unit distrobox-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux distrobox)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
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

(define (script-cases)
  "Return the cases for the program, rendered for a scratch pair of directories."
  (let ((dir (scratch-dir "bin"))
        (config (scratch-dir "config")))
    (parameterize ((distrobox-script-dir dir)
                   (distrobox-config-dir config))
      (let ((script (distrobox-script)))
        (list
         (assert-true (string-prefix? "#!/usr/bin/env bash" script)
           #:name "The program is a bash script")
         (assert-true (occurs? script "distrobox assemble create --file")
           #:name "Creating the box reads the generated manifest")
         (assert-true (occurs? script
                               (format #f "~a/~a"
                                       config
                                       (distrobox-manifest-filename)))
           #:name
           "The program reads the manifest this configuration writes") (assert-true (occurs? script "apt-get install")
                                                                         #:name "A .deb file is installed by apt inside the box") (assert-true (occurs? script "dpkg --add-architecture i386")
                                                                                                                                    #:name
                                                                                                                                    "The program can enable the 32-bit libraries a .deb asks for")
         (assert-true (occurs? script "heks-deb put FILE DEST")
           #:name "The program copies a file into the box") (assert-true (occurs? script "distrobox enter --name \"$BOX\" -- cp --")
                                                              #:name
                                                              "A destination you own is copied without sudo")
         (assert-true (occurs? script "sudo cp --")
           #:name
           "A destination the box's root owns is written through sudo")
         (assert-true (and (occurs? script ".BitwigStudio")
                        (occurs? script "already running"))
           #:name
           "The doctor blames state another user owns for a false already-running")
         (assert-true (occurs? script
                               (format #f "BOX=\"~a\""
                                       (distrobox-container-name)))
           #:name "The program names the box the manifest creates"))))))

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

    (test "The Program Drives The Manifest"
      (script-cases))

    (test "Installing Writes Both Files"
      (install-cases))))

(define (render-heks-deb machine)
  "Return the path of @file{heks-deb} rendered onto @var{machine}.

The manifest's path is baked into the program, so the config directory the
program is rendered for is the machine's: a case that left the suite's own home
there would have the program read a file that is not its own."
  (let ((config (format #f "~a/.config/distrobox" (machine-home machine))))
    (ensure-directory-tree! config)
    (call-with-output-file (format #f "~a/heks-deb.ini" config)
                           (lambda (port) (display (distrobox-manifest) port)))
    (parameterize ((distrobox-config-dir config))
      (render-script! machine "heks-deb" (distrobox-script)))))

(define (box-present-stub)
  "Return a @command{distrobox} stub whose list names the box and whose enter
records its argv."
  "case \"$1\" in
    list) printf '%s\\n' 'ID  NAME  STATUS' 'deb deb Up' ;;
esac
exit 0")

(define (dispatching)
  (suite "The Program, Executed"
    (test "Running A Command Enters The Box It Names"
      ;; The break: a verb that reaches distrobox without `--name`, which enters
      ;; whichever box distrobox feels like, or one that assembles a box that is
      ;; already there - which is a rebuild over somebody's installed programs.
      (let* ((machine (test-machine "deb-run"))
             (script #f))
        (set! script (render-heks-deb machine))
        (let ((run (machine-run machine script '("run" "apt-get" "update")
                                #:stubs (list (list "distrobox"
                                                    (box-present-stub))))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The command ran")
          (assert-equal #:expect
            '(("distrobox" "list")
              ("distrobox" "enter" "--name" "deb" "--" "apt-get" "update"))
            #:got (machine-calls machine)
            #:name "The box is checked, named, and the command is one word per argument"))))

    (test "A Box That Is Not There Is Assembled, From The Manifest"
      (let* ((machine (test-machine "deb-create"))
             (script #f))
        (set! script (render-heks-deb machine))
        (let ((run (machine-run machine script '("create")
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
            #:name "It asks for the list, then assembles from the manifest the render wrote"))))

    (test "Install Without A File Is A Refusal, Not A Shell Line"
      (let* ((machine (test-machine "deb-install"))
             (script #f))
        (set! script (render-heks-deb machine))
        (let ((run (machine-run machine script '("install")
                                #:stubs (list (list "distrobox"
                                                    (box-present-stub))))))
          (assert-equal #:expect 1
            #:got (car run)
            #:name "It fails")
          (assert-equal #:expect '()
            #:got (machine-calls machine)
            #:name "And nothing is installed"))))

    (test "A Verb Nobody Taught It Is A Usage Error"
      (let* ((machine (test-machine "deb-unknown"))
             (script #f))
        (set! script (render-heks-deb machine))
        (let ((run (machine-run machine script '("frobnicate")
                                #:stubs '(("distrobox" "exit 0")))))
          (assert-equal #:expect 2
            #:got (car run)
            #:name "It is a usage error")
          (assert-true (occurs? (cdr run) "heks-deb create")
            #:name "And the usage is what it prints")
          (assert-equal #:expect '()
            #:got (machine-calls machine)
            #:name "And distrobox is not asked anything"))))))

(define (spec)
  (veritas-run distrobox-suite (dispatching)))
