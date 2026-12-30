;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The .deb box: a Distrobox container for programs that ship only as a Debian
;; package, and the program that installs one in it.
;;
;; Two generated files:
;;
;; - @file{~/.config/distrobox/heks-deb.ini} is a @code{distrobox assemble}
;;   manifest that names the image, the guest-side libraries a .deb program
;;   needs before the desktop's audio and GPU reach it, and whether the
;;   proprietary NVIDIA driver is integrated.
;; - @file{~/.local/bin/heks-deb} assembles that box, installs @file{.deb}
;;   files in it with @code{apt-get}, runs a program, and exports one to the
;;   host's launcher.
;;
;; Nothing here copies the host's devices and sockets, because Distrobox already
;; shares them: the home directory, @env{XDG_RUNTIME_DIR} - and with it the
;; Wayland and PipeWire sockets - the D-Bus sessions, @file{/dev/dri} and
;; @file{/dev/nvidia*}, plus the uid, so a program inside the box plays through
;; this session's PipeWire and draws with this machine's GPU, and the files it
;; writes are yours.  What the manifest adds is the half Distrobox cannot: the
;; guest libraries - PipeWire's client libraries, libpulse0 and ALSA's plugins,
;; and Mesa - which a bare Debian image does not carry.
;;
;; The proprietary NVIDIA driver is the one thing not shared on its own, hence
;; @code{nvidia=}: it is detected from @file{/proc/driver/nvidia/version} when
;; the manifest is rendered, and can be overridden in distrobox-settings.scm.

;;; Code:

(define-module (heks-linux distrobox)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:export (distrobox-container-name
            distrobox-image
            distrobox-nvidia?
            distrobox-packages
            distrobox-init?
            distrobox-config-dir
            distrobox-manifest-filename
            distrobox-manifest-path
            distrobox-script-dir
            distrobox-script-filename
            distrobox-expand
            distrobox-manifest
            distrobox-script
            distrobox-box-present?
            distrobox-assemble-argv
            distrobox-ensure
            distrobox-enter-argv
            distrobox-install-argv
            distrobox-doctors-argv
            distrobox-put-argv
            distrobox-remove-argv
            distrobox-export-argv
            distrobox-rm-argv
            distrobox-doctor-lines
            distrobox-usage
            distrobox-main
            install-distrobox-config))

(define s
  (scriba-auto-logger))

;; ===========================================
;; What the box is
;; ===========================================

(define (distrobox-home)
  "Return the home directory the manifest and the program are rendered for."
  (or (getenv "HOME") "/tmp"))

(define (distrobox-expand path)
  "Return @var{path} with a leading @file{~/} expanded to the home directory.
The program is started from a shell and from the launcher, where a quoted tilde
is a literal character and not a directory, so its paths are absolute by the
time it is written."
  (if (and (string? path) (string-prefix? "~/" path))
    (format #f "~a/~a" (distrobox-home) (substring path 2))
    path))

;; The container's name.  It is also what the program is called in one word -
;; heks-deb - and what the manifest's section is named.
(define distrobox-container-name
  (make-parameter "deb"))

;; Debian stable is what a .deb is built for; a package from an Ubuntu release
;; that needs newer libraries is the one reason to change it.
(define distrobox-image
  (make-parameter "docker.io/library/debian:stable"))

;; The proprietary driver is the only thing Distrobox does not share by
;; itself: Intel and AMD GPUs arrive through /dev/dri, which is bound anyway.
(define (distrobox-nvidia-driver-present?)
  "Return @code{#t} when the proprietary NVIDIA driver is loaded."
  (file-exists? "/proc/driver/nvidia/version"))

(define distrobox-nvidia?
  (make-parameter (distrobox-nvidia-driver-present?)))

;; Installed when the box is first created, because a bare Debian image has
;; nothing to speak to PipeWire with and nothing to drive the GPU.  pactl and
;; glxinfo are here so that checking the result needs no second install.
(define distrobox-packages
  (make-parameter '("libasound2-plugins"
                    "libegl1"
                    "libgl1"
                    "libpulse0"
                    "mesa-utils"
                    "mesa-vulkan-drivers"
                    "pipewire-audio-client-libraries"
                    "pulseaudio-utils"
                    "xdg-utils")))

;; A box with an init is a small system rather than an application container:
;; it has its own systemd, which is what a package whose daemon must run
;; needs, and it loses the host's process integration.
(define distrobox-init?
  (make-parameter #f))

;; ===========================================
;; Where the files go
;; ===========================================

(define distrobox-config-dir
  (make-parameter (format #f "~a/.config/distrobox" (distrobox-home))))

(define distrobox-manifest-filename
  (make-parameter "heks-deb.ini"))

(define distrobox-script-dir
  (make-parameter (format #f "~a/.local/bin" (distrobox-home))))

(define distrobox-script-filename
  (make-parameter "heks-deb"))

;; ===========================================
;; The manifest
;; ===========================================

(define (distrobox-manifest)
  "Return the @code{distrobox assemble} manifest for the .deb box.

@code{replace=false} is deliberate: assembling a box that already exists must
not rebuild it, or every command would undo the programs installed in it."
  (format #f "# ====== Heks-Linux: the .deb box ======
#
# auto-generated file, DO NOT EDIT!  Rendered from (heks-linux distrobox);
# run maak install-distrobox to write it again.
#
# Distrobox shares the home directory, the Wayland and PipeWire sockets and
# /dev/dri with the container, so a program installed in this box uses this
# session's audio and GPU.  nvidia=true is for the proprietary driver, the one
# thing that is not shared on its own.

[~a]
image=~a
additional_packages=\"~a\"
nvidia=~a
init=~a
pull=true
replace=false
start_now=false
"
          (distrobox-container-name)
          (distrobox-image)
          (string-join (distrobox-packages) " ")
          (if (distrobox-nvidia?) "true" "false")
          (if (distrobox-init?) "true" "false")))

;; ===========================================
;; The program
;; ===========================================

;; ===========================================
;; The program
;; ===========================================

;; Where the program writes and where it reads its manifest back: the pair is what
;; `ensure' asks about, so it is derived once.
(define (distrobox-manifest-path)
  "Return the path of the manifest @file{heks-deb} assembles from.

@example
(distrobox-manifest-path)
@result{} \"/home/me/.config/distrobox/heks-deb.ini\"
@end example"
  (format #f "~a/~a" (distrobox-config-dir) (distrobox-manifest-filename)))

(define distrobox-program-port
  (make-parameter (current-output-port)))

(define distrobox-error-port
  (make-parameter (current-error-port)))

(define (distrobox-refuse port format-string . arguments)
  "Say why the program stopped on @var{port} and answer the failure status, 1.

Every refusal is one line, prefixed with the program's name, so a person who ran
it from a terminal sees which verb refused instead of a shell's own answer.
  "
  (format port "heks-deb: ~a~%" (apply format #f format-string arguments))
  1)

;; ===========================================
;; The box
;; ===========================================

(define* (distrobox-box-present? #:key (box (distrobox-container-name)))
  "Return @code{#t} when @command{distrobox} lists a box called @var{box}.

The question is asked of @command{distrobox}'s own list rather than of a directory
or a container runtime: a box somebody made by hand and one this program made are
the same box to every verb here.

@example
(distrobox-box-present? #:box \"deb\")
@end example"
  (any (lambda (line)
         (member box (remove string-null? (string-split line #\space))))
       (command-lines '("distrobox" "list"))))

(define (distrobox-assemble-argv manifest)
  "Return the command that assembles a box from @var{manifest}."
  (list "distrobox" "assemble" "create" "--file" manifest))

(define* (distrobox-ensure #:key
                           (box (distrobox-container-name))
                           (image (distrobox-image))
                           (manifest (distrobox-manifest-path))
                           (error-port (distrobox-error-port)))
  "Assemble the box when it is not there, and answer the exit status.

Assembling a box that already exists is a no-op - the manifest says
@code{replace=false} - so this runs before every verb and never rebuilds a box
that has programs installed in it.  A machine with no manifest is told which task
writes one, rather than assembling from nothing.

@example
(distrobox-ensure)
@result{} 0
@end example"
  (cond
    [(not (file-exists? manifest))
     (distrobox-refuse error-port
                       "no manifest at ~a: run maak install-distrobox"
                       manifest)]
    [(distrobox-box-present? #:box box) 0]
    [else
      (format error-port "assembling the ~a box from ~a~%" box image)
      (if (zero? (command-run (distrobox-assemble-argv manifest)))
        0
        (distrobox-refuse error-port
                          "could not assemble the ~a box from ~a"
                          box
                          manifest))]))

;; ===========================================
;; The verbs, as argument vectors
;; ===========================================

(define* (distrobox-enter-argv command #:key (box (distrobox-container-name)))
  "Return the command that runs @var{command} inside @var{box}.

@var{command} is an argument vector of its own - the box's program and its
arguments - so nothing of it is a word a shell has to read.

@example
(distrobox-enter-argv '(\"apt-get\" \"update\"))
@result{} (\"distrobox\" \"enter\" \"--name\" \"deb\" \"--\" \"apt-get\" \"update\")
@end example"
  (append (list "distrobox" "enter" "--name" box "--") command))

(define* (distrobox-install-argv files #:key (box (distrobox-container-name)))
  "Return the command that installs the @file{.deb} @var{files} in @var{box}.

The host's home is the container's home, so these paths hold inside the box; apt
also pulls the dependencies the package names."
  (distrobox-enter-argv (append (list "sudo" "apt-get" "install" "-y") files)
                        #:box box))

(define* (distrobox-doctors-argv #:key (box (distrobox-container-name)))
  "Return the commands that enable the 32-bit half of the box, in order.

A @file{.deb} whose dependencies end in @code{:i386} needs the 32-bit half of
Debian, which a fresh box does not have: every one of them then answers that it is
not installable.  Adding an architecture twice is a no-op, so these run every
time.
  "
  (list (distrobox-enter-argv '("sudo" "dpkg" "--add-architecture" "i386")
                              #:box box)
        (distrobox-enter-argv '("sudo" "apt-get" "update") #:box box)
        (distrobox-enter-argv '("sudo" "apt-get" "install" "-y"
                                "libgl1:i386" "libgl1-mesa-dri:i386"
                                "libglx-mesa0:i386")
                              #:box box)))

(define* (distrobox-put-argv source destination
                             #:key (box (distrobox-container-name)))
  "Return the two commands that copy @var{source} to @var{destination} in the box.

A destination you own takes the copy as you; one the box's root owns, such as
@file{/opt}, needs the second attempt - so both are returned, in order, and the
first that answers 0 is the one that happened.
  "
  (list (distrobox-enter-argv (list "cp" "--" source destination) #:box box)
        (distrobox-enter-argv (list "sudo" "cp" "--" source destination)
                              #:box box)))

(define* (distrobox-remove-argv packages #:key (box (distrobox-container-name)))
  "Return the command that removes @var{packages} from @var{box}."
  (distrobox-enter-argv (append (list "sudo" "apt-get" "remove" "--purge" "-y")
                                packages)
                        #:box box))

(define* (distrobox-export-argv application #:key (box (distrobox-container-name)))
  "Return the command that puts @var{application} in the host's launcher."
  (distrobox-enter-argv (list "distrobox-export" "--app" application)
                        #:box box))

(define* (distrobox-rm-argv #:key (box (distrobox-container-name)))
  "Return the command that deletes @var{box} and every program in it."
  (list "distrobox" "rm" "--force" box))

;; ===========================================
;; The doctor
;; ===========================================

;; The socket distrobox shares with the session, which is where a program inside
;; the box finds its sound: PipeWire's own, not PulseAudio's.
(define (distrobox-pipewire-socket)
  "Return the path of the session's PipeWire socket, as the box sees it.

A path rather than a question: the doctor reports it when it is missing, which is
the sentence a person can act on.
  "
  (format #f "~a/pipewire-0"
          (let ((runtime (getenv "XDG_RUNTIME_DIR")))
            (if (and runtime (not (string-null? runtime)))
              runtime
              "/nonexistent"))))

(define (distrobox-bitwig-dir)
  "Return the Bitwig state directory the doctor blames, or @code{#f} when there is none.

Bitwig's own lock is a file in this directory, and one written by another user - an
install ran as root, an old copy from another account - makes the program inside
the box say it is already running.  The doctor names the directory and the one
command that removes it, because that is the whole fix.
  "
  (let ((path (format #f "~a/.BitwigStudio" (distrobox-home))))
    (and (file-exists? path) path)))

(define* (distrobox-doctor-lines #:key (nvidia? (distrobox-nvidia?))
                                 (tools '("distrobox" "podman")))
  "Return the doctor's findings, one line each, and whether anything is missing.

An empty list is a machine whose box has everything it shares; every other answer
is a sentence about one thing, in the order a person would check them: the tools,
the session, the sound, the GPU, and the state another user owns.

@example
(distrobox-doctor-lines)
@end example"
  (let* ((missing-tools
          (filter-map (lambda (tool)
                        (and (not (command-on-path? tool))
                          (format #f "missing: ~a (maak install-xbps or maak install-apt)"
                                  tool)))
                      tools))
         (session (and (not (getenv "WAYLAND_DISPLAY"))
                    "session: WAYLAND_DISPLAY is unset; no window will open"))
         (sound (and (not (file-exists? (distrobox-pipewire-socket)))
                  (format #f "audio: no PipeWire socket at ~a"
                          (distrobox-pipewire-socket))))
         (graphics (and (not (file-exists? "/dev/dri"))
                     "graphics: /dev/dri is absent; the box gets no GPU"))
         (driver (and (command-on-path? "nvidia-smi")
                   (not nvidia?)
                   "graphics: the NVIDIA driver is loaded but the box was made without it"))
         (bitwig (and (distrobox-bitwig-dir)
                   (not (access? (distrobox-bitwig-dir) W_OK))
                   (format #f
                           "programs: ~a belongs to another user, so Bitwig will \
say it is already running; heks-deb run sudo rm -rf ~a"
                           (distrobox-bitwig-dir)
                           (distrobox-bitwig-dir))))
         (lines (filter identity
                        (append missing-tools
                                (list session sound graphics driver bitwig)))))
    (values lines (null? lines))))

;; ===========================================
;; The verbs
;; ===========================================

(define (distrobox-usage)
  "Return the program's usage text, as the lines it prints."
  (list "heks-deb: .deb programs in a container that shares this session"
        ""
        "  heks-deb create            assemble the box from the manifest"
        "  heks-deb install FILE...   install .deb files with apt inside the box"
        "  heks-deb i386              enable 32-bit libraries for a .deb that asks"
        "  heks-deb put FILE DEST     copy a file to a path inside the box"
        "  heks-deb remove PKG...     remove packages from the box"
        "  heks-deb run CMD [ARG...]  run a command inside the box"
        "  heks-deb shell             a shell inside the box"
        "  heks-deb export APP        export an application to the host launcher"
        "  heks-deb list              every distrobox on this machine"
        "  heks-deb rm                delete the box and everything in it"
        "  heks-deb doctor            what the box needs, and what is missing"
        ""
        "The box shares the host's home, Wayland socket, PipeWire socket and"
        "GPU, so a graphical .deb program opens on this session and plays"
        "through the same sound server as everything else."))

;; Each verb answers the exit status of the run, so main has nothing to decide:
;; `0' is done and any other number is what the program that failed answered.
(define* (distrobox-verb-install files #:key box manifest error-port)
  "Install the existing @file{.deb} @var{files} in the box, and answer the status."
  (when (null? files)
    (exit (distrobox-refuse error-port "install: name at least one .deb file")))
  (let ((missing (find (lambda (file) (not (file-exists? file))) files)))
    (when missing
      (exit (distrobox-refuse error-port "install: ~a does not exist" missing))))
  (let ((status (distrobox-ensure #:box box #:manifest manifest
                                  #:error-port error-port)))
    (if (zero? status)
      (command-run (distrobox-install-argv (map canonicalize-path files)
                                           #:box box))
      status)))

(define* (distrobox-verb-i386 #:key box manifest error-port)
  "Enable the 32-bit half of the box, and answer the status of the last step."
  (let ((status (distrobox-ensure #:box box #:manifest manifest
                                  #:error-port error-port)))
    (if (zero? status)
      (fold (lambda (argv last) (if (zero? last) (command-run argv) last))
            0
            (distrobox-doctors-argv #:box box))
      status)))

(define* (distrobox-verb-put arguments #:key box manifest error-port)
  "Copy one file to one path inside the box, and answer the status."
  (unless (= 2 (length arguments))
    (exit (distrobox-refuse error-port
                            "put: name a file and a destination inside the box")))
  (let* ((file (first arguments))
         (destination (second arguments))
         (source (and (file-exists? file) (canonicalize-path file))))
    (unless source
      (exit (distrobox-refuse error-port "put: ~a does not exist" file)))
    (unless (eq? 'regular (stat:type (stat source)))
      (exit (distrobox-refuse error-port "put: ~a is not a file" file)))
    ;; The host's home and /tmp are the box's own paths; anything else the host
    ;; has is bound read-only under /run/host, which is where the source is read
    ;; from.
    (let* ((home (distrobox-home))
           (inside (if (or (string-prefix? (format #f "~a/" home) source)
                         (string-prefix? "/tmp/" source))
                     source
                     (format #f "/run/host~a" source)))
           (status (distrobox-ensure #:box box #:manifest manifest
                                     #:error-port error-port)))
      (if (zero? status)
        (let loop ((commands (distrobox-put-argv inside destination #:box box))
                   (last 1))
          (if (null? commands)
            last
            (let* ((rest (cdr commands))
                   ;; The attempt another one covers says nothing: a copy that
                   ;; worked must not read as one that failed.
                   (answered (if (null? rest)
                               (command-run (car commands))
                               (with-error-to-file "/dev/null"
                                                   (lambda ()
                                                     (command-run (car commands)))))))
              (if (zero? answered)
                answered
                (loop rest answered)))))
        status))))

(define* (distrobox-verb-packages arguments argv-builder #:key box manifest
                                  error-port what)
  "Remove @var{arguments} from the box, and answer the status.

@var(argv-builder) is the verb's own - @code{distrobox-remove-argv} - and
@var{what} names what a person forgot to type.
  "
  (when (null? arguments)
    (exit (distrobox-refuse error-port "~a: name at least one" what)))
  (let ((status (distrobox-ensure #:box box #:manifest manifest
                                  #:error-port error-port)))
    (if (zero? status)
      (command-run (argv-builder arguments #:box box))
      status)))

(define* (distrobox-verb-export arguments #:key box manifest error-port)
  "Export @var{arguments} to the host's launcher, and answer the status.

@command{distrobox-export} takes one application, so the names are exported in
turn and the first that fails is the answer.
  "
  (when (null? arguments)
    (exit (distrobox-refuse error-port "export: name at least one")))
  (let ((status (distrobox-ensure #:box box #:manifest manifest
                                  #:error-port error-port)))
    (if (zero? status)
      (fold (lambda (application last)
              (if (zero? last)
                (command-run (distrobox-export-argv application #:box box))
                last))
            0
            arguments)
      status)))

(define* (distrobox-verb-run arguments #:key box manifest error-port)
  "Run @var{arguments} inside the box, and answer the program's status."
  (when (null? arguments)
    (exit (distrobox-refuse error-port "run: name a command")))
  (let ((status (distrobox-ensure #:box box #:manifest manifest
                                  #:error-port error-port)))
    (if (zero? status)
      (command-run (distrobox-enter-argv arguments #:box box))
      status)))

(define* (distrobox-verb-shell #:key box manifest error-port)
  "A shell inside the box, and its status."
  (let ((status (distrobox-ensure #:box box #:manifest manifest
                                  #:error-port error-port)))
    (if (zero? status)
      (command-run (distrobox-enter-argv '() #:box box))
      status)))

(define* (distrobox-verb-doctor #:key (nvidia? (distrobox-nvidia?))
                                (port (distrobox-program-port)))
  "Report what the box needs and what is missing, and answer the status.

0 is a machine whose box has every device it shares; 1 names what is missing, one
line each, because the doctor is what a person runs before believing a program
that will not open.
  "
  (call-with-values (lambda () (distrobox-doctor-lines #:nvidia? nvidia?))
    (lambda (lines whole?)
      (if whole?
        (begin
          (format port "every device the box shares is present~%")
          0)
        (begin
          (for-each (lambda (line) (format port "~a~%" line)) lines)
          1)))))

(define* (distrobox-main args #:key
                         (box (distrobox-container-name))
                         (image (distrobox-image))
                         (manifest (distrobox-manifest-path))
                         (nvidia? (distrobox-nvidia?))
                         (port (distrobox-program-port))
                         (error-port (distrobox-error-port)))
  "Dispatch one verb of @file{heks-deb} and exit.

@var{args} is @code{(command-line)}: the verb, then its arguments.

@var{box}, @var{image}, @var{manifest} and @var{nvidia?} are rendered into the
launcher, because the program that runs on the machine cannot read this module's
settings - and the manifest is the file @code{ensure} assembles from, so it has to
be the one @code{maak install-distrobox} wrote.

@example
(distrobox-main '(\"heks-deb\" \"run\" \"apt-get\" \"update\"))
@end example"
  (let ((verb (and (pair? (cdr args)) (cadr args)))
        (rest (if (pair? (cdr args)) (cddr args) '())))
    (exit
     (cond
       [(not verb) (for-each (lambda (line) (format error-port "~a~%" line))
                             (distrobox-usage))
        2]
       [(member verb '("help" "-h" "--help")) (for-each (lambda (line)
                                                          (format port "~a~%"
                                                                  line))
                                                        (distrobox-usage))
        0]
       [(string=? verb "create")
        (let ((status (distrobox-ensure #:box box #:image image
                                        #:manifest manifest
                                        #:error-port error-port)))
          (when (zero? status)
            (format port "the ~a box is ready~%" box))
          status)]
       [(string=? verb "install")
        (distrobox-verb-install rest #:box box #:manifest manifest
                                #:error-port error-port)]
       [(string=? verb "i386")
        (distrobox-verb-i386 #:box box #:manifest manifest
                             #:error-port error-port)]
       [(string=? verb "put")
        (distrobox-verb-put rest #:box box #:manifest manifest
                            #:error-port error-port)]
       [(string=? verb "remove")
        (distrobox-verb-packages rest distrobox-remove-argv #:box box
                                 #:manifest manifest #:error-port error-port
                                 #:what "remove")]
       [(string=? verb "run")
        (distrobox-verb-run rest #:box box #:manifest manifest
                            #:error-port error-port)]
       [(string=? verb "shell")
        (distrobox-verb-shell #:box box #:manifest manifest
                              #:error-port error-port)]
       [(string=? verb "export")
        (distrobox-verb-export rest #:box box #:manifest manifest
                               #:error-port error-port)]
       [(string=? verb "list") (command-run '("distrobox" "list"))]
       [(string=? verb "rm")
        (if (zero? (command-run (distrobox-rm-argv #:box box)))
          0
          (distrobox-refuse error-port "could not delete the ~a box" box))]
       [(string=? verb "doctor")
        (distrobox-verb-doctor #:nvidia? nvidia? #:port port)]
       [else
         (for-each (lambda (line) (format error-port "~a~%" line))
                   (distrobox-usage))
         2]))))

;; ===========================================
;; Installing it
;; ===========================================

(define (distrobox-script)
  "Return @file{heks-deb}: the launcher of the program that drives the box.

The program is @code{distrobox-main}'s - one verb, the verbs as argument vectors,
the doctor's findings as lines - and this is the file a person runs.  The box, the
image, the manifest and the NVIDIA flag travel in the launcher expression, because
the program that runs on the machine cannot read this module's settings.

@example
(distrobox-script)
@end example"
  (machine-launcher (distrobox-script-filename) "heks-linux distrobox"
                    #:form (format #f
                                   "(distrobox-main (command-line) ~
#:box ~s #:image ~s #:manifest ~s #:nvidia? ~a)"
                                   (distrobox-container-name)
                                   (distrobox-image)
                                   (distrobox-manifest-path)
                                   (distrobox-nvidia?))))

(define (install-distrobox-config)
  "Write the .deb box manifest and the @file{heks-deb} program.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/distrobox-settings.scm} first, so the image,
the name, the packages and the NVIDIA flag can be changed per machine."
  (log-info s "Installing distrobox configuration")
  (load-local-overrides '(heks-linux distrobox) 'distrobox-settings)
  (install-config-file! #:name (distrobox-manifest-filename)
                        #:dir (distrobox-config-dir)
                        #:contents (distrobox-manifest))
  (install-config-file! #:name (distrobox-script-filename)
                        #:dir (distrobox-script-dir)
                        #:contents (distrobox-script)
                        #:perms 493)
  (log-success s "Installed distrobox configuration"))
