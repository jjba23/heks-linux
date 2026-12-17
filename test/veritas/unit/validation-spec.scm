;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux validation).
;;
;; The contract is small and worth pinning: a file has a validator when the
;; program that reads it can check it, the validator is chosen by name and not by
;; guessing, and a machine without that program skips the check instead of
;; failing the render.  Refusing to write a config its own parser rejects is the
;; cheap half of a desktop whose failure mode is a black screen.

;;; Code:

(define-module (veritas unit validation-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux validation)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (validator-suite)
  (suite "Choosing a validator"
    #:concurrent? #f
    (test "A KDL File Is Niri's To Check"
      (assert-equal #:expect '(program "niri" "validate" "--config")
        #:got (validator-for "config.kdl" "/tmp")
        #:name "KDL is validated by niri"))
    (test "Each Program Checks Its Own Settings File"
      (assert-equal #:expect '(program "auga-lens" "--print-config" "--config")
        #:got (validator-for "settings.scm" "/tmp/auga-lens")
        #:name "AugaLens prints the settings it resolved, without a display")
      (assert-equal #:expect '(program "balkr" "--print-config" "--config")
        #:got (validator-for "settings.scm" "/tmp/balkr")
        #:name "Bálkr validates its own bar settings")
      (assert-equal #:expect '(program "gagn" "--print-cards" "--config")
        #:got (validator-for "settings.scm" "/tmp/gagn")
        #:name "gagn prints its cards without a display")
      (assert-equal #:expect '(program "gna" "--print-config" "--config")
        #:got (validator-for "settings.scm" "/tmp/gna")
        #:name "Gná prints its settings without a bus")
      (assert-equal #:expect '(program "hittir" "--print-style" "--config")
        #:got (validator-for "settings.scm" "/tmp/hittir")
        #:name "hittir prints its card's style")
      (assert-equal #:expect '(program "kveld" "--print-config" "--config")
        #:got (validator-for "settings.scm" "/tmp/kveld")
        #:name "kveld prints the filter it resolved")
      (assert-equal #:expect '(program "loka" "--print-settings" "--config")
        #:got (validator-for "settings.scm" "/tmp/loka")
        #:name "loka prints the lock it would draw")
      (assert-equal #:expect '(program "skyla" "--print-config" "--config")
        #:got (validator-for "settings.scm" "/tmp/skyla")
        #:name "Skýla prints the wallpaper settings"))
    (test "Another Settings File Is Nobody's"
      (assert-equal #:expect '(scheme)
        #:got (validator-for "settings.scm" "/tmp/gtk")
        #:name "The directory is part of the question"))
    (test "A Maven File Is XML"
      (assert-equal #:expect '(program "xmllint" "--noout")
        #:got (validator-for "pom.xml" "/tmp")
        #:name "A pom is checked as XML"))
    (test "A JSON File Is JSON"
      (assert-equal #:expect '(json)
        #:got (validator-for "settings.json" "/tmp")
        #:name "JSON is checked by a JSON parser"))
    (test "A Desktop Entry Is desktop-file-validate's To Check"
      (assert-equal #:expect '(program "desktop-file-validate")
        #:got (validator-for "unsloth-desktop.desktop" "/tmp")
        #:name "A desktop entry is checked by the program that reads one"))
    (test "A Session Entry Is Not desktop-file-validate's To Judge"
      ;; The Desktop Entry spec gives a session file DesktopNames, and
      ;; desktop-file-validate 0.29 does not know the key: pointed at one it
      ;; refuses the file for the very key the session announces itself with,
      ;; so a launcher is checked and a session entry is not.
      (assert-equal #:expect #f
        #:got (validator-for "heks-niri.desktop" "/usr/share/wayland-sessions")
        #:name "A session entry has no desktop-file-validate to check it")
      (assert-equal #:expect '(program "desktop-file-validate")
        #:got (validator-for "unsloth-desktop.desktop"
                             "/home/joe/.local/share/applications")
        #:name "A launcher is still checked"))
    (test "An Unknown File Has No Validator"
      (assert-equal #:expect #f
        #:got (validator-for "notes.txt" "/tmp")
        #:name "No validator is invented"))))

(define (with-validator thunk)
  "Call @var{thunk} with a stub @command{niri} in front of @env{PATH}.

The stub refuses the file the way the real one does: a message on its standard
error, naming the line, and a non-zero exit.  A validator is asked for its
message and nothing else, so that message is what the stub is for."
  (let* ((directory (format #f "/tmp/heks-validation-spec-~a" (getpid)))
         (stub (format #f "~a/niri" directory))
         (path (or (getenv "PATH") "")))
    (unless (file-exists? directory)
      (mkdir directory))
    (unless (file-exists? stub)
      (call-with-output-file stub
                             (lambda (port)
                               (display "#!/bin/sh\n" port)
                               (display "echo 'config.kdl:3: unexpected token' >&2\n"
                                        port)
                               (display "exit 1\n" port)))
      (chmod stub #o755))
    (with-environment (list (cons "PATH" (string-append directory ":" path)))
      thunk)))

(define (with-desktop-validator thunk)
  "Call @var{thunk} with a stub @command{desktop-file-validate} on @env{PATH}.

The stub answers the way the real one does: an entry with no
@code{[Desktop Entry]} group is refused with a message naming the group, and
one that carries it is accepted.  The program is not in the manifest - it lives
with the desktop it checks - so what the case plays is the call and the answer,
not the program's own reading."
  (let* ((directory (format #f "/tmp/heks-validation-desktop-~a" (getpid)))
         (stub (format #f "~a/desktop-file-validate" directory))
         (path (or (getenv "PATH") "")))
    (unless (file-exists? directory)
      (mkdir directory))
    (unless (file-exists? stub)
      (call-with-output-file stub
                             (lambda (port)
                               (display (string-append
                                         "#!/bin/sh\n"
                                         "for entry in \"$@\"; do :; done\n"
                                         "if grep -q '^\\[Desktop Entry\\]' \"$entry\"; then\n"
                                         "    exit 0\n"
                                         "fi\n"
                                         "echo \"$entry: error: file contains no group\" >&2\n"
                                         "exit 1\n")
                                        port)))
      (chmod stub #o755))
    (with-environment (list (cons "PATH" (string-append directory ":" path)))
      thunk)))

(define (contents-suite)
  (suite "Checking contents"
    #:concurrent? #f
    (test "The Validator's Own Message Is The Reason"
      ;; A reason that says only "rejected by niri" sends the reader back to the
      ;; file they were already looking at.  What the program printed names the
      ;; line, and it is the whole reason the check runs a subprocess at all.
      (with-validator
        (lambda ()
          (assert-equal #:expect "config.kdl:3: unexpected token"
            #:got (validate-config-contents "config.kdl" "/tmp" "(this is not kdl)\n")
            #:name "The message the validator wrote is the reason"))))
    (test "A Guile File That Does Not Read Is Refused"
      (assert-true (string? (validate-config-contents "broken.scm" "/tmp" "(define x"))
        #:name "An unbalanced form is a reason"))
    (test "A Guile File That Reads Is Accepted"
      (assert-equal #:expect #f
        #:got (validate-config-contents "fine.scm" "/tmp" "(define x 1)\n")
        #:name "A well-formed form passes"))
    (test "A File With No Validator Is Accepted"
      (assert-equal #:expect #f
        #:got (validate-config-contents "notes.txt" "/tmp" "anything at all\n")
        #:name "Nothing is checked when nothing can check it"))
    (test "JSON That Does Not Parse Is Refused"
      (assert-true (string? (validate-config-contents "bad.json" "/tmp" "{"))
        #:name "An unclosed object is a reason"))
    (test "A Desktop Entry Is Checked As One Before It Is Written"
      (with-desktop-validator
        (lambda ()
          (assert-equal #:expect #f
            #:got (validate-config-contents
                   "unsloth-desktop.desktop" "/tmp"
                   "[Desktop Entry]\nType=Application\nName=Unsloth\nExec=unsloth\n")
            #:name "An entry the program reads is accepted")
          (let ((reason (validate-config-contents "unsloth-desktop.desktop" "/tmp"
                                                  "Name=Unsloth\n")))
            (assert-true (and (string? reason)
                           (not (eq? #f (string-contains
                                         reason "file contains no group"))))
              #:name "And one it refuses is refused, with the message it wrote")))))))

(define (path-suite)
  (suite "Programs on the path"
    #:concurrent? #f
    (test "Guile Is On The Path"
      (assert-true (program-on-path? "guile")
        #:name "The test runner's own program is found"))
    (test "A Missing Program Is Not"
      (assert-true (not (program-on-path? "heks-no-such-program"))
        #:name "A program that is not installed is reported absent"))))

(define (spec)
  ;; Sequential: `path-suite' sets @env{PATH} for the process, which is not
  ;; fiber-local, and a validator case beside it reads it.
  (veritas-run #:concurrent? #f
    (validator-suite)
    (contents-suite)
    (path-suite)))
