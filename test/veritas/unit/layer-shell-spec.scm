;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux layer-shell).
;;
;; The library is built by one shell script, and the script is the whole recipe:
;; the tag it fetches, the prefix it installs into, the packages it refuses
;; without, and the version check it ends on.  These cases read the rendered
;; script back and hold it to that, because a build recipe that is wrong is
;; discovered by `loka' failing to link, or by `balkr' crashing under wlroots -
;; not at a test.
;;
;; Purity: nothing here runs the rendered script.  There is no Debian build
;; machine behind this spec and the script installs into /usr/local, so every
;; assertion is about the text it would be, and about the argv the action would
;; produce.

;;; Code:

(define-module (veritas unit layer-shell-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux layer-shell)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (verb-branch script verb next)
  "Return the body of the @code{case} branch of @var{script} for @var{verb}.

@var{next} is the marker that ends it - the indented next verb - so that a
branch is read as the verbs are written, one arm of the @code{case} at a time."
  (let ((marker (string-append "\n    " verb ")\n")))
    (let ((start (string-contains script marker)))
      (if start
        (let ((body-start (+ start (string-length marker))))
          (substring script body-start
                     (or (string-contains script next body-start)
                       (string-length script))))
        ""))))

(define (occurrences text needle)
  "Return the indexes at which @var{needle} begins in @var{text}."
  (let loop ((index (string-contains text needle))
             (found '()))
    (if index
      (loop (string-contains text needle (1+ index)) (cons index found))
      (reverse found))))

(define (expansions-inside-quotes text name)
  "Return the number of times @code{$@var{name}} is expanded inside double quotes.

A configured value is data: the shell must be told where the word ends, which
is what the opening double quote does.  An expansion outside quotes is how a
prefix with a space in it becomes two arguments, and how a value that came from
a file becomes a command."
  (let ((needle (string-append "$" name)))
    (length (filter (lambda (index)
                      (and (> index 0)
                        (char=? #\" (string-ref text (1- index)))))
                    (occurrences text needle)))))

;; The values the renderer writes down and the shell then expands: a parameter
;; of the caller's, never the caller's own words spliced into a command.
(define %configured-values '("root" "src" "prefix" "url" "tag" "min_version"))

(define (source-cases)
  "Return the cases for the source the recipe fetches."
  (let ((script (layer-shell-build-script)))
    (list
     (assert-equal #:expect "v1.2.0"
       #:got (layer-shell-tag)
       #:name "The tag is pinned, and the pin is v1.2.0")
     (assert-true (contains? script "tag=\"v1.2.0\"")
       #:name "Which the script writes down as a value, not as a branch")
     (assert-true (contains? script (layer-shell-source-url))
       #:name "It fetches gtk4-layer-shell from the repository it names")
     (assert-true (contains? (layer-shell-source-url)
                             "github.com/wmww/gtk4-layer-shell")
       #:name "Which is upstream's own repository, not a mirror")
     (assert-true (contains? script "git clone")
       #:name "The fetch is a clone")
     (assert-true (contains? script "--branch \"$tag\"")
       #:name "Of the pinned tag, and the tag is a quoted expansion")
     (assert-true (contains? script "--depth 1")
       #:name "Shallow, because the history of one tag is not what a build needs")
     (assert-true (contains? script "rm -rf \"$root\"")
       #:name "It cleans the scratch tree first, so a second run is not a half-built one")
     (assert-true (contains? script "DO NOT EDIT")
       #:name "And says it is generated, so nobody patches the render instead"))))

(define (prefix-cases)
  "Return the cases for the prefix the library is installed into."
  (let ((script (layer-shell-build-script))
        (elsewhere (parameterize ((layer-shell-prefix "/opt/layer-shell"))
                     (layer-shell-build-script))))
    (list
     (assert-equal #:expect "/usr/local"
       #:got (layer-shell-prefix)
       #:name "The prefix is /usr/local, which is what wins over Debian's copy")
     (assert-true (contains? script "prefix=\"/usr/local\"")
       #:name "Which the script writes down")
     (assert-true (contains? script "--prefix=\"$prefix\"")
       #:name "And hands to meson as a quoted word")
     (assert-true (contains? script "--libdir=lib")
       #:name "A libdir under the prefix, so the .pc file is where the check looks")
     (assert-true (contains? script "sudo meson install")
       #:name "The install is the one step that escalates")
     (assert-true (contains? script "sudo ldconfig")
       #:name "And the loader is told, so the programs link at run time")
     (assert-true (contains? elsewhere "prefix=\"/opt/layer-shell\"")
       #:name "Another prefix in the parameter is another prefix in the script")
     (assert-true (not (contains? elsewhere "/usr/local"))
       #:name "And nothing of the default is left behind in it"))))

(define (verification-cases)
  "Return the cases for the check the script ends on."
  (let* ((script (layer-shell-build-script))
         (build (verb-branch script "build" "\n    check)"))
         (check (verb-branch script "check" "\n    *)"))
         (stricter (parameterize ((layer-shell-minimum-version "1.3"))
                     (layer-shell-build-script))))
    (list
     (assert-true (contains? script "pkg-config --modversion")
       #:name "The verification asks pkg-config for the installed version")
     (assert-true (contains? script "gtk4-layer-shell-0")
       #:name "Under the module name upstream's meson installs")
     (assert-equal #:expect "1.2"
       #:got (layer-shell-minimum-version)
       #:name "The minimum is 1.2, which is what loka's control file demands")
     (assert-true (contains? script "min_version=\"1.2\"")
       #:name "Written down as a value the shell compares against")
     (assert-true (contains? script "sort -V -C")
       #:name "Compared as versions, not as strings: 1.10 is newer than 1.2")
     (assert-true (contains? script "is older than")
       #:name "And a version short of the minimum is a failure, not a warning")
     (assert-true (string-suffix? "        verify\n        ;;" build)
       #:name "The build ends on the check, so a build that installed 1.0.4 fails")
     (assert-true (contains? check "verify")
       #:name "The check verb is the verification and nothing else")
     (assert-true (not (contains? check "meson"))
       #:name "It builds nothing")
     (assert-true (contains? stricter "min_version=\"1.3\"")
       #:name "A machine that demands more gets a script that demands more"))))

(define (guard-cases)
  "Return the cases for what the script refuses to run without."
  (let ((script (layer-shell-build-script)))
    (list
     (assert-true (contains? script "set -euo pipefail")
       #:name "It stops on the first failure, an unset variable or a broken pipe")
     (assert-true (contains? script "printf '==> %s\\n'")
       #:name "Every step announces itself, the way the Emacs build does")
     (assert-true (contains? script "[ \"$(id -u)\" -eq 0 ]")
       #:name "It asks who it is")
     (assert-true (contains? script "refusing to run as root")
       #:name "And refuses to run as root, because the build belongs to a person")
     (assert-true (contains? script "for tool in meson ninja pkg-config cc git")
       #:name "It checks for meson, ninja and pkg-config before it fetches anything")
     (assert-true (contains? script "command -v \"$tool\"")
       #:name "With command -v, which asks the PATH without starting anything")
     (assert-true (contains? script "apt-get install -y")
       #:name "And names the apt line that carries them")
     (assert-true (contains? script "ninja-build")
       #:name "Debian's word for ninja")
     (assert-true (contains? script "libgtk-4-dev")
       #:name "The toolkit gtk4-layer-shell is a layer of")
     (assert-true (contains? script "libwayland-dev")
       #:name "wayland-client, which its meson requires")
     (assert-true (contains? script "wayland-protocols")
       #:name "The protocol xml it generates from, which is a hard requirement")
     (assert-true (contains? script "build-essential")
       #:name "And the compiler meson looks for before any of it"))))

(define (quoting-cases)
  "Return the cases for how a configured value reaches the shell."
  (let ((script (layer-shell-build-script))
        (spaced (parameterize ((layer-shell-prefix "/opt/layer shell"))
                  (layer-shell-build-script))))
    (append
     (map (lambda (name)
            (let ((uses (length (occurrences script (string-append "$" name)))))
              (assert-equal #:expect uses
                #:got (expansions-inside-quotes script name)
                #:name (format #f "~a is expanded only inside double quotes" name))))
          %configured-values)
     (list
      (assert-true (contains? script "prefix=\"/usr/local\"")
        #:name "The prefix is written quoted")
      (assert-true (not (contains? script "--prefix=$prefix"))
        #:name "And never handed to meson bare")
      (assert-true (contains? spaced "prefix=\"/opt/layer shell\"")
        #:name "A prefix with a space in it stays one word")))))

(define (action-cases)
  "Return the cases for the action a task calls, none of which runs it here."
  (let ((home (or (getenv "HOME") "/tmp")))
    (list
     (assert-equal #:expect (format #f "~a/.local/bin/heks-layer-shell-build" home)
       #:got (layer-shell-script-path)
       #:name "The script is written into ~/.local/bin, where the session looks")
     (assert-equal #:expect "heks-layer-shell-build"
       #:got (layer-shell-script-filename)
       #:name "Under the name a task writes")
     (assert-true (string-suffix? (layer-shell-script-filename)
                                  (layer-shell-script-path))
       #:name "And the path ends in that name")
     (assert-true (equal? (list "bash" (layer-shell-script-path) "check")
                          (layer-shell-action-command "check"))
       #:name "The check action is the script run with check as its argument")
     (assert-true (equal? "build"
                          (car (last-pair (layer-shell-action-command "build"))))
       #:name "And the build action is the same script with build")
     (assert-true (contains? (layer-shell-build-script) "build|check")
       #:name "The two verbs are the usage line, and nothing else is offered")
     (assert-true (contains? (layer-shell-build-script) "action=\"${1:-build}\"")
       #:name "A bare invocation builds, which is the cold path"))))

(define (spec)
  (veritas-run
    (suite "gtk4-layer-shell from upstream"
      (test "The Recipe Fetches The Pinned Tag" (source-cases))
      (test "It Installs Into The Prefix The Tree Names" (prefix-cases))
      (test "It Ends By Checking The Version" (verification-cases))
      (test "The Guards Refuse Before Anything Is Built" (guard-cases))
      (test "No Configured Value Reaches The Shell Unquoted" (quoting-cases))
      (test "The Action Runs The Verb It Is Given" (action-cases))
      (test "The Script Is One The Shell Can Read" (parse-cases))
      (test "The Linker's Answer Is Asked First"
        ;; A machine that already built the library has 1.2 on its linker's path and
        ;; 1.0.4 in its package database: asking dpkg first rebuilds a library that
        ;; is already there, which is the state every machine reaches after running
        ;; this task once.  pkg-config is the build's own question, so it is asked
        ;; first and the package manager only answers when there is no `.pc'.
        (let ((script (layer-shell-build-script)))
          (assert-true
            (< (string-contains script "pkg-config --modversion gtk4-layer-shell-0")
               (string-contains script "current=$(installed_version"))
            #:name "pkg-config is asked before the package manager")))
      (test "The Pipeline Builds What This Module Pins" (pipeline-cases)))))

(define (parse-cases)
  ;; `sh -n` reads the script and runs none of it: this is the one check that can
  ;; be made of a recipe whose whole job is to build something into /usr/local,
  ;; on a machine that must never do that as a side effect of a test.
  (let ((path "/tmp/heks-layer-shell-parse-check"))
    (call-with-output-file path
                           (lambda (port) (display (layer-shell-build-script) port)))
    (assert-equal #:expect 0
      #:got (status:exit-val (system* "sh" "-n" path))
      #:name "The rendered build script parses")))

(define (file-text path)
  "Return everything @var{path} holds, as a string."
  (let ((port (open-input-file path)))
    (let loop ((lines '()) (line (read-line port)))
      (if (eof-object? line)
        (begin (close-port port) (string-concatenate-reverse lines))
        (loop (cons (string-append line "\n") lines) (read-line port))))))

(define (pipeline-cases)
  ;; The workflow is a shell job in a Debian container, where this module cannot
  ;; be loaded, so it writes the recipe out a second time.  Two copies of a pin
  ;; drift: the tag gets bumped here, the job keeps building the old one, and the
  ;; gate goes on passing for a library nobody ships.  The suite reads the
  ;; workflow and says so.
  (let ((workflow (file-text ".github/workflows/debian.yml")))
    (assert-true (contains? workflow (layer-shell-tag))
      #:name "The Debian job builds the tag this module pins")
    (assert-true (contains? workflow (layer-shell-minimum-version))
      #:name "And checks the same floor")
    (assert-true (contains? workflow "gtk4-layer-shell-0")
      #:name "And asks pkg-config for the module this script asks for")))

;;; layer-shell-spec.scm ends here
