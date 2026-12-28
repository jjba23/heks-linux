;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux vendor), the one record a pinned vendor release
;; is declared with: the URL a machine takes, the binary it runs, and whether
;; there is anything left to do.
;;
;; The release a case installs is built here rather than downloaded: a tarball
;; holding one shell script that answers @code{--version} the way the terminal
;; client does, and a @code{file://} URL @command{curl} copies without a
;; network.  The break these cases catch is the one a copy per tool cannot: a
;; machine already at the pinned version must not fetch anything, and a fetch
;; that lands must land the binary the record names in the directory it names.

;;; Code:

(define-module (veritas unit vendor-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux vendor)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define scratch-counter 0)

(define* (scratch-directory #:optional (name "vendor"))
  "Return a fresh directory no other case renders into.

The counter is not decoration: the suites run as concurrent tasks, and two
cases that asked for the same directory would install one release over the
other."
  (set! scratch-counter (+ scratch-counter 1))
  (let ((root (format #f "/tmp/heks-vendor-spec-~a/~a-~a"
                      (getpid) name scratch-counter)))
    (ensure-directory-tree! root)
    root))

(define (write-executable path contents)
  "Write @var{contents} to @var{path}, executable."
  (call-with-output-file path (lambda (port) (display contents port)))
  (chmod path #o755))

(define (file-mode path)
  "Return the permission bits of @var{path}, without the file's type."
  (logand (stat:mode (stat path)) #o7777))

(define (read-file path)
  "Return the text of @var{path}."
  (call-with-input-file path get-string-all))

(define (contains? text fragment)
  "Return @code{#t} when @var{fragment} is in @var{text}."
  (and (string-contains text fragment) #t))

(define (digest-of path)
  "Return the SHA-256 @var{path} has, as @command{sha256sum} prints it.

Computed here rather than through the module's own reader, so a case that
installs a matching digest is not the module agreeing with itself."
  (let* ((port (open-pipe* OPEN_READ "sha256sum" "--" path))
         (line (get-line port)))
    (close-pipe port)
    (car (string-tokenize line))))

;; --- The release every case declares -------------------------------------

(define* (release #:key (url #f) (digest #f) (archive? #t) current?)
  "Return a vendor release of the tool the cases install.

@var{url} overrides the archive a fresh machine fetches, so a case can point the
installer at one that is not there; @var{digest} is the one the record carries,
and a case that hands it a wrong one asks whether the archive was checked.
@var{archive?} says whether the artefact has to be unpacked, which is the one
thing an AppImage changes.  @var{current?}, when given, is the record's own
answer to \"is it installed\", which is how an artefact that answers no version
question - Tela's checkout, or an Electron AppImage - is declared."
  (let* ((directory (scratch-directory "release"))
         (bin (format #f "~a/bin" directory)))
    (vendor-release 'spec-tool
                    #:version "1.2.3"
                    #:urls (list (cons "x86_64"
                                       (or url
                                         "https://example.org/spec-tool-linux-amd64.tar.gz"))
                                 (cons "aarch64"
                                       "https://example.org/spec-tool-linux-arm64.tar.gz"))
                    #:binary "spec-tool"
                    #:dir bin
                    #:digest digest
                    #:archive? archive?
                    #:current? current?)))

(define (pinned-archive-file directory)
  "Return the path of an archive holding a @command{spec-tool} at the pinned version.

The tarball is built with @command{tar}, because unpacking one is the step the
installer has to get right; a case that faked the unpack would not be asking
that question.  It is not compressed: the suite runs in a container that carries
@command{tar} and no compressor, and the installer reads either."
  (let* ((payload (format #f "~a/payload" directory))
         (archive (format #f "~a/spec-tool-linux-amd64.tar" directory)))
    (ensure-directory-tree! payload)
    (write-executable (format #f "~a/spec-tool" payload)
                      "#!/bin/sh
echo 'spec-tool 1.2.3'
")
    (unless (zero? (system* "tar" "-cf" archive "-C" payload "spec-tool"))
      (error "could not build the release archive" archive))
    archive))

(define vendor-suite
  (suite "Vendor Release Suite"

    (test "The Url Follows The Architecture, And Its Aliases"
      ;; What the release publishes is per architecture, and `uname -m' is not
      ;; the only spelling a machine answers to: a build system says amd64 where
      ;; the kernel says x86_64, and both are the same archive.
      (assert-equal #:expect
        "https://example.org/spec-tool-linux-amd64.tar.gz"
        #:got (vendor-release-url (release) "x86_64")
        #:name "An x86_64 machine takes the amd64 archive")
      (assert-equal #:expect
        "https://example.org/spec-tool-linux-amd64.tar.gz"
        #:got (vendor-release-url (release) "amd64")
        #:name "amd64 is the same machine")
      (assert-equal #:expect
        "https://example.org/spec-tool-linux-arm64.tar.gz"
        #:got (vendor-release-url (release) "aarch64")
        #:name "An aarch64 machine takes the arm64 archive")
      (assert-equal #:expect
        "https://example.org/spec-tool-linux-arm64.tar.gz"
        #:got (vendor-release-url (release) "arm64")
        #:name "arm64 is the same machine"))

    (test "An Architecture Nobody Listed Raises"
      ;; A silent #f would reach curl as an argument and be reported as a
      ;; network problem, on the one machine the release does not run on.
      (assert-error
        (lambda () (vendor-release-url (release) "riscv64"))
        #:name "A machine the vendor does not build for is an error, not a download"))

    (test "The Binary Is Where The Record Says It Lands"
      (let ((tool (vendor-release 'spec-tool
                                  #:version "1.2.3"
                                  #:urls '(("x86_64" . "https://example.org/x.tar.gz"))
                                  #:binary "spec-tool"
                                  #:dir "/home/me/.local/bin"
                                  #:filename "spec-cli")))
        (assert-equal #:expect "/home/me/.local/bin/spec-cli"
          #:got (vendor-release-binary-path tool)
          #:name "The path is the directory and the name the record gives it")
        (assert-equal #:expect "/home/me/.local/bin/spec-tool"
          #:got (vendor-release-binary-path
                 (vendor-release 'spec-tool
                                 #:version "1.2.3"
                                 #:urls '(("x86_64" . "https://example.org/x.tar.gz"))
                                 #:binary "spec-tool"
                                 #:dir "/home/me/.local/bin"))
          #:name "A record with no filename of its own takes the binary's name")))

    (test "A Machine With No Client Downloads One"
      (let* ((directory (scratch-directory "fresh"))
             (archive (pinned-archive-file directory))
             (tool (release #:url (format #f "file://~a" archive))))
        (assert-equal #:expect #f
          #:got (vendor-release-current? tool)
          #:name "Nothing is installed, so there is nothing to skip")
        (install-vendor-release tool)
        (assert-equal #:expect '(#t #t)
          #:got (list (file-exists? (vendor-release-binary-path tool))
                      (vendor-release-current? tool))
          #:name "The binary is placed and reports the pinned version")
        (assert-equal #:expect 493
          #:got (file-mode (vendor-release-binary-path tool))
          #:name "It is executable, which is what a program in ~/.local/bin is")
        (assert-true
          (contains? (read-file (vendor-release-binary-path tool))
                     "spec-tool 1.2.3")
          #:name "The file that landed is the one in the archive")))

    (test "A Record With No Directory Of Its Own Still Lands Under The Home"
      ;; The default was the literal string "~/.local/bin", and nothing here
      ;; expands a tilde: a record that named no directory wrote a folder called
      ;; `~' into whatever directory the task ran from.
      (let ((tool (vendor-release 'spec-tool
                                  #:version "1.2.3"
                                  #:urls '(("x86_64" . "https://example.org/x.tar.gz"))
                                  #:binary "spec-tool")))
        (assert-true (string-prefix? "/" (vendor-release-binary-path tool))
          #:name "The default directory is an absolute one")
        (assert-true (not (string-contains (vendor-release-binary-path tool) "~"))
          #:name "And no path it writes is a directory called ~")))

    (test "A Longer Version Is Not The Pinned One"
      ;; 1.2.3 is a prefix of 1.2.30: a substring test takes the newer program
      ;; for the pin and skips the release the record asked for.
      (let* ((directory (scratch-directory "longer"))
             (tool (release #:url
                            (format #f "file://~a/not-there.tar.gz" directory)))
             (binary (vendor-release-binary-path tool)))
        (ensure-directory-tree! (dirname binary))
        (write-executable binary "#!/bin/sh
echo 'spec-tool 1.2.30'
")
        (assert-equal #:expect #f
          #:got (vendor-release-current? tool)
          #:name "A program reporting 1.2.30 does not answer for the pin 1.2.3")))

    (test "Two Installs Do Not Share A Scratch Directory"
      ;; The archive is written to the directory before its digest is checked,
      ;; and a fixed name under /tmp is a name another process can plant.
      (let ((first (vendor-work-dir 'spec-tool))
            (second (vendor-work-dir 'spec-tool)))
        (assert-true (not (string=? first second))
          #:name "Each install gets a directory of its own")
        (assert-true (and (file-exists? first) (file-exists? second))
          #:name "And it is the caller's, because it was made and not found")
        (assert-equal #:expect #o700
          #:got (stat:perms (stat first))
          #:name "Only its owner can read what lands there")))

    (test "A Machine Already At The Pinned Version Fetches Nothing"
      ;; The archive this record names does not exist: a downloader that ran
      ;; would fail instead of answering, so the case fails if the skip does.
      (let* ((directory (scratch-directory "current"))
             (tool (release #:url
                            (format #f "file://~a/not-there.tar.gz" directory)))
             (binary (vendor-release-binary-path tool)))
        (ensure-directory-tree! (dirname binary))
        (write-executable binary "#!/bin/sh
echo 'spec-tool 1.2.3'
")
        (install-vendor-release tool)
        (assert-equal #:expect #t
          #:got (vendor-release-current? tool)
          #:name "The installed client still answers with the pin")
        (assert-true
          (contains? (read-file binary) "spec-tool 1.2.3")
          #:name "And the file was not replaced by the fetch that did not happen")))

    (test "An Artefact That Answers No Version Asks Its Own Question"
      ;; Tela is the case: a source checkout has no --version to report, so the
      ;; record carries the question - the tag it stamped beside the checkout -
      ;; and the installer asks that instead of the binary.
      (let* ((directory (scratch-directory "thunk"))
             (asked 0)
             (tool (release #:url (format #f "file://~a/not-there.tar.gz" directory)
                            #:current? (lambda ()
                                         (set! asked (1+ asked))
                                         #t))))
        (assert-equal #:expect (vendor-release-binary-path tool)
          #:got (install-vendor-release tool)
          #:name "The install answers with the path the record names")
        (assert-equal #:expect 1
          #:got asked
          #:name "And the question it asked is the artefact's own")))

    (test "An Artefact That Is The Program Lands Without Unpacking"
      ;; An AppImage is one file that is already the program: untarring it is
      ;; the step that would fail, and placing it is the whole install.  Unsloth
      ;; Desktop is the release this case exists for.
      (let* ((directory (scratch-directory "artefact"))
             (artefact (format #f "~a/spec-tool-linux.AppImage" directory))
             (tool (release #:url (format #f "file://~a" artefact)
                            #:archive? #f
                            #:current? (lambda () #f))))
        (write-executable artefact "#!/bin/sh\necho 'spec-tool 1.2.3'\n")
        (install-vendor-release tool)
        (assert-equal #:expect '(#t 493)
          #:got (list (file-exists? (vendor-release-binary-path tool))
                      (file-mode (vendor-release-binary-path tool)))
          #:name "The artefact itself is placed, and executable")
        (assert-true
          (contains? (read-file (vendor-release-binary-path tool))
                     "spec-tool 1.2.3")
          #:name "And it is the file the vendor published, not one it held")))

    (test "A Zip Is Unpacked With The Unpacker That Reads It"
      ;; The ECA server is published as a zip, which tar does not read: the
      ;; unpacker is chosen by the artefact the URL names rather than assumed
      ;; from the bytes, because a vendor is free to change one without the
      ;; other.
      ;; The archive is built with -j, which stores the member under its own
      ;; name, rather than by changing directory: the suites run as concurrent
      ;; tasks, and a directory is one value the whole process shares.
      (let* ((directory (scratch-directory "zip"))
             (payload (format #f "~a/payload" directory))
             (archive (format #f "~a/spec-tool-linux.zip" directory))
             (binary (format #f "~a/spec-tool" payload))
             (tool (release #:url (format #f "file://~a" archive)
                            #:current? (lambda () #f))))
        (ensure-directory-tree! payload)
        (write-executable binary "#!/bin/sh\necho 'spec-tool 1.2.3'\n")
        (unless (zero? (system* "zip" "-q" "-j" archive binary))
          (error "could not build the release zip" archive))
        (install-vendor-release tool)
        (assert-true (file-exists? (vendor-release-binary-path tool))
          #:name "The program inside the zip lands where the record says")))

    (test "A Digest The Archive Does Not Match Is Refused"
      ;; The field exists so the first release that publishes a digest is
      ;; checked rather than trusted; an archive replaced in transit must not
      ;; land in ~/.local/bin.  What the refusal *says* is asserted, not just
      ;; that something was raised: a check that cannot read the digest at all
      ;; also raises, and would pass an assertion that only asked for an error.
      (let* ((directory (scratch-directory "digest"))
             (archive (pinned-archive-file directory))
             (tool (release #:url (format #f "file://~a" archive)
                            #:digest (make-string 64 #\0)))
             (refusal (catch #t
                             (lambda () (install-vendor-release tool) #f)
                             (lambda (key . args)
                               (call-with-output-string
                                 (lambda (port) (format port "~s" (cons key args))))))))
        (assert-true (and refusal (contains? refusal "digest does not match"))
          #:name "A recorded digest that does not match the archive stops the install")
        (assert-equal #:expect #f
          #:got (file-exists? (vendor-release-binary-path tool))
          #:name "And nothing is placed on the way to refusing")))

    (test "A Digest The Archive Matches Is Accepted"
      ;; The other half of the check: a record that names the digest its
      ;; artefact has installs, so the guard cannot become a wall.
      (let* ((directory (scratch-directory "digest-matches"))
             (archive (pinned-archive-file directory))
             (tool (release #:url (format #f "file://~a" archive)
                            #:digest (digest-of archive))))
        (install-vendor-release tool)
        (assert-true (file-exists? (vendor-release-binary-path tool))
          #:name "An archive whose digest the record names is installed")))

    (test "A Tree Release Is Placed Whole Beside Its Libraries"
      ;; llama.cpp publishes a directory, and the binary finds its libraries
      ;; through $ORIGIN: a record that placed only the program would land one
      ;; that cannot start.  A tree record unpacks the archive into its
      ;; destination and answers the binary inside it.
      (let* ((directory (scratch-directory "tree"))
             (payload (format #f "~a/payload" directory))
             (archive (format #f "~a/tree.tar" directory))
             (target (format #f "~a/tree-dest" directory))
             (tool (vendor-release 'spec-tree
                                   #:version "1.2.3"
                                   #:urls (list (cons "x86_64"
                                                      (format #f "file://~a" archive)))
                                   #:binary "spec-1.2.3/spec-tool"
                                   #:filename "spec-1.2.3/spec-tool"
                                   #:dir target
                                   #:tree? #t)))
        (ensure-directory-tree! (format #f "~a/spec-1.2.3" payload))
        (write-executable (format #f "~a/spec-1.2.3/spec-tool" payload)
                          "#!/bin/sh\necho 'spec-tool 1.2.3'\n")
        (call-with-output-file (format #f "~a/spec-1.2.3/libspec.so" payload)
                               (lambda (port) (display "library" port)))
        (unless (zero? (system* "tar" "-cf" archive "-C" payload "spec-1.2.3"))
          (error "could not build the tree archive" archive))
        (install-vendor-release tool)
        (assert-equal #:expect (list #t #t)
          #:got (list (file-exists? (vendor-release-binary-path tool))
                      (file-exists? (format #f "~a/spec-1.2.3/libspec.so" target)))
          #:name "The program and the library beside it both land where the record says")))))

(define (spec)
  (veritas-run vendor-suite))
