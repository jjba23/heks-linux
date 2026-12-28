;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A vendor release: one record, one installer, for the programs this tree
;; takes from a vendor's own archive instead of from a distribution.
;;
;; Two things in the tree are installed that way and neither is packaged: the
;; terminal client in @code{eca.scm} and the Tela icon set in @code{icons.scm}.
;; Each grew its own copy of the same five steps - pin a version, name the
;; artefact the machine's architecture takes, fetch it, place what is inside,
;; and skip all of that when the machine already has it.  The copies would
;; disagree the first time one of them learned to verify a digest, so the steps
;; live here and a tool is a declaration:
;;
;; @example
;; (vendor-release 'eca-cli
;;                 #:version \"0.1.109\"
;;                 #:urls '((\"x86_64\" . \"https://example.org/eca-cli-linux-amd64.tar.gz\"))
;;                 #:binary \"eca-cli\"
;;                 #:dir \"~/.local/bin\")
;; @end example
;;
;; @heading Deciding when to install
;;
;; A release is current when the question the record carries answers yes.  Most
;; releases answer by asking the installed program for its version, which is why
;; that is the default: a client installed another way - a package, a colleague's
;; tarball - counts as installed, and a file somebody deleted installs again.
;; An artefact that answers no version question passes @code{#:current?} instead:
;; Tela stamps the tag it rendered beside its checkout, and that stamp is its
;; answer.
;;
;; @heading The alternatives that lost
;;
;; A copy per tool: what exists today in @code{eca.scm} and @code{icons.scm}.
;; It reads well in one file and means a digest, a retry or a proxy setting has
;; to be written twice, and the second copy is the one that is forgotten.
;;
;; A package declaration in @code{packages/nix.scm}: it would put the download
;; on the machine that builds the profile rather than on the machine that runs
;; it, and neither vendor publishes a Nix derivation this tree controls.

;;; Code:

(define-module (heks-linux vendor)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (vendor-release
            vendor-release?
            vendor-release-name
            vendor-release-version
            vendor-release-urls
            vendor-release-binary
            vendor-release-dir
            vendor-release-filename
            vendor-release-digest
            vendor-release-archive?
            vendor-release-tree?
            vendor-machine
            vendor-architecture
            vendor-release-url
            vendor-release-binary-path
            vendor-release-current?
            vendor-work-dir
            install-vendor-release))

(define s
  (scriba-auto-logger))

;; --- Declaring a release ---

(define-record-type <vendor-release>
  (%vendor-release name version urls binary dir filename digest archive?
                   tree? current-check)
  vendor-release?
  (name vendor-release-name)
  (version vendor-release-version)
  (urls vendor-release-urls)
  (binary vendor-release-binary)
  (dir vendor-release-dir)
  (filename vendor-release-filename)
  (digest vendor-release-digest)
  ;; Whether what the vendor publishes holds the program (a tarball, unpacked
  ;; into a scratch directory) or is the program (an AppImage, copied whole).
  (archive? vendor-release-archive?)
  ;; Whether the archive is a tree of programs and libraries, unpacked whole
  ;; where it lives, instead of one program copied out of it.  A binary that
  ;; finds its libraries through $ORIGIN needs the tree beside it.
  (tree? vendor-release-tree?)
  (current-check %vendor-release-current-check))

(define (url-entry? entry)
  "Return @code{#t} when @var{entry} is an architecture and the URL it takes."
  (and (pair? entry)
    (string? (car entry))
    (string? (cdr entry))))

(define* (vendor-release name
                         #:key version urls binary
                         (dir "~/.local/bin") (filename binary)
                         (digest #f) (archive? #t) (tree? #f) (current? #f))
  "Declare one program installed from a vendor's own archive.

@var{name} is a symbol naming the program, and the only thing a log line and an
error message need to say which release they are about.  @var{version} is the
pin.  @var{urls} maps an architecture, as @command{uname -m} spells it, to the
artefact the vendor publishes for it.  @var{binary} is the program's name inside
the archive, @var{dir} where it lands and @var{filename} what it is called there.
@var{digest} is the SHA-256 the archive must have, or @code{#f} when the vendor
publishes none.  @var{archive?} says whether the artefact has to be unpacked to
find @var{binary}: a tarball does, an AppImage does not - it is the program, so
it is placed as it was downloaded.

@var{tree?} says the archive is a tree of programs and libraries rather than a
package holding one program: it is unpacked whole into @var{dir} and
@var{binary} - which may be a path inside that tree - is the file that has to
exist afterwards.  That is what a release like llama.cpp's needs, where the
binary finds its libraries through @code{$ORIGIN}.

@var{current?} is the question the installer asks before it downloads anything,
and it is a thunk because the answer depends on the artefact: a binary asked for
its version - which is what a release with no @var{current?} gets - or a stamp
written beside a checkout.  A release is built when it is needed rather than when
the module loads, so a pin a machine overrides is the pin that installs.

A malformed declaration raises here rather than at install time, when the machine
is halfway through a download.

@example
(vendor-release 'eca-cli
                #:version \"0.1.109\"
                #:urls '((\"x86_64\" . \"https://example.org/eca-cli-linux-amd64.tar.gz\"))
                #:binary \"eca-cli\")
@result{} #<vendor-release>
@end example"
  (unless (and (string? version) (not (string-null? version)))
    (error "vendor-release: no pinned version:" name))
  (unless (and (list? urls) (not (null? urls)) (every url-entry? urls))
    (error "vendor-release: no per-architecture URL:" name))
  (unless (and (string? binary) (string? dir) (string? filename))
    (error "vendor-release: a release needs a binary and a place for it:" name))
  (%vendor-release name version urls binary dir filename digest archive?
                   tree? current?))

;; --- Which machine, and which artefact ---

;; This machine's architecture, as `uname -m' spells it.  A parameter rather than
;; a call at use time: a spec asks for the release another architecture would
;; get, and a render for another machine is a render *of* that machine.
(define vendor-machine
  (make-parameter (vector-ref (uname) 4)))

(define (vendor-architecture machine)
  "Return the architecture @var{machine} names, as the one word a record keys it.

The vendors spell the two architectures this desktop runs on both ways -
@code{x86_64} and @code{amd64}, @code{aarch64} and @code{arm64} - so a record
keys them one way and a machine is read either way.  A machine neither word names
travels as its own name, which is what makes the error below say the truth.

@example
(vendor-architecture \"amd64\")
@result{} \"x86_64\"
@end example"
  (cond
    [(member machine '("x86_64" "amd64")) "x86_64"]
    [(member machine '("aarch64" "arm64")) "aarch64"]
    [else machine]))

(define* (vendor-release-url release #:optional (machine (vendor-machine)))
  "Return the artefact @var{release} publishes for @var{machine}.

@var{machine} defaults to this machine's architecture.  An architecture the
release does not list raises instead of answering @code{#f}: a missing URL
reaches @command{curl} as one more argument and is reported as a network
problem, on the one machine the release does not run on.

@example
(vendor-release-url release \"aarch64\")
@end example"
  (let* ((architecture (vendor-architecture machine))
         (urls (vendor-release-urls release))
         (url (assoc-ref urls architecture)))
    (or url
      (error "vendor-release-url: no artefact for" machine
             "- the release names" (map car urls)))))

(define (home-path path)
  "Return @var{path} with a leading @file{~/} replaced by the home directory.

Nothing in this module runs a shell, so a tilde reaches @command{install} as a
directory called @code{~} in whatever directory the task was run from."
  (if (string-prefix? "~/" path)
    (format #f "~a/~a" (or (getenv "HOME") "/tmp") (substring path 2))
    path))

(define (vendor-release-binary-path release)
  "Return the path of the program @var{release} installs.

@example
(vendor-release-binary-path release)
@result{} \"~/.local/bin/eca-cli\"
@end example"
  (format #f "~a/~a" (home-path (vendor-release-dir release))
          (vendor-release-filename release)))

;; --- Asking what is on disk ---

(define (program-output args)
  "Return what running @var{args} writes to standard output, or @code{#f}.

The list is an argument vector and never a shell line: a path here comes from a
parameter, and a shell would re-parse the very value this avoids quoting.  A
program that cannot be run answers @code{#f} rather than raising, because the
caller is asking a question the answer to which is no."
  (catch #t
         (lambda ()
           (let ((port (apply open-pipe* OPEN_READ args)))
             (let ((output (get-string-all port)))
               (close-pipe port)
               output)))
         (lambda (key . args) #f)))

(define (version-char? char)
  "Return @code{#t} when @var{char} is part of a version number."
  (or (char-numeric? char) (char=? char #\.)))

(define (reports-which? output version)
  "Return @code{#t} when @var{output} reports @var{version} as a whole version.

A pin is a prefix of a longer number often enough - @code{1.2.3} of
@code{1.2.30} - and a substring test would take the newer program for the pin
and skip the release the record asked for."
  (let ((width (string-length version)))
    (let loop ((start 0))
      (let ((at (string-contains output version start)))
        (cond
          [(not at) #f]
          [else
            (let* ((end (+ at width))
                   (after (and (< end (string-length output))
                            (string-ref output end)))
                   (before (and (> at 0) (string-ref output (- at 1)))))
              (if (and (or (not after) (not (version-char? after)))
                    (or (not before) (not (version-char? before))))
                #t
                (loop (+ at 1))))])))))

(define (reports-version? binary version)
  "Return @code{#t} when @var{binary} reports @var{version} on @command{--version}."
  (and (file-exists? binary)
    (let ((reported (program-output (list binary "--version"))))
      (and reported (reports-which? reported version)))))

(define (vendor-release-current? release)
  "Return @code{#t} when this machine already has the pinned release.

The record answers with its own thunk when it carries one, and otherwise with
the program in its place asked for the pinned version.  Asking the program
rather than looking for a file this installer wrote is what lets a client
installed another way count as installed, and a file somebody deleted install
again.

@example
(vendor-release-current? release)
@result{} #f
@end example"
  (let ((check (%vendor-release-current-check release)))
    (if check
      (and (check) #t)
      (reports-version? (vendor-release-binary-path release)
                        (vendor-release-version release)))))

;; --- Installing ---

(define (run-vendor-command args)
  "Run @var{args} as one program and raise when it exits non-zero.

The list is an argument vector, so a URL or a path with a space or a quote in
it stays one argument."
  (format #t "~%Executing command: ~a~%" (string-join args " "))
  (let ((status (apply system* args)))
    (unless (and status (zero? status))
      (error "install-vendor-release: command failed:" args))))

(define (file-digest path)
  "Return the SHA-256 digest @command{sha256sum} reports for @var{path}."
  (let ((port (open-pipe* OPEN_READ "sha256sum" "--" path)))
    (let ((line (get-line port)))
      (close-pipe port)
      (and (string? line)
        (car (string-tokenize line))))))

(define (verify-archive release archive)
  "Raise unless @var{archive} has the digest @var{release} records.

A release that records no digest is verified by its TLS certificate and nothing
else, and that is said out loud rather than passed over: the check is the only
thing between a compromised mirror and a program on this machine, and a person
reading the log is the only one who can decide whether a certificate is enough
for it.  A release that records a digest is checked, and a mismatch raises."
  (let ((expected (vendor-release-digest release)))
    (if expected
      (let ((actual (file-digest archive)))
        (unless (and actual (string-ci=? actual expected))
          (error "install-vendor-release: digest does not match the archive:"
                 (vendor-release-name release) expected actual)))
      ;; Every release today: neither vendor publishes a digest this tree can
      ;; fetch.  Saying so is the difference between a check that passes and a
      ;; check that is not there.
      (log-warning s
                   "~a records no digest - the download is trusted on its TLS certificate alone"
                   (vendor-release-name release)))))

(define (vendor-curl-argv archive url)
  "Return the @command{curl} command that fetches @var{url} into @var{archive}.

The protocol is read off the URL rather than left to @command{curl}, and it is
pinned twice: @code{--proto} for the request and @code{--proto-redir} for every
redirect it follows.  Without the second, a vendor's link to a plain-http mirror
is followed by @code{-L} and the archive comes from whoever answers for that
name - the one downgrade a download of a program must not have.

An http URL is refused rather than quietly upgraded, because a caller that asks
for one is a caller that meant it.  @code{file:} is allowed because a mirrored
release is a file on this machine, and it is pinned as tightly as https is."
  (cond
    [(string-prefix? "https:" url)
     (list "curl" "-fsSL"
           "--proto" "=https"
           "--proto-redir" "=https"
           "--tlsv1.2"
           "-o" archive url)]
    [(string-prefix? "file:" url)
     (list "curl" "-fsSL"
           "--proto" "=file"
           "--proto-redir" "=file"
           "-o" archive url)]
    [else
      (error
       "vendor-curl-argv: a release is fetched over https or from a file, not:"
       url)]))

(define (zip-artefact? url)
  "Return @code{#t} when the artefact @var{url} names is a zip.

The three shapes the vendors this tree follows publish are a tarball, a zip and
an AppImage.  A zip is not something @command{tar} reads, so the unpacker is
chosen by the name of the artefact rather than guessed from the bytes."
  (string-suffix-ci? ".zip" url))

(define (unpack-archive archive directory url)
  "Unpack @var{archive} into @var{directory} and answer @var{directory}.

A tar is unpacked with @code{-xf} rather than @code{-xzf}: GNU tar reads the
compression from the archive's own header, so a vendor that publishes
@file{.tar.xz} tomorrow needs no change here.  The ECA server publishes a zip,
which @command{unzip} reads and tar does not."
  (run-vendor-command
   (if (zip-artefact? url)
     (list "unzip" "-q" "-o" archive "-d" directory)
     (list "tar" "-xf" archive "-C" directory)))
  directory)

(define (unpack-release release archive work url)
  "Unpack @var{archive} into @var{work} and return the program inside it."
  (unpack-archive archive work url)
  (let ((binary (format #f "~a/~a" work (vendor-release-binary release))))
    (unless (file-exists? binary)
      (error "install-vendor-release: the archive holds no"
             (vendor-release-binary release)))
    binary))

(define (place-binary release from)
  "Copy @var{from} into the directory @var{release} names, as @code{#o755}.

The mode is passed to @command{install -m} in octal, so a mode written here as
@code{#o755} reaches it as @code{755} and not as the 493 a decimal spelling
would mean."
  (let ((target (vendor-release-binary-path release)))
    (ensure-directory-tree! (home-path (vendor-release-dir release)))
    (run-vendor-command (list "install" "-m" "755" from target))
    target))

(define (vendor-work-dir name)
  "Return a scratch directory for @var{name} that nothing else has claimed.

It is made rather than found, and made with mode @code{#o700}: the archive is
written there before its digest is checked, so a fixed path under
@file{/tmp} is a path another process could have planted a link in."
  (let ((base (or (getenv "TMPDIR") "/tmp")))
    (let loop ((tries 0))
      (let ((path (format #f "~a/heks-vendor-~a-~a-~a"
                          base name (getpid) (random (expt 2 32)))))
        (catch 'system-error
               (lambda ()
                 (mkdir path #o700)
                 path)
               (lambda (key . args)
                 (if (< tries 16)
                   (loop (+ tries 1))
                   (error "vendor-work-dir: no scratch directory could be made"
                          path))))))))

(define (install-vendor-release release)
  "Install @var{release} at its pinned version, unless it is already there.

The steps are the five the per-tool copies grew one at a time: ask whether the
machine already has the release, and skip everything when it does; otherwise
fetch the artefact this machine's architecture takes into a scratch directory of
its own, verify it when the record carries a digest, unpack it, place the
program where the record says with mode @code{#o755}, and remove the scratch
directory whether it worked or not.  The answer is the path placed, so a caller
that needs the program right after this has it without asking the record again.

@example
(install-vendor-release (vendor-release ...))
@result{} \"~/.local/bin/eca-cli\"
@end example"
  (let ((name (vendor-release-name release))
        (version (vendor-release-version release))
        (target (vendor-release-binary-path release)))
    (cond
      [(vendor-release-current? release)
       (log-info s "~a ~a is already installed" name version)
       target]
      [else
        (log-info s "Installing ~a ~a" name version)
        (let ((work (vendor-work-dir name)))
          (catch #t
                 (lambda ()
                   (let ((archive (format #f "~a/~a" work "archive"))
                         (url (vendor-release-url release)))
                     (run-vendor-command (vendor-curl-argv archive url))
                     (verify-archive release archive)
                     (if (vendor-release-tree? release)
                       (let* ((directory (home-path (vendor-release-dir release)))
                              (binary (format #f "~a/~a" directory
                                              (vendor-release-binary release))))
                         (ensure-directory-tree! directory)
                         (unpack-archive archive directory url)
                         (unless (file-exists? binary)
                           (error "install-vendor-release: the archive holds no"
                                  (vendor-release-binary release)))
                         (vendor-release-binary-path release))
                       (place-binary release
                                     (if (vendor-release-archive? release)
                                       (unpack-release release archive work url)
                                       archive)))))
                 (lambda (key . args)
                   (remove-directory-tree! work)
                   (apply throw key args)))
          (remove-directory-tree! work)
          (log-success s "Installed ~a ~a" name version)
          target)])))
