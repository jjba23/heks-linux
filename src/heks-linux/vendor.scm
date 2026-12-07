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
;;                 #:destinations '((\"~/.local/bin\" \"eca-cli\")))
;; @end example
;;
;; @heading Deciding when to install
;;
;; A release is current when the binary in its destination reports the pinned
;; version.  The version is the stamp: nothing beside the binary records it, so
;; a machine that installed the client by another route - a package, a
;; colleague's tarball - is correctly left alone, and a machine whose file was
;; deleted installs again.  A release whose artefact is a source tree rather
;; than a binary answers no version question, which is why Tela keeps its own
;; tag stamp for now; that is the shape a stamp field would generalise when a
;; second tree checkout arrives, and it is not built for one.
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
            vendor-release-destinations
            vendor-release-kind
            vendor-release-sha256
            vendor-machine
            vendor-release-url
            vendor-release-binary-path
            vendor-release-current?
            install-vendor-release))

(define s
  (scriba-auto-logger))

;; --- Declaring a release ---

(define-record-type <vendor-release>
  (%vendor-release name version urls binary destinations kind sha256)
  vendor-release?
  (name vendor-release-name)
  (version vendor-release-version)
  (urls vendor-release-urls)
  (binary vendor-release-binary)
  (destinations vendor-release-destinations)
  (kind vendor-release-kind)
  (sha256 vendor-release-sha256))

(define (url-entry? entry)
  "Return @code{#t} when @var{entry} is an architecture and the URL it takes."
  (and (pair? entry)
    (string? (car entry))
    (string? (cdr entry))))

(define (destination? entry)
  "Return @code{#t} when @var{entry} is a directory and the name used inside it."
  (and (pair? entry)
    (string? (car entry))
    (string? (cadr entry))))

(define* (vendor-release name
                         #:key version urls binary destinations
                         (kind 'tar) sha256)
  "Declare one program installed from a vendor's own archive.

@var{name} is a symbol naming the program, and the only thing a log line and an
error message need to say which release they are about.  @var{version} is the
pin, and the stamp a machine is asked for before anything is downloaded.
@var{urls} maps an architecture, as @command{uname -m} spells it, to the
artefact the vendor publishes for it.  @var{binary} is the program's name inside
the archive, and @var{destinations} is a list of @code{(DIRECTORY NAME)} pairs
saying where it lands - the first one is the file a caller runs.  @var{kind} is
the archive's kind, @code{'tar} or @code{'zip}, and @var{sha256} is the digest
the archive must have when the vendor publishes one.

A malformed declaration raises here rather than at install time, when the
machine is halfway through a download.

@example
(vendor-release 'eca-cli
                #:version \"0.1.109\"
                #:urls '((\"x86_64\" . \"https://example.org/eca-cli-linux-amd64.tar.gz\"))
                #:binary \"eca-cli\"
                #:destinations '((\"~/.local/bin\" \"eca-cli\")))
@result{} #<vendor-release>
@end example"
  (unless (and (list? urls) (not (null? urls)) (every url-entry? urls))
    (error "vendor-release: no per-architecture URL:" name))
  (unless (and (list? destinations)
            (not (null? destinations))
            (every destination? destinations))
    (error "vendor-release: no destination for the binary:" name))
  (unless (memq kind '(tar zip))
    (error "vendor-release: not an archive this installer unpacks:" kind))
  (%vendor-release name version urls binary destinations kind sha256))

;; --- Which artefact this machine takes ---

;; The two architectures the desktop runs on, and the spellings a build system
;; uses for them: the kernel says x86_64 where a release page says amd64, and
;; both name the same archive.
(define machine-spellings
  '(("x86_64" "amd64")
    ("aarch64" "arm64")))

(define (vendor-machine)
  "Return this machine's architecture as @command{uname -m} spells it.

@example
(vendor-machine)
@result{} \"x86_64\"
@end example"
  (string-trim-both (or (syscall "uname -m" #:silent? #t) "")))

(define (same-machine? declared machine)
  "Return @code{#t} when @var{declared} and @var{machine} name one architecture."
  (or (string=? declared machine)
    (any (lambda (spellings)
           (and (member declared spellings) (member machine spellings) #t))
         machine-spellings)))

(define* (vendor-release-url release #:key (machine (vendor-machine)))
  "Return the artefact @var{release} publishes for @var{machine}.

@var{machine} defaults to this machine's architecture.  An architecture the
release does not list raises instead of answering @code{#f}: a missing URL
reaches @command{curl} as one more argument and is reported as a network
problem, on the one machine the release does not run on.

@example
(vendor-release-url release #:machine \"aarch64\")
@end example"
  (let ((entry (find (lambda (url)
                       (same-machine? (car url) machine))
                     (vendor-release-urls release))))
    (unless entry
      (error "vendor-release-url: no build for machine:" machine
             (map car (vendor-release-urls release))))
    (cdr entry)))

(define (vendor-release-binary-path release)
  "Return the path of the program @var{release} installs.

It is the first destination: a release may place a second name - a link, a
configuration - but the file a caller runs is the one the record names first.

@example
(vendor-release-binary-path release)
@result{} \"~/.local/bin/eca-cli\"
@end example"
  (let ((destination (car (vendor-release-destinations release))))
    (format #f "~a/~a" (car destination) (cadr destination))))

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

(define (vendor-release-current? release)
  "Return @code{#t} when the installed program already reports the pinned version.

The question is asked of the program rather than of a file this installer wrote,
so a client installed another way counts as installed, and the answer is the
only thing that keeps a second run from downloading a release it already has.

@example
(vendor-release-current? release)
@result{} #f
@end example"
  (let ((binary (vendor-release-binary-path release)))
    (and (file-exists? binary)
      (let ((reported (program-output (list binary "--version"))))
        (and reported
          (not (eq? #f (string-contains reported (vendor-release-version release))))
          #t)))))

;; --- Installing ---

(define (run-vendor-command args)
  "Run @var{args} as one program and raise when it exits non-zero.

The list is an argument vector, so a URL or a path with a space or a quote in
it stays one argument."
  (format #t "~%Executing command: ~a~%" (string-join args " "))
  (let ((status (apply system* args)))
    (unless (and status (zero? status))
      (error "install-vendor-release: command failed:" args))))

(define (archive-digest path)
  "Return the SHA-256 digest @command{sha256sum} reports for @var{path}."
  (let ((output (program-output (list "sha256sum" path))))
    (and output (car (string-tokenize output)))))

(define (verify-archive release archive)
  "Raise unless @var{archive} has the digest @var{release} records.

A release with no digest is not checked, which is every release today: neither
vendor publishes one this tree may fetch.  The check exists so the first that
does is verified rather than trusted."
  (let ((expected (vendor-release-sha256 release)))
    (when expected
      (let ((actual (archive-digest archive)))
        (unless (and actual (string=? (string-downcase actual)
                                      (string-downcase expected)))
          (error "install-vendor-release: digest does not match the archive:"
                 (vendor-release-name release) expected actual))))))

(define (unpack-release release archive work)
  "Unpack @var{archive} into @var{work}, by the @var{release}'s own kind.

A tar is unpacked with @code{-xf} rather than @code{-xzf}: GNU tar reads the
compression from the archive's own header, so a vendor that publishes
@file{.tar.xz} tomorrow needs no change here."
  (case (vendor-release-kind release)
    [(tar) (run-vendor-command (list "tar" "-xf" archive "-C" work))]
    [else (run-vendor-command (list "unzip" "-q" "-o" archive "-d" work))]))

(define (place-binary release work perms)
  "Copy the program out of @var{work} to every destination @var{release} names.

@var{perms} is passed to @command{install -m} in octal, so a mode written here
as @code{#o755} reaches it as @code{755} and not as the 493 a decimal spelling
would mean."
  (let ((binary (format #f "~a/~a" work (vendor-release-binary release))))
    (for-each (lambda (destination)
                (ensure-directory-tree! (car destination))
                (run-vendor-command
                 (list "install" "-m" (format #f "~o" perms)
                       binary
                       (format #f "~a/~a" (car destination) (cadr destination)))))
              (vendor-release-destinations release))))

(define* (install-vendor-release release #:key (perms 493))
  "Install @var{release} at its pinned version, unless it is already there.

The steps are the five the per-tool copies grew one at a time: ask whether the
installed program already reports the pin, and skip everything when it does;
otherwise fetch the artefact this machine's architecture takes into a scratch
directory of its own, verify it when the record carries a digest, unpack it,
place what is inside where the record says with @var{perms} (default
@code{#o755}), and remove the scratch directory whether it worked or not.

@example
(install-vendor-release (vendor-release ...))
@end example"
  (let ((name (vendor-release-name release))
        (version (vendor-release-version release))
        (work (format #f "~a/heks-vendor-~a-~a"
                      (or (getenv "TMPDIR") "/tmp")
                      (vendor-release-name release)
                      (getpid))))
    (cond
      [(vendor-release-current? release)
       (log-info s "~a ~a is already installed" name version)]
      [else
        (log-info s "Installing ~a ~a" name version)
        (ensure-directory-tree! work)
        (catch #t
               (lambda ()
                 (let ((archive (format #f "~a/archive" work)))
                   (run-vendor-command
                    (list "curl" "-fsSL" "-o" archive
                          (vendor-release-url release)))
                   (verify-archive release archive)
                   (unpack-release release archive work)
                   (place-binary release work perms)))
               (lambda (key . args)
                 (remove-directory-tree! work)
                 (apply throw key args)))
        (remove-directory-tree! work)
        (log-success s "Installed ~a ~a" name version)])))

;; The program is installed without its archive: nothing of the release is kept
;; beside it, because the client keeps its own data under ~/.cache and a second
;; copy of a 26 MB tarball is a second thing to grow stale.
