;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; ECA in the terminal, from the configuration the editor already uses.
;;
;; heks-emacs drives ECA (Editor Code Assistant) from Emacs: a chat that reads
;; and edits the project and asks before it writes.  ECA is a server with many
;; clients, and every client speaks the same protocol and reads the same global
;; configuration, so the terminal client - @command{eca-cli} - is the same
;; assistant in the same project, rendered in the terminal instead of in a
;; buffer.
;;
;; Two things are needed for that, and neither is packaged by openSUSE or by
;; nixpkgs:
;;
;; - @file{~/.config/eca/config.json} - the providers and their models,
;;   rendered here so the terminal and Emacs cannot disagree about them.  The
;;   DeepSeek account is the personal one and its key is not in this file: the
;;   file holds the @code{${cmd:...}} that decrypts the key when a request is
;;   made.  GitHub Copilot needs no entry at all - ECA knows the provider and
;;   keeps its own login - which is why a machine at work needs no key here.
;; - @command{eca-cli} - the terminal client, one self-contained binary from
;;   the project's releases, installed at a pinned version into
;;   @file{~/.local/bin}.  It downloads and keeps its own ECA server, so the
;;   server heks-emacs starts is not a prerequisite for the terminal, and both
;;   read the same @file{config.json}.
;;
;; @code{maak install-eca} renders the config and installs the client; a home
;; reconfigure renders the config with the rest of the dotfiles, and leaves the
;; client alone because installing it downloads 26 MB.

;;; Code:

(define-module (heks-linux eca)
  #:declarative? #t
  #:use-module (heks-linux agents)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (json)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (eca-config-dir
            eca-config-filename
            eca-deepseek-api-url
            eca-deepseek-key-command
            eca-deepseek-models
            eca-cli-version
            eca-cli-dir
            eca-cli-filename
            eca-config
            eca-serialize-config
            eca-cli-asset
            eca-cli-asset-name
            eca-cli-url
            eca-cli-current?
            eca-cli-binary
            eca-command-filename
            eca-command-binary
            install-eca-command-link
            install-eca-config
            install-eca-cli
            install-eca))

(define s
  (scriba-auto-logger))

;; --- Where the two halves live ---

(define eca-config-dir
  (make-parameter (format #f "~a/.config/eca"
                          (or (getenv "HOME") "/tmp"))))

(define eca-config-filename
  (make-parameter "config.json"))

(define eca-cli-dir
  (make-parameter (format #f "~a/.local/bin"
                          (or (getenv "HOME") "/tmp"))))

(define eca-cli-filename
  (make-parameter "eca-cli"))

;; --- The configuration both clients read ---

;; The personal account: a DeepSeek key, kept out of this file and out of the
;; repository.  `openai-chat' is DeepSeek's own API as ECA speaks it.
(define eca-deepseek-api-url
  (make-parameter "https://api.deepseek.com"))

;; The key is decrypted per request, the same file heks-emacs reads.  ECA
;; resolves `${cmd:...}' itself, so nothing here holds a secret and a
;; reconfigure never asks for a passphrase.
(define eca-deepseek-key-command
  (make-parameter
   "${cmd:gpg --batch -q -d $HOME/.config/heks/deepseek.key.gpg}"))

;; The models this account offers, in the order ECA lists them.  `deepseek-flash'
;; is the general model and `deepseek-v4-pro' the stronger one; heks-emacs names
;; the same two.
(define eca-deepseek-models
  (make-parameter '("deepseek-flash" "deepseek-v4-pro")))

(define (eca-config)
  "Return the ECA configuration as a Scheme association list.

The file is the global one: the terminal client and the Emacs client read it,
so a provider added or a model renamed reaches both.  An empty model option,
@code{'()}, is what guile-json renders as @code{\"{}\"}, which is what ECA
expects for a model that takes its defaults.

@example
(scm->json-string (eca-config) #:pretty #t)
@end example"
  (list (cons "providers"
              (list (cons "deepseek"
                          (list (cons "api" "openai-chat")
                                (cons "url" (eca-deepseek-api-url))
                                (cons "key" (eca-deepseek-key-command))
                                (cons "models"
                                      (map (lambda (model)
                                             (cons model '()))
                                           (eca-deepseek-models)))))))))

(define (eca-serialize-config)
  "Return the ECA configuration as the JSON text of @file{config.json}."
  (string-append (scm->json-string (eca-config)
                                   #:pretty #t)
                 "\n"))

;; --- The terminal client ---

;; The release the installer puts on disk.  It is pinned rather than taken from
;; `latest' so that two machines that ran the task hold the same client, and the
;; binary keeps its own ECA server current on its own.
(define eca-cli-version
  (make-parameter "0.1.109"))

(define (eca-cli-machine)
  "Return this machine's architecture as @command{uname -m} spells it."
  (vendor-machine))

(define (eca-cli-asset machine)
  "Return the ECA release asset for @var{machine}, as @command{uname} names it.

The releases are cut for the two architectures the desktop runs on, and the
asset name is the only thing about them that depends on the machine.

@example
(eca-cli-asset \"x86_64\")
@result{} \"eca-cli-linux-amd64.tar.gz\"
@end example"
  (format #f "eca-cli-linux-~a.tar.gz"
          (cond
            [(member machine '("x86_64" "amd64")) "amd64"]
            [(member machine '("aarch64" "arm64")) "aarch64"]
            [else (error "eca-cli-asset: unsupported machine:" machine)])))

(define (eca-cli-asset-name)
  "Return the ECA release asset this machine installs."
  (eca-cli-asset (eca-cli-machine)))

(define (eca-cli-urls)
  "Return the archive the client publishes for each architecture.

Both are listed rather than only this machine's: the record is a declaration of
what the release ships, and the pick between them happens at install time.
@code{eca-cli-asset} spells the architecture the way the release does."
  (map (lambda (machine)
         (cons machine
               (string-append
                "https://github.com/editor-code-assistant/eca-cli/releases/"
                "download/"
                (format #f "~a/~a"
                        (eca-cli-version) (eca-cli-asset machine)))))
       '("x86_64" "aarch64")))

(define (eca-cli-release)
  "Return the pinned terminal client as a vendor release.

The destination is read when this is called, so @code{eca-cli-dir} - and a
settings file that sets it - is where the client lands, rather than a path
written into the record when the module loaded."
  (vendor-release 'eca-cli
                  #:version (eca-cli-version)
                  #:urls (eca-cli-urls)
                  #:binary (eca-cli-filename)
                  #:destinations (list (list (eca-cli-dir)
                                             (eca-cli-filename)))))

(define (eca-cli-url)
  "Return the download URL of the pinned @command{eca-cli} release.

@example
(eca-cli-url)
@end example"
  (vendor-release-url (eca-cli-release)))

(define (eca-cli-binary)
  "Return the path the terminal client is installed at."
  (vendor-release-binary-path (eca-cli-release)))

;; The editor's ECA package runs `(executable-find "eca")' while the release
;; calls the binary `eca-cli', so a machine with the client installed still has
;; an editor that reports it missing.  The second name is a link rather than a
;; copy: one download, and the editor cannot be reading a version the terminal
;; does not have.
(define eca-command-filename
  (make-parameter "eca"))

(define (eca-command-binary)
  "Return the path the editor looks for the client under."
  (format #f "~a/~a" (eca-cli-dir) (eca-command-filename)))

(define (install-eca-command-link)
  "Point the editor's @command{eca} at the installed @command{eca-cli}.

The link is relative and sits beside the binary, so moving or restoring the
profile keeps the two names pointing at one program."
  (let ((link (eca-command-binary)))
    (ensure-directory-tree! (eca-cli-dir))
    (catch 'system-error
           (lambda () (delete-file link))
           (lambda _ #f))
    (symlink (eca-cli-filename) link)))

(define (eca-cli-current?)
  "Return @code{#t} when the installed client already reports the pinned version.

An installed client is asked for its version instead of being downloaded again:
the download is 26 MB, and this answers the same question about a binary the
machine may have installed another way."
  (vendor-release-current? (eca-cli-release)))

;; --- Installing ---

(define (install-eca-config)
  "Write @file{config.json} to @code{eca-config-dir}.

A machine that does not declare ECA in @code{(heks-linux agents)} gets no file:
the table is what says whether this machine has an assistant, and a
reconfigure that wrote one anyway would be a reconfigure that turns it on.

Local overrides come from @code{$XDG_CONFIG_HOME/heks-linux/eca-settings.scm},
which is where a machine points the key command at its own key or adds a model.
The file is readable by its owner only: it names no secret, but which provider a
machine pays for is nobody else's business."
  (cond
    [(not (agent-declared? 'eca))
     (log-info s
               "ECA is not a declared agent: no configuration is written")]
    [else
      (log-info s "Installing ECA configuration")
      (load-local-overrides '(heks-linux eca) 'eca-settings)
      (install-config-file! #:name (eca-config-filename)
                            #:dir (eca-config-dir)
                            #:contents (eca-serialize-config)
                            #:perms 384)
      (log-success s "Installed ECA configuration")]))

(define (install-eca-cli)
  "Install @command{eca-cli} at the pinned version into @code{eca-cli-dir}.

The release is one record (see @code{(heks-linux vendor)}): a pin, the archive
each architecture takes, the binary inside it and where it lands.  The tarball
holds that one binary, which is placed with mode #o755 and the download removed:
nothing of the release is kept beside it, because the client keeps its own
server under @file{~/.cache/eca}.  A client already at the pin is left alone, so
re-running the task costs no download."
  (load-local-overrides '(heks-linux eca) 'eca-settings)
  (install-vendor-release (eca-cli-release))
  ;; After either branch: a machine that already had the client still needs the
  ;; name the editor looks for, and linking is free.
  (install-eca-command-link))

(define (install-eca)
  "Install ECA for the terminal: the shared configuration and the client.

Rendering the configuration is the part a home reconfigure also does; the client
is installed here and only here, because it is a download a reconfigure should
not repeat."
  (install-eca-config)
  (install-eca-cli))
