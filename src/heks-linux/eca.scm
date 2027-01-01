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
;; Three things have to be on the machine for that, and none of them is packaged
;; by either distribution or by nixpkgs:
;;
;; - @command{eca} - the *server* the Emacs package starts.  It answers the
;;   protocol; the terminal client does not, so the name the editor runs is the
;;   server's and nothing else's.  It is the project's own native release, a zip
;;   holding one binary, pinned and digest-checked.
;; - @command{eca-cli} - the terminal client, one self-contained binary from
;;   the project's releases, installed at a pinned version into
;;   @file{~/.local/bin}.  It downloads and keeps its own ECA server, so the
;;   server heks-emacs starts is not a prerequisite for the terminal, and both
;;   read the same @file{config.json}.
;; - @file{~/.config/eca/config.json} - the providers and their models,
;;   rendered here so the terminal and Emacs cannot disagree about them.  The
;;   DeepSeek account is the personal one and its key is not in this file: the
;;   file holds the @code{${cmd:...}} that decrypts the key when a request is
;;   made.  GitHub Copilot needs no entry at all - ECA knows the provider and
;;   keeps its own login, which @code{/login} starts inside a chat - so a
;;   machine with no key file still has an assistant.
;;
;; @code{maak install-eca} renders the config and installs both programs; a home
;; reconfigure renders the config with the rest of the dotfiles, and leaves the
;; programs alone because installing them downloads 63 MB.

;;; Code:

(define-module (heks-linux eca)
  #:declarative? #t
  #:use-module (heks-linux agents)
  #:use-module (heks-linux model)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (heks-linux versions)
  #:use-module (json)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (eca-config-dir
            eca-config-filename
            eca-deepseek-api-url
            eca-deepseek-key-command
            eca-deepseek-models
            eca-deepseek-provider
            eca-local-url
            eca-local-provider
            eca-default-providers
            eca-providers
            eca-default-model
            eca-cli-version
            eca-cli-dir
            eca-cli-filename
            eca-config
            eca-serialize-config
            eca-cli-asset
            eca-cli-asset-name
            eca-cli-url
            eca-cli-current?
            eca-arch
            eca-server-version
            eca-server-asset
            eca-server-digest
            eca-server-filename
            eca-server-release
            eca-deepseek-key-file
            eca-key-command
            install-eca-config
            install-eca-server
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

;; The file the key is kept in, encrypted to this account's own GPG key.  It is
;; a parameter so a settings file can point at another, and the installer reads
;; it to say whether the machine has one at all - a fresh install does not, and
;; a chat then fails at the key with nothing said at install time.
(define (eca-home)
  "Return the home directory the configuration and the key live under."
  (or (getenv "HOME") "/tmp"))

(define eca-deepseek-key-file
  (make-parameter (format #f "~a/.config/heks/deepseek.key.gpg" (eca-home))))

;; The command is decrypted per request, the same file heks-emacs reads.  ECA
;; resolves `${cmd:...}' itself, so nothing here holds a secret and a reconfigure
;; never asks for a passphrase.  The default is #f - "the command for the file
;; above" - so a settings file that moves the file does not also have to spell
;; the command, and one that uses `pass' or a hardware token says so here.
(define eca-deepseek-key-command
  (make-parameter #f))

(define (eca-key-command)
  "Return the command ECA runs to read the API key when a request is made.

@example
(eca-key-command)
@result{} \"${cmd:gpg --batch -q -d /home/me/.config/heks/deepseek.key.gpg}\"
@end example"
  (or (eca-deepseek-key-command)
    (format #f "${cmd:gpg --batch -q -d ~a}" (eca-deepseek-key-file))))

;; The models this account offers, in the order ECA lists them.  `deepseek-flash'
;; is the general model and `deepseek-v4-pro' the stronger one; heks-emacs names
;; the same two.
(define eca-deepseek-models
  (make-parameter '("deepseek-flash" "deepseek-v4-pro")))

;; The local model's entry: the OpenAI-compatible endpoint llama-server answers
;; on when it is started with `heks-model serve --port`.
;;
;; ECA's provider entry takes an HTTP URL, and it has no spelling for a unix
;; socket - the configuration schema ECA documents is a `url` and a path it
;; appends to it.  So the socket #75 chose stays what the model listens on for
;; `heks-model ask` and the collection's own programs, and the chat reaches it
;; through the one documented exception: `heks-model serve --port` binds
;; 127.0.0.1 only, no other account can reach it, and `docs/eca.org` and
;; `docs/model.org` say why the port exists.
(define eca-local-url
  (make-parameter (format #f "http://127.0.0.1:~a/v1" (model-default-port))))

(define (eca-local-provider)
  "Return the local model as one provider row, or no row when it is not installed.

The row has no key command: there is no key, no account and no network, which is
the point of running the model here."
  (list "heks-local" "openai-chat" (eca-local-url) #f '("heks-local")))

(define (eca-local-mcp-server)
  "Return the MCP server entry that gives ECA the corpus retrieval.

It is the same @command{heks-model mcp} server the corpus and the ranking are
built from, so a chat in the editor answers from the tree the way
@command{heks-model ask} does."
  (list (cons "heks-model"
              (list (cons "command" "heks-model")
                    ;; guile-json reads a list as an object and a vector as an
                    ;; array, so the argument list is a vector.
                    (cons "args" (vector "mcp"))))))

(define (eca-default-providers)
  "Return the providers a machine that names none renders.

Always the DeepSeek account, and the local model beside it only when the runner
and a tier's weights are on this machine: a machine that never installed it
keeps the file it had, byte for byte."
  (if (model-installed?)
    (list (eca-deepseek-provider) (eca-local-provider))
    (list (eca-deepseek-provider))))

(define (eca-deepseek-provider)
  "Return the DeepSeek account as one provider row.

The row is built when asked for, so the url, the key command and the models are
the parameters above rather than their values at the moment this module loaded: a
settings file that moves the key file still moves it in the rendered file."
  (list "deepseek" "openai-chat" (eca-deepseek-api-url) (eca-key-command)
        (eca-deepseek-models)))

;; The whole of what the file declares, as @code{(id api url key-command
;; models)} rows, and @code{#f} is the DeepSeek row above - the account this tree
;; is written around.  A machine that pays for another account names every row it
;; wants, which is why this is a parameter rather than a provider list somebody
;; patches into the rendered file after each render.
(define eca-providers
  (make-parameter #f))

;; The model a client starts on, spelled @code{"provider/model"} the way
;; @command{eca-cli --model} spells it.  ECA has no such key in @file{config.json},
;; so nothing of this reaches the file: it is here for the modules that hand a
;; client a model to start with, and @code{#f} leaves the choice to ECA.
(define eca-default-model
  (make-parameter #f))

(define (eca-provider provider)
  "Return @var{provider}, a @code{(id api url key-command models)} row, as the
association list ECA reads under @code{providers}.

A @code{#f} key command drops the @code{key} entry altogether: that is a provider
which keeps its own login, such as Copilot, and there is no command to run."
  (let ((id (car provider))
        (api (cadr provider))
        (url (caddr provider))
        (key (cadddr provider))
        (models (car (cddddr provider))))
    (cons id
          (append (list (cons "api" api)
                        (cons "url" url))
                  (if key (list (cons "key" key)) '())
                  (list (cons "models"
                              (map (lambda (model) (cons model '()))
                                   models)))))))

(define (eca-config)
  "Return the ECA configuration as a Scheme association list.

The file is the one both clients read: the terminal client and the Emacs client
render it from here, so a provider added or a model renamed reaches both.
@code{eca-providers} is the whole of the provider table, and a machine that pays
for a second account declares it in its settings file rather than editing the
generated file by hand.  An empty model option, @code{'()}, is what guile-json
renders as @code{\"{}\"}, which is what ECA expects for a model that takes its
defaults.

A machine with the local model installed gets the @code{heks-local} provider and
the @code{heks-model} MCP server beside the account it already had; a machine
without it gets the file it had before, key for key.

@example
(scm->json-string (eca-config) #:pretty #t)
@end example"
  (append
   (list (cons "providers"
               (map eca-provider (or (eca-providers) (eca-default-providers)))))
   (if (model-installed?)
     (list (cons "mcpServers" (eca-local-mcp-server)))
     '())))

(define (eca-serialize-config)
  "Return the ECA configuration as the JSON text of @file{config.json}."
  (string-append (scm->json-string (eca-config)
                                   #:pretty #t)
                 "\n"))

;; --- The terminal client ---

;; The release the installer puts on disk, named in the catalog rather than here.
;; It is pinned rather than taken from `latest' so that two machines that ran the
;; task hold the same client, and the binary keeps its own ECA server current on
;; its own.
(define eca-cli-version
  (make-parameter (version-of 'eca-cli)))

(define (eca-cli-machine)
  "Return this machine's architecture as @command{uname -m} spells it."
  (vendor-machine))

(define (eca-arch machine)
  "Return the architecture word both ECA releases spell @var{machine} as.

One mapping for the two programmes: the client's tarball and the server's zip
name the same architectures, and a third would have to be added to both."
  (cond
    [(member machine '("x86_64" "amd64")) "amd64"]
    [(member machine '("aarch64" "arm64")) "aarch64"]
    [else (error "eca-arch: unsupported machine:" machine)]))

(define (eca-cli-asset machine)
  "Return the ECA release asset for @var{machine}, as @command{uname} names it.

The releases are cut for the two architectures the desktop runs on, and the
asset name is the only thing about them that depends on the machine.

@example
(eca-cli-asset \"x86_64\")
@result{} \"eca-cli-linux-amd64.tar.gz\"
@end example"
  (format #f "eca-cli-linux-~a.tar.gz" (eca-arch machine)))

(define (eca-cli-asset-name)
  "Return the ECA release asset this machine installs."
  (eca-cli-asset (eca-cli-machine)))

(define (eca-release-url repository version asset)
  "Return the download URL of @var{asset} in @var{repository}'s @var{version}.

Both ECA releases are files on the same project's GitHub releases, one
repository apart, and the shape of the URL is the same for both."
  (format #f
          "https://github.com/editor-code-assistant/~a/releases/download/~a/~a"
          repository version asset))

(define (eca-cli-urls)
  "Return the archive the client publishes for each architecture.

Both are listed rather than only this machine's: the record is a declaration of
what the release ships, and the pick between them happens at install time.
@code{eca-cli-asset} spells the architecture the way the release does."
  (map (lambda (machine)
         (cons machine
               (eca-release-url "eca-cli"
                                (eca-cli-version)
                                (eca-cli-asset machine))))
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
                  #:dir (eca-cli-dir)))

(define (eca-cli-url)
  "Return the download URL of the pinned @command{eca-cli} release.

@example
(eca-cli-url)
@end example"
  (vendor-release-url (eca-cli-release)))

;; --- The server the editor starts ------------------------------------------

;; ECA is two programs with one name between them: the server, which the editor
;; package starts as `eca', and the terminal client, which the project calls
;; `eca-cli'.  Only the server answers the editor's protocol - a client started
;; under that name reads the server argument as a prompt and the chat waits at
;; "Starting process" forever - so this module installs both under their own
;; names and links neither to the other.
;;
;; The server's artefact is a zip holding one native binary.  The version is the
;; release tag as the project writes it - no leading v - and the digest is the
;; one the project publishes beside it, per architecture.
(define eca-server-version
  (make-parameter (version-of 'eca-server)))

(define eca-server-filename
  (make-parameter "eca"))

;; The digests the release publishes, one per asset.  A record carries one, so
;; the one this machine's artefact has is the one its release is declared with.
(define eca-server-digests
  (make-parameter
   '(("amd64" . "66c045219fbbbdc9cb7b20dcfe2109de099b25b51bb5ac5e3ff243cdc93110fc")
     ("aarch64" . "cc54ba7b4394bfa256f8a084c8ebefa1dbd4a8f35d2b1a657ed88d4208782a43"))))

(define (eca-server-asset machine)
  "Return the release asset the ECA server publishes for @var{machine}.

@example
(eca-server-asset \"x86_64\")
@result{} \"eca-native-linux-amd64.zip\"
@end example"
  (format #f "eca-native-linux-~a.zip" (eca-arch machine)))

(define (eca-server-digest machine)
  "Return the SHA-256 of the asset @var{machine} takes.

An architecture the table does not name is an error rather than a blank: the
release would still be installed, just without the check that is the whole
reason the field exists."
  (let ((entry (assoc (eca-arch machine) (eca-server-digests))))
    (or (and entry (cdr entry))
      (error "eca-server-digest: no published digest for:" machine))))

(define (eca-server-urls)
  "Return the zip the server publishes for each architecture."
  (map (lambda (machine)
         (cons machine
               (eca-release-url "eca"
                                (eca-server-version)
                                (eca-server-asset machine))))
       '("x86_64" "aarch64")))

(define (eca-server-release)
  "Return the pinned ECA server as a vendor release.

The destination is read when this is called, so a settings file that moves
@code{eca-cli-dir} moves both programs."
  (vendor-release 'eca-server
                  #:version (eca-server-version)
                  #:urls (eca-server-urls)
                  #:binary (eca-server-filename)
                  #:dir (eca-cli-dir)
                  #:digest (eca-server-digest (eca-cli-machine))))

(define (remove-eca-client-link path)
  "Remove the client link the previous task left under the server's name.

@code{eca} used to be a symlink to @code{eca-cli}, from a reading of the editor
package that had the client standing in for the server.  Writing the server at
that path would follow the link and replace the *client* with another program,
so the link goes first - and only the link: a machine that already has a real
server under that name keeps it."
  (let ((type (catch 'system-error
                     (lambda () (stat:type (lstat path)))
                     (lambda _ #f))))
    (when (eq? type 'symlink)
      (delete-file path)
      (log-info s "Removed the old client link at ~a" path))
    path))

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
      ;; A fresh machine has no key file, and nothing else says so: the failure
      ;; arrives as a chat that answers nothing, long after the install printed
      ;; success.  The command is printed here so the fix is one paste away.
      ;;
      ;; The recipient is a fingerprint with a `!' on the end, and both halves
      ;; matter: the fingerprint names the key rather than whatever a mailbox
      ;; name resolves to, and the `!' tells gpg to encrypt to exactly that key
      ;; without asking whether it is certified.  That is what the older
      ;; `--trust-model always' was reaching for - a key nobody has signed is
      ;; still a key to encrypt a secret to - without also accepting a
      ;; look-alike that merely claims the same address.
      (unless (or (eca-deepseek-key-command)
                (file-exists? (eca-deepseek-key-file)))
        (log-warning s
                     (string-append
                      "No key at ~a: a chat on the DeepSeek account fails at the key "
                      "until one is there.  Make it with: gpg --batch --yes -q -e -r "
                      "<your-key-fingerprint>! -o ~a - or run /login in a chat for a "
                      "provider that keeps its own, such as Copilot")
                     (eca-deepseek-key-file)
                     (eca-deepseek-key-file)))
      (log-success s "Installed ECA configuration")]))

(define* (install-eca-server #:optional release)
  "Install the ECA server the editor starts, at the pinned release.

A machine that ran the previous version of this task has @code{eca} as a link to
@code{eca-cli}; that link is removed first, because the program written at that
path is now the server and following the link would replace the client.  A
server already at the pin is left alone, so re-running the task costs no
download.

@var{release}, when given, is installed instead of the pin - the spec hands it a
zip it built itself, so the migration is under test without a network."
  (load-local-overrides '(heks-linux eca) 'eca-settings)
  (let ((chosen (or release (eca-server-release))))
    (remove-eca-client-link (vendor-release-binary-path chosen))
    (install-vendor-release chosen)))

(define (install-eca-cli)
  "Install @command{eca-cli} at the pinned version into @code{eca-cli-dir}.

The release is one record (see @code{(heks-linux vendor)}): a pin, the archive
each architecture takes, the binary inside it and where it lands.  The tarball
holds that one binary, which is placed with mode #o755 and the download removed:
nothing of the release is kept beside it, because the client keeps its own
server under @file{~/.cache/eca}.  A client already at the pin is left alone, so
re-running the task costs no download."
  (load-local-overrides '(heks-linux eca) 'eca-settings)
  (install-vendor-release (eca-cli-release)))

(define (install-eca)
  "Install ECA: the shared configuration, the server and the terminal client.

Rendering the configuration is the part a home reconfigure also does; the two
programs are installed here and only here, because they are downloads a
reconfigure should not repeat.  Emacs starts the server, the terminal runs the
client, and both read the one configuration this writes."
  (install-eca-config)
  (install-eca-server)
  (install-eca-cli))
