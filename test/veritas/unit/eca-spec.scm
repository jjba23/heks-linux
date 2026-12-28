;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux eca).  The module renders the configuration both
;; front ends share, and names the two releases: the server Emacs starts and the
;; terminal client.  Both are read here the way the clients read them: a provider
;; whose key is a command rather than a secret, an asset name that follows the
;; machine, and a server under the name the editor looks for.  Nothing here
;; downloads anything - the suite is hermetic, and the releases are a network
;; away.

;;; Code:

(define-module (veritas unit eca-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux eca)
  #:use-module (heks-linux model)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (config-occurs? fragment)
  "Whether the rendered @file{config.json} contains @var{fragment}."
  (not (eq? #f (string-contains (eca-serialize-config) fragment))))

(define (fixture-tier)
  "Return a fixture tier for the local model the provider cases install."
  (model-tier 'small "Qwen2.5-Coder-3B-Instruct"
              #:weights "fixture.gguf"
              #:quant "Q4_K_M" #:disk-gb 2 #:ram-gb 8
              #:url "file:///nowhere/fixture.gguf"
              #:digest (make-string 64 #\a)
              #:bytes 1024))

(define (write-text path text)
  "Write @var{text} to @var{path}, making the directories above it."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path (lambda (port) (display text port))))

(define (providers-of-config)
  "Return the provider rows the configuration renders, as @code{(ID . ROW)} pairs."
  (cdr (assoc "providers" (eca-config))))

(define eca-suite
  (suite "ECA Suite"

    (test "The Configuration Holds A Provider And Its Models"
      (assert-true (config-occurs? "\"deepseek\"")
        #:name "The DeepSeek provider is named")
      (assert-true (config-occurs? "\"api\": \"openai-chat\"")
        #:name "The provider speaks the OpenAI chat API")
      ;; The order matters: these are the models heks-emacs offers, under the
      ;; same names, so a chat started in either client lands on one of them.
      (for-each (lambda (model)
                  (assert-true (config-occurs? (format #f "\"~a\": {}" model))
                    #:name (format #f "~a is configured with its defaults" model)))
                (eca-deepseek-models)))

    (test "The Key Is A Command, Not A Secret"
      ;; The file is in a repository-rendered dotfile: a key written here would
      ;; be a key written into every backup of it.
      (assert-true (config-occurs? "${cmd:")
        #:name "The key is decrypted when a request is made")
      (assert-true (not (config-occurs? "sk-"))
        #:name "No API key is written into the file"))

    (test "A Machine Names Its Providers"
      ;; The provider table is a parameter, so a machine that pays for a second
      ;; account declares it beside the key it already sets, instead of patching
      ;; the rendered config.json after every render.
      (parameterize ((eca-providers
                      (list (eca-deepseek-provider)
                            (list "anthropic" "openai-chat"
                                  "https://api.anthropic.com"
                                  "${cmd:gpg --batch -q -d ~/.config/heks/anth.key.gpg}"
                                  '("claude-sonnet-4-5")))))
        (let ((providers (cdr (assoc "providers" (eca-config)))))
          (assert-equal #:expect '("deepseek" "anthropic")
            #:got (map car providers)
            #:name "Both providers are in the table")
          (assert-equal #:expect "https://api.anthropic.com"
            #:got (assoc-ref (cdr (assoc "anthropic" providers)) "url")
            #:name "The second row keeps its own url")
          (assert-equal #:expect
            "${cmd:gpg --batch -q -d ~/.config/heks/anth.key.gpg}"
            #:got (assoc-ref (cdr (assoc "anthropic" providers)) "key")
            #:name "And its own key command"))))

    (test "A Provider That Keeps Its Own Login Writes No Key"
      ;; Copilot authenticates inside the chat and ECA has no command to run for
      ;; it, so a row with no key command must not render a "key" at all: a null
      ;; there is an entry ECA would try to run.
      (parameterize ((eca-providers
                      (list (eca-deepseek-provider)
                            (list "copilot" "openai-chat"
                                  "https://api.githubcopilot.com" #f '()))))
        (let ((row (cdr (assoc "copilot"
                               (cdr (assoc "providers" (eca-config)))))))
          (assert-equal #:expect #f
            #:got (assoc "key" row)
            #:name "A #f key command writes no key entry"))))

    (test "The Default Render Is Still The File A Machine Already Had"
      ;; The provider list is a parameter now, so the machine that sets nothing
      ;; must get the file it got before: one DeepSeek row, and the same four
      ;; keys in the same order, which is that JSON byte for byte.  A machine
      ;; without the local model has exactly that file, so the model's own
      ;; directories are pointed at a scratch tree here.
      (let ((machine (test-machine "eca-no-model")))
        (parameterize ((model-runner-dir (format #f "~a/runner" (machine-root machine)))
                       (model-runner-stamp (format #f "~a/stamp" (machine-root machine)))
                       (model-weights-dir (format #f "~a/weights" (machine-root machine))))
          (let ((providers (providers-of-config)))
            (assert-equal #:expect '("deepseek")
              #:got (map car providers)
              #:name "The table is the one DeepSeek row")
            (assert-equal #:expect '("api" "url" "key" "models")
              #:got (map car (cdr (assoc "deepseek" providers)))
              #:name "With the same keys, in the order the file has them")))))

    (test "The Local Model Is A Provider Only Where It Is Installed"
      (let* ((machine (test-machine "eca-local"))
             (runner-dir (format #f "~a/runner" (machine-root machine)))
             (stamp (format #f "~a/runner.version" (machine-root machine)))
             (weights-dir (format #f "~a/weights" (machine-root machine)))
             (runtime (format #f "~a/run" (machine-root machine)))
             (tier (fixture-tier)))
        (parameterize ((model-tiers (list tier))
                       (model-runner-dir runner-dir)
                       (model-runner-stamp stamp)
                       (model-weights-dir weights-dir)
                       (model-runtime-root runtime))
          (assert-equal #:expect '("deepseek")
            #:got (map car (providers-of-config))
            #:name "A machine without the model keeps the config it had")
          (assert-equal #:expect #f
            #:got (assoc "mcpServers" (eca-config))
            #:name "And no MCP server is rendered for it")
          (write-text (format #f "~a/llama-b~a/llama-server"
                              runner-dir (model-runner-version))
                      "#!/bin/sh\nexit 0\n")
          (write-text stamp (model-runner-version))
          (write-text (model-weights-file tier) "weights")
          (write-text (model-weights-stamp tier) (model-tier-digest tier))
          (let* ((providers (providers-of-config))
                 (locals (filter (lambda (row) (string=? (car row) "heks-local"))
                                 providers))
                 (row (and (pair? locals) (cdr (car locals)))))
            (assert-equal #:expect 1
              #:got (length locals)
              #:name "The installed model is one provider, named heks-local")
            (assert-equal #:expect "openai-chat"
              #:got (assoc-ref row "api")
              #:name "It speaks the OpenAI chat API")
            (assert-equal #:expect (format #f "http://127.0.0.1:~a/v1"
                                           (model-default-port))
              #:got (assoc-ref row "url")
              #:name "It names the loopback port the chat exception documents")
            (assert-equal #:expect #f
              #:got (assoc "key" row)
              #:name "It needs no key")
            (assert-true (and (assoc "heks-local" (cdr (assoc "models" row))) #t)
              #:name "And offers the model alias the endpoint publishes"))
          (let* ((servers (cdr (assoc "mcpServers" (eca-config))))
                 (server (and (pair? servers) (cdr (car servers)))))
            (assert-equal #:expect "heks-model"
              #:got (car (car servers))
              #:name "The corpus retrieval is an MCP server named heks-model")
            (assert-equal #:expect "heks-model"
              #:got (assoc-ref server "command")
              #:name "Started by the program that owns the corpus")
            (assert-equal #:expect #("mcp")
              #:got (assoc-ref server "args")
              #:name "As its MCP verb")))))

    (test "The Default Model Is Named And Never Written"
      ;; config.json has no key for a default model, so naming one must not grow
      ;; the file: the parameter is here for the modules that hand a client a
      ;; model to start on, and the file is what the two clients already read.
      (assert-equal #:expect #f
        #:got (eca-default-model)
        #:name "A machine that names no model leaves the choice to ECA")
      (let ((machine (test-machine "eca-default-model")))
        (parameterize ((eca-default-model "deepseek/deepseek-v4-pro")
                       (model-runner-dir (format #f "~a/runner"
                                                 (machine-root machine)))
                       (model-runner-stamp (format #f "~a/stamp"
                                                   (machine-root machine)))
                       (model-weights-dir (format #f "~a/weights"
                                                  (machine-root machine))))
          (assert-equal #:expect '("providers")
            #:got (map car (eca-config))
            #:name "Naming one adds no key to the file"))))

    (test "The Asset Follows The Machine"
      (assert-equal #:expect "eca-cli-linux-amd64.tar.gz"
        #:got (eca-cli-asset "x86_64")
        #:name "An x86_64 machine takes the amd64 build")
      (assert-equal #:expect "eca-cli-linux-aarch64.tar.gz"
        #:got (eca-cli-asset "aarch64")
        #:name "An aarch64 machine takes the aarch64 build"))

    (test "The Editor's Server Is A Release Of Its Own"
      ;; The editor package starts `eca', the ECA *server*; `eca-cli' is the
      ;; terminal client of the same project and answers a different protocol,
      ;; so a client under the server's name is a chat that never opens.  The
      ;; server is pinned as its own release, and its artefact is a zip.
      (let ((release (eca-server-release)))
        (assert-equal #:expect "eca"
          #:got (vendor-release-filename release)
          #:name "The server lands under the name the editor runs")
        (assert-true (not (eq? #f (string-contains (vendor-release-url release)
                                                   ".zip")))
          #:name "Its artefact is the zip the project publishes")
        (assert-equal #:expect 64
          #:got (string-length (vendor-release-digest release))
          #:name "And the record carries the digest the release publishes")
        (assert-true (not (eq? #f (string-contains (vendor-release-url release)
                                                   (eca-server-version))))
          #:name "The URL carries the pinned version")))

    (test "The Migration Clears The Client Link Before The Server Lands"
      ;; `eca' used to be a symlink to the terminal client.  Writing the server
      ;; through that link would replace the client with a different program, so
      ;; the install clears it first - and the client the link pointed at is the
      ;; thing that must still be there afterwards.
      (let* ((root (format #f "/tmp/heks-eca-spec-~a-server" (getpid)))
             (payload (format #f "~a/payload" root))
             (archive (format #f "~a/eca.zip" root))
             (client (format #f "~a/eca-cli" root))
             (link (format #f "~a/eca" root)))
        (ensure-directory-tree! payload)
        (call-with-output-file (format #f "~a/eca" payload)
                               (lambda (port) (display "#!/bin/sh\necho 'eca 0.177.1'\n" port)))
        (chmod (format #f "~a/eca" payload) #o755)
        (unless (zero? (system* "zip" "-q" "-j" archive
                                (format #f "~a/eca" payload)))
          (error "could not build the server zip" archive))
        (call-with-output-file client
                               (lambda (port) (display "the client" port)))
        (symlink "eca-cli" link)
        (install-eca-server
         (vendor-release 'eca-server
                         #:version "0.177.1"
                         #:urls (list (cons "x86_64"
                                            (format #f "file://~a" archive)))
                         #:binary "eca"
                         #:dir root
                         #:current? (lambda () #f)))
        (assert-equal #:expect 'regular
          #:got (stat:type (lstat link))
          #:name "A server file stands where the client link used to be")
        (assert-equal #:expect "the client"
          #:got (call-with-input-file client get-string-all)
          #:name "And the client the link pointed at is untouched")))

    (test "The Key Is Read From The File The Module Names"
      ;; The default command is built from the file, so moving one moves the
      ;; other; a machine that reads the key another way names its own command
      ;; and no file is looked for.
      (assert-true (not (eq? #f (string-contains (eca-key-command)
                                                 (eca-deepseek-key-file))))
        #:name "The default command decrypts the file the module names")
      (parameterize ((eca-deepseek-key-file "/tmp/spec-key.gpg"))
        (assert-true (not (eq? #f (string-contains (eca-key-command)
                                                   "/tmp/spec-key.gpg")))
          #:name "Moving the file moves the command"))
      (parameterize ((eca-deepseek-key-command "${cmd:pass show eca}"))
        (assert-equal #:expect "${cmd:pass show eca}"
          #:got (eca-key-command)
          #:name "A machine with its own command keeps it")))

    (test "An Architecture The Release Publishes No Digest For Is Refused"
      ;; The digest is the reason the field exists; a table with a hole in it
      ;; must not turn into an install nobody checks.
      (assert-equal #:expect 64
        #:got (string-length (eca-server-digest "x86_64"))
        #:name "The published digest is loaded for this machine")
      (assert-error (lambda () (eca-server-digest "riscv64"))
        #:name "An architecture with no published digest is an error"))

    (test "The Release URL Names The Pinned Version"
      (assert-true (not (eq? #f (string-contains (eca-cli-url)
                                                 (eca-cli-version))))
        #:name "The URL carries the pinned version")
      (assert-true (not (eq? #f (string-contains (eca-cli-url)
                                                 (eca-cli-asset-name))))
        #:name "The URL carries the asset this machine installs"))))

(define (spec)
  (veritas-run eca-suite))
