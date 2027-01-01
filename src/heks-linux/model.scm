;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The local model: a runner, the weights it loads, and one endpoint the
;; desktop's assistants reach.
;;
;; ECA talks to DeepSeek and GitHub Copilot - an account, a key, a network.  A
;; machine that wants an answer without any of those needs a model that runs
;; here, and this module is the part that installs it, measures what the machine
;; can hold, and starts the endpoint.
;;
;; @heading Why llama.cpp and not ollama
;;
;; llama.cpp publishes a release tree with no store and no daemon: unpack it,
;; run @command{llama-server}, and the process that answers is the process that
;; was started - there is no background service to keep in step, no model blob
;; store with a layout of its own, and no second thing to update beside the
;; binary.  Its server speaks the OpenAI-compatible HTTP API and, since the
;; server README says so in as many words, listens on a unix socket when
;; @option{--host} is handed a path ending in @file{.sock}.  ollama would be a
;; daemon the desktop asks about instead of a program it starts, a store that
;; copies every model somewhere else, and one more service whose version has to
;; match the client's.  A machine that never runs @code{maak install-model} has
;; none of this, which is the opt-in promise.
;;
;; @heading The pin
;;
;; One tag, two architectures and one SHA-256 each.  The release is a directory
;; of programs and shared libraries rather than one file, and the binary finds
;; its libraries through @code{$ORIGIN}, so the tree is unpacked whole under
;; @file{~/.local/share/heks-linux/model/runner/} and @file{~/.local/bin/llama-server}
;; is a wrapper that execs the real path.
;;
;; The weights are Qwen2.5-Coder-Instruct, Apache-2.0: one GGUF per tier pinned
;; to a repository revision and a SHA-256, fetched into
;; @file{~/.local/share/heks-linux/model/} and stamped beside the file.  Apache-2.0
;; weights come with no key, no account and no click-through, which is the rule
;; the tree's dependency policy states; a tier the machine has no room for is
;; refused with the number before anything is fetched.
;;
;; @heading The endpoint
;;
;; One unix socket at @file{$XDG_RUNTIME_DIR/heks-linux/model.sock}, the way
;; @command{llama-server --host <path>.sock} listens on it.  A port on the
;; loopback interface is one more thing another account on the machine can
;; reach; the session's runtime directory is private to the account, dies at
;; logout, and is created @code{0700} with the socket created under the
;; account's own umask @code{0077}.  @option{--port} stays for a client that
;; cannot be given a socket URL; it binds @code{127.0.0.1} only and is not the
;; default.
;;
;; Nothing here starts at login: @code{heks-model serve} starts the endpoint and
;; a machine that wants it up before it asks enables a service of its own.

;;; Code:

(define-module (heks-linux model)
  #:declarative? #t
  #:re-export (corpus-news-releases
               corpus-max-file-bytes)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux model corpus)
  #:use-module (heks-linux model eval)
  #:use-module (heks-linux model eval-cases)
  #:use-module (heks-linux model retrieval)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (heks-linux versions)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (model-tier
            model-tier?
            model-tier-name
            model-tier-model
            model-tier-weights
            model-tier-quant
            model-tier-disk-gb
            model-tier-ram-gb
            model-tier-gpu-gb
            model-tier-url
            model-tier-digest
            model-tier-bytes
            model-tiers
            model-tier-named
            model-weights-file
            model-weights-stamp
            model-weights-current?
            model-weights-present
            model-weights-dir
            model-weights-release
            model-installed-tier
            model-installed?
            model-adapter
            install-model-weights
            model-desktop-entry
            model-desktop-entry-filename
            model-desktop-entry-dir
            model-desktop-icon
            model-desktop-icon-dir
            model-desktop-icon-path
            model-desktop-icon-svg
            install-model-desktop
            model-server-log
            model-start-timeout-seconds
            model-endpoint-running?
            model-runner-version
            model-runner-url
            model-runner-urls
            model-runner-digest
            model-runner-digests
            model-runner-dir
            model-runner-stamp
            model-runner-tree
            model-runner-binary-path
            model-runner-wrapper-path
            model-runner-wrapper-script
            model-runner-release
            model-runner-current?
            install-model-runner
            model-bin-dir
            model-script-filename
            model-config
            model-memory-probe
            model-gpu-probe
            model-free-probe
            model-memory-kb
            model-gpus
            model-gpu-memory-gb
            model-free-bytes
            model-recommended-tier
            model-doctor-report
            model-doctor-lines
            model-doctor-json
            model-runtime-root
            model-runtime-dir
            model-socket-path
            ensure-model-runtime-dir!
            model-serve-umask
            model-serve-argv
            model-serve
            model-default-port
            model-main
            install-model-config
            install-model))

(define s
  (scriba-auto-logger))

;; --- Where the model's own files live ---

(define (model-home)
  "Return the home directory the model's files are placed under."
  (or (getenv "HOME") "/tmp"))

(define (model-data-dir)
  "Return the directory the model's weights and runner live in.

Under @env{XDG_DATA_HOME}, defaulting to
@file{~/.local/share/heks-linux/model} - the one directory removing the model
empties."
  (format #f "~a/heks-linux/model"
          (xdg-directory "XDG_DATA_HOME"
                         (format #f "~a/.local/share" (model-home)))))

(define (model-state-dir)
  "Return the directory the model keeps its stamps in.

Under @env{XDG_STATE_HOME}, defaulting to
@file{~/.local/state/heks-linux/model}: state rather than configuration, so
deleting a stamp makes the next task re-fetch what it names and nothing else
reads it."
  (format #f "~a/heks-linux/model"
          (xdg-directory "XDG_STATE_HOME"
                         (format #f "~a/.local/state" (model-home)))))

;; The directory the weights are fetched into.  A parameter so a case can point
;; it at a scratch tree and ask what a machine with none installed answers.
(define model-weights-dir
  (make-parameter (model-data-dir)))

;; Where the programs this module installs land: `llama-server' is the runner's
;; wrapper and `heks-model' is the command a person types.
(define model-bin-dir
  (make-parameter (format #f "~a/.local/bin" (model-home))))

(define model-script-filename
  (make-parameter "heks-model"))

(define (model-data-share-dir)
  "Return the XDG data directory the desktop entry and the icon live under."
  (xdg-directory "XDG_DATA_HOME"
                 (format #f "~a/.local/share" (model-home))))

;; An adapter the second gear (#82) would produce: #f is a machine that tunes
;; nothing, which is the state of every machine until the eval says tuning pays.
(define model-adapter
  (make-parameter #f))

;; --- The desktop entry and its icon ---

(define model-desktop-entry-filename
  (make-parameter "heks-model.desktop"))

(define model-desktop-entry-dir
  (make-parameter (format #f "~a/applications" (model-data-share-dir))))

(define model-desktop-icon
  (make-parameter "heks-model"))

(define model-desktop-icon-dir
  (make-parameter
   (format #f "~a/icons/hicolor/scalable/apps" (model-data-share-dir))))

(define (model-desktop-icon-path)
  "Return the path the model's icon is written to, in the theme the session reads."
  (format #f "~a/~a.svg" (model-desktop-icon-dir) (model-desktop-icon)))

(define (model-desktop-icon-svg)
  "Return the icon the desktop entry wears: a prompt with an answer in it."
  (string-append
   "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 64 64\" "
   "width=\"64\" height=\"64\">\n"
   "  <rect x=\"4\" y=\"8\" width=\"56\" height=\"40\" rx=\"6\" "
   "fill=\"#2e3440\"/>\n"
   "  <path d=\"M16 24h32M16 32h24\" stroke=\"#88c0d0\" stroke-width=\"4\" "
   "stroke-linecap=\"round\"/>\n"
   "  <path d=\"M24 48l8 10 8-10z\" fill=\"#2e3440\"/>\n"
   "</svg>\n"))

(define (model-desktop-entry)
  "Return the desktop entry that puts *Ask the local model* in the launcher.

It runs the same command the ask key runs - @command{heks-model ask --prompt} -
and is written only where the weights were installed: an entry that opens a
prompt for weights that are not there is a menu item that apologises.

@example
(model-desktop-entry)
@end example"
  (string-append
   "[Desktop Entry]\n"
   "Type=Application\n"
   "Name=Ask the local model\n"
   "Comment=Ask the local model about this machine and this tree\n"
   "Exec=heks-model ask --prompt\n"
   (format #f "Icon=~a\n" (model-desktop-icon))
   "Terminal=false\n"
   ;; One main category, because a second is a menu entry drawn twice.
   "Categories=Development;\n"))

(define (install-model-desktop)
  "Write the desktop entry and its icon into the XDG menu and theme.

Written every time the weights are installed, because a person who deleted the
entry wants it back without a second four-gigabyte download."
  (install-config-file! #:name (model-desktop-entry-filename)
                        #:dir (model-desktop-entry-dir)
                        #:contents (model-desktop-entry)
                        #:perms 420)
  (install-config-file! #:name (format #f "~a.svg" (model-desktop-icon))
                        #:dir (model-desktop-icon-dir)
                        #:contents (model-desktop-icon-svg)
                        #:perms 420)
  (log-success s "Installed the Ask the local model desktop entry"))

;; --- The tiers ---

(define-record-type <model-tier>
  (%model-tier name model weights quant disk-gb ram-gb gpu-gb url digest bytes)
  model-tier?
  (name model-tier-name)
  (model model-tier-model)
  (weights model-tier-weights)
  (quant model-tier-quant)
  (disk-gb model-tier-disk-gb)
  (ram-gb model-tier-ram-gb)
  (gpu-gb model-tier-gpu-gb)
  (url model-tier-url)
  (digest model-tier-digest)
  (bytes model-tier-bytes))

(define* (model-tier name model #:key weights (quant "Q4_K_M") disk-gb
                     ram-gb (gpu-gb #f) url digest bytes)
  "Declare one tier of the model family.

@var{name} is the symbol a machine and @command{heks-model doctor} call it,
@var{model} is the family member the tier loads, @var{weights} the file name it
is fetched as, @var{url} the pinned address of that file and @var{digest} the
SHA-256 it must have, @var{bytes} its size, and @var{disk-gb}, @var{ram-gb} and
@var{gpu-gb} say what it costs: disk, memory, and a GPU with that much memory
where one is needed.

@example
(model-tier 'small \"Qwen2.5-Coder-3B-Instruct\"
            #:weights \"qwen2.5-coder-3b-instruct-q4_k_m.gguf\"
            #:url \"https://example.org/qwen2.5-coder-3b-instruct-q4_k_m.gguf\"
            #:digest \"...64 hex characters...\"
            #:disk-gb 2 #:ram-gb 8)
@end example"
  (unless (and (symbol? name) (string? model) (string? weights))
    (error "model-tier: a tier needs a name, a model and a weights file:" name))
  (unless (and (string? url) (string? digest) (= 64 (string-length digest)))
    (error "model-tier: a tier needs a pinned URL and its SHA-256:" name))
  (%model-tier name model weights quant disk-gb ram-gb gpu-gb url digest
               (or bytes 0)))

;; The tiers a machine can ask for, as a parameter so a case hands the doctor
;; and the installer a fixture tier of its own instead of four gigabytes.
;; Qwen2.5-Coder-Instruct is Apache-2.0 - no key, no account, no click-through.
;; Each URL names a repository revision, not `main', so two machines that ran
;; the task on different days fetch the same bytes.
(define model-tiers
  (make-parameter
   (list (model-tier 'small "Qwen2.5-Coder-3B-Instruct"
                     #:weights "qwen2.5-coder-3b-instruct-q4_k_m.gguf"
                     #:quant "Q4_K_M" #:disk-gb 2 #:ram-gb 8
                     #:url
                     (string-append
                      "https://huggingface.co/Qwen/Qwen2.5-Coder-3B-Instruct-GGUF"
                      "/resolve/f74adce6aa16316c625447af059dbebe4983757c/"
                      "qwen2.5-coder-3b-instruct-q4_k_m.gguf")
                     #:digest
                     "724fb256bec1ff062b2f65e4569e871ad2e95ab2a3989723d1769c54294730b7"
                     #:bytes 2104932800)
         (model-tier 'default "Qwen2.5-Coder-7B-Instruct"
                     #:weights "qwen2.5-coder-7b-instruct-q4_k_m.gguf"
                     #:quant "Q4_K_M" #:disk-gb 4.5 #:ram-gb 16 #:gpu-gb 6
                     #:url
                     (string-append
                      "https://huggingface.co/Qwen/Qwen2.5-Coder-7B-Instruct-GGUF"
                      "/resolve/13fb94bfda8c8cf22497dc57b78f391a9acb426a/"
                      "qwen2.5-coder-7b-instruct-q4_k_m.gguf")
                     #:digest
                     "509287f78cb4d4cf6b3843734733b914b2c158e43e22a7f4bf5e963800894d3c"
                     #:bytes 4683073536)
         (model-tier 'large "Qwen2.5-Coder-14B-Instruct"
                     #:weights "qwen2.5-coder-14b-instruct-q4_k_m.gguf"
                     #:quant "Q4_K_M" #:disk-gb 9 #:ram-gb 16 #:gpu-gb 12
                     #:url
                     (string-append
                      "https://huggingface.co/Qwen/Qwen2.5-Coder-14B-Instruct-GGUF"
                      "/resolve/d0a692ef765eefbf2fabb130b3cb2e8917e3d225/"
                      "qwen2.5-coder-14b-instruct-q4_k_m.gguf")
                     #:digest
                     "c1e659736d89ac1065fb495330fb824d94001974a4bfa78e7270e43476a8d940"
                     #:bytes 8988110272))))

(define (model-tier-named name)
  "Return the tier called @var{name}, or @code{#f}."
  (find (lambda (tier) (eq? name (model-tier-name tier))) (model-tiers)))

(define (model-weights-file tier)
  "Return the path the weights of @var{tier} live at."
  (format #f "~a/~a" (model-weights-dir) (model-tier-weights tier)))

(define (model-weights-stamp tier)
  "Return the stamp that records the digest @var{tier}'s file was checked against.

It lives beside the file, the shape the Unsloth AppImage's stamp has: a file
somebody deleted makes the next install fetch again, and a wrong digest in the
stamp makes the file count as absent without reading four gigabytes."
  (format #f "~a.version" (model-weights-file tier)))

(define (model-weights-current? tier)
  "Return @code{#t} when @var{tier}'s weights are on disk at the pinned digest.

Both halves are needed: the file can be deleted by a cleanup that leaves the
stamp, and the stamp can name a digest a replaced file no longer has."
  (let ((file (model-weights-file tier))
        (stamp (model-weights-stamp tier)))
    (and (file-exists? file)
      (file-exists? stamp)
      (string=? (string-trim-both (call-with-input-file stamp get-string-all))
                (model-tier-digest tier)))))

(define (write-model-weights-stamp tier)
  "Record the digest @var{tier}'s file was verified against."
  (let ((stamp (model-weights-stamp tier)))
    (ensure-directory-tree! (dirname stamp))
    (call-with-output-file stamp
                           (lambda (port) (display (model-tier-digest tier) port)))))

(define (model-weights-present)
  "Return the names of the GGUF files this machine already has."
  (if (file-exists? (model-weights-dir))
    (filter (lambda (name) (string-suffix-ci? ".gguf" name))
            (scandir (model-weights-dir)
                     (lambda (name) (not (member name '("." ".."))))))
    '()))

;; --- The runner: llama.cpp, pinned ---

;; The llama.cpp release tag the pin names, read from the catalog.  The URL and
;; the digests are the rest of the pin.  The releases are tagged with the build
;; number, which the URL spells with a `b' in front of it.
(define model-runner-version
  (make-parameter (version-of 'model-runner)))

(define (model-runner-asset machine)
  "Return the llama.cpp asset file this architecture takes.

Upstream spells the two architectures @code{x64} and @code{arm64}; an
architecture the release publishes nothing for raises here rather than reaching
@command{curl} as a URL nobody serves."
  (format #f "llama-b~a-bin-ubuntu-~a.tar.gz"
          (model-runner-version)
          (let ((architecture (vendor-architecture machine)))
            (cond
              [(string=? architecture "x86_64") "x64"]
              [(string=? architecture "aarch64") "arm64"]
              [else (error "model-runner-asset: no llama.cpp release for"
                           machine)]))))

(define (model-runner-url machine)
  "Return the URL the llama.cpp release publishes @var{machine}'s asset under.

@example
(model-runner-url \"x86_64\")
@end example"
  (format #f
          "https://github.com/ggml-org/llama.cpp/releases/download/b~a/~a"
          (model-runner-version)
          (model-runner-asset machine)))

(define (model-runner-urls)
  "Return the architecture-to-URL table of the pinned runner release."
  (map (lambda (machine) (cons machine (model-runner-url machine)))
       '("x86_64" "aarch64")))

;; One SHA-256 per architecture, as the release publishes them.  A record
;; carries one, so the release is built with the digest this machine's artefact
;; has, and an architecture the table does not name is an error.
(define model-runner-digests
  (make-parameter
   '(("x86_64" . "faa70f6bcc7fbe3c4682aa8a584fe9a5d77d3f43d37617eb3d7c8652f7d423a3")
     ("aarch64" .
      "6fc2caa1d8289c32a6ff44dc546b7a1303665b187116af87b972335fd0043889"))))

(define* (model-runner-digest #:optional (machine (vendor-machine)))
  "Return the SHA-256 the pinned asset for @var{machine} must have."
  (let ((entry (assoc (vendor-architecture machine) (model-runner-digests))))
    (or (and entry (cdr entry))
      (error "model-runner-digest: no published digest for:" machine))))

(define model-runner-dir
  (make-parameter (format #f "~a/runner" (model-data-dir))))

(define model-runner-stamp
  (make-parameter (format #f "~a/runner.version" (model-state-dir))))

(define (model-runner-tree)
  "Return the directory the pinned llama.cpp tree is unpacked into."
  (format #f "~a/llama-b~a" (model-runner-dir) (model-runner-version)))

(define (model-runner-binary-path)
  "Return the path of the llama.cpp server binary inside its tree."
  (format #f "~a/llama-server" (model-runner-tree)))

(define (model-runner-wrapper-path)
  "Return the path of the program on @env{PATH} that runs the runner.

It is a wrapper and not a link: llama.cpp finds its shared libraries through
@code{$ORIGIN}, which is the directory of the path that was exec'd, so a symlink
from @file{~/.local/bin} would look for the libraries in @file{~/.local/bin}."
  (format #f "~a/llama-server" (model-bin-dir)))

(define (model-runner-wrapper-script)
  "Return the wrapper @file{~/.local/bin/llama-server} that runs the real binary.

@example
(model-runner-wrapper-script)
@end example"
  (string-append
   "#!/bin/sh\n"
   "# auto-generated by heks-linux, DO NOT EDIT!\n"
   "# The libraries live beside the binary and it finds them through $ORIGIN,\n"
   "# so this execs the real path rather than a link from the PATH directory.\n"
   "exec " (shell-single-quote (model-runner-binary-path)) " \"$@\"\n"))

(define (model-runner-current?)
  "Return @code{#t} when the runner on disk is the pinned release.

Both halves are needed: the tree can be deleted by a cleanup that leaves the
stamp, and the stamp can name a build the tree is not.  Asking the binary its
version is not done here: the build number it prints is not the tag this pin
names, and a stamp beside the tree is the record of what was unpacked."
  (let ((stamp (model-runner-stamp)))
    (and (file-exists? (model-runner-binary-path))
      (file-exists? stamp)
      (string=? (string-trim-both
                 (call-with-input-file stamp get-string-all))
                (model-runner-version)))))

(define (write-model-runner-stamp)
  "Record the runner build now on disk, so the next install can skip the fetch."
  (let ((stamp (model-runner-stamp)))
    (ensure-directory-tree! (dirname stamp))
    (call-with-output-file stamp
                           (lambda (port) (display (model-runner-version) port)))))

(define (model-runner-release)
  "Return the pinned llama.cpp server as a vendor release.

The tree is placed whole (@code{#:tree?}) because the binary finds its libraries
through @code{$ORIGIN}, and the digest is this machine's artefact's.

@example
(vendor-release-version (model-runner-release))
@end example"
  (let ((tree (format #f "llama-b~a/llama-server" (model-runner-version))))
    (vendor-release 'llama-server
                    #:version (model-runner-version)
                    #:urls (model-runner-urls)
                    #:binary tree
                    #:dir (model-runner-dir)
                    #:filename tree
                    #:digest (model-runner-digest)
                    #:tree? #t
                    #:current? model-runner-current?)))

(define (install-model-runner)
  "Install the pinned llama.cpp runner, unless the machine already has it.

The download is the one thing this module fetches; a machine at the pin fetches
nothing and is left with its wrapper rewritten if it was missing."
  (log-info s "Installing the local model runner")
  (let ((path (install-vendor-release (model-runner-release))))
    (write-model-runner-stamp)
    (install-config-file! #:name "llama-server"
                          #:dir (model-bin-dir)
                          #:contents (model-runner-wrapper-script)
                          #:perms 493)
    (log-success s "Installed llama-server b~a" (model-runner-version))
    path))

;; --- What the machine can hold ---

;; The probes are parameters rather than calls: a case asks the doctor what a
;; machine with 8 GB of RAM and no GPU gets without owning such a machine, and
;; `heks-model doctor --json' is the same answer rendered for a script.
(define model-memory-probe
  (make-parameter
   (lambda ()
     (catch #t
            (lambda ()
              (call-with-input-file "/proc/meminfo"
                                    (lambda (port)
                                      (let loop ((line (get-line port)))
                                        (cond
                                          [(eof-object? line) #f]
                                          [(string-prefix? "MemTotal:" line)
                                           (let ((parts (string-tokenize line)))
                                             (and (pair? (cdr parts))
                                               (string->number (cadr parts))))]
                                          [else (loop (get-line port))])))))
            (lambda _ #f)))))

(define model-gpu-probe
  (make-parameter
   (lambda ()
     (let ((nvidia (command-lines
                    '("nvidia-smi" "--query-gpu=name,memory.total"
                      "--format=csv,noheader,nounits"))))
       (if (pair? nvidia)
         (filter-map
          (lambda (line)
            (let ((fields (map string-trim-both (string-split line #\,))))
              (and (pair? fields)
                (list (cons 'name (car fields))
                      (cons 'memory-gb
                            (and (pair? (cdr fields))
                              (let ((mb (string->number (cadr fields))))
                                (and mb (quotient mb 1024)))))))))
          nvidia)
         (filter-map
          (lambda (line)
            (and (or (string-contains line "VGA compatible controller")
                   (string-contains line "3D controller")
                   (string-contains line "Display controller"))
              (let ((at (string-contains line "controller: ")))
                (list (cons 'name
                            (if at
                              (substring line (+ at 12))
                              line))
                      (cons 'memory-gb #f)))))
          (command-lines '("lspci"))))))))

(define (disk-free-bytes path)
  "Return the bytes available under @var{path}, or @code{#f}.

@command{df -Pk} is asked rather than a binding: Guile carries no
@code{statvfs}, and the question is one line of output."
  (catch #t
         (lambda ()
           (let ((existing
                  (let loop ((candidate path))
                    (cond
                      [(file-exists? candidate) candidate]
                      [(string=? candidate "/") "/"]
                      [else (loop (dirname candidate))]))))
             (let ((result (command-capture (list "df" "-Pk" "--" existing))))
               (and (zero? (car result))
                 (let ((row (find (lambda (line)
                                    (and (not (string-null? line))
                                      (not (string-prefix? "Filesystem" line))))
                                  (string-split (cdr result) #\newline))))
                   (and row
                     (let ((fields (string-tokenize row)))
                       (and (>= (length fields) 4)
                         (let ((kb (string->number (list-ref fields 3))))
                           (and kb (* kb 1024)))))))))))
         (lambda _ #f)))

(define model-free-probe
  (make-parameter (lambda () (disk-free-bytes (model-data-dir)))))

(define (model-memory-kb)
  "Return this machine's RAM in kB, or @code{#f} when it cannot be read."
  ((model-memory-probe)))

(define (model-gpus)
  "Return this machine's GPUs, as alists of their name and memory."
  ((model-gpu-probe)))

(define (model-gpu-memory-gb gpus)
  "Return the largest GPU memory @var{gpus} reports, or @code{#f}.

A GPU whose memory could not be read does not count toward a tier that needs a
named amount of VRAM: the doctor promises what it measured."
  (let ((known (delete #f (map (lambda (gpu) (assoc-ref gpu 'memory-gb)) gpus))))
    (and (pair? known) (apply max known))))

(define (model-free-bytes)
  "Return the bytes available for the weights, or @code{#f}."
  ((model-free-probe)))

(define* (model-recommended-tier
          #:optional (memory-kb (or (model-memory-kb) 0)) (gpus (model-gpus)))
  "Return the tier this machine's RAM and GPU can hold, or @code{#f}.

@var{memory-kb} and @var{gpus} default to what the probes measured; a case hands
them the answer it is asking about."
  (let ((ram-gb (/ memory-kb 1048576.0))
        (vram-gb (model-gpu-memory-gb gpus)))
    (cond
      [(and vram-gb (>= vram-gb 12)) 'large]
      [(or (>= ram-gb 16) (and vram-gb (>= vram-gb 6))) 'default]
      [(>= ram-gb 8) 'small]
      [else #f])))

(define (model-installed-tier)
  "Return the tier whose weights this machine has, or @code{#f}.

The recommended tier is asked first, so a machine holding two tiers loads the
one it can run fastest; any other installed tier is the fallback, which is what
a machine that ran @code{maak install-model-weights -- --tier large} asked for."
  (let* ((recommended-name (model-recommended-tier))
         (recommended (and recommended-name
                        (model-tier-named recommended-name))))
    (or (and recommended (model-weights-current? recommended) recommended)
      (find model-weights-current? (model-tiers)))))

(define (model-installed?)
  "Return @code{#t} when this machine has both the runner and a tier's weights.

That pair is what the desktop entry, the welcome row and @file{heks-describe}
mean by \"the model is installed\": a runner with no weights answers with no model
loaded, and a prompt that opens for it is a menu item that apologises."
  (and (model-runner-current?) (model-installed-tier) #t))

(define (model-weights-release tier)
  "Return the weights of @var{tier} as a vendor release.

The URL is the same for both architectures - a GGUF is neither - and the record
carries the tier's own SHA-256, so the archive is checked before it reaches
@code{model-weights-file}'s path."
  (vendor-release 'model-weights
                  #:version (format #f "~a-~a"
                                    (model-tier-model tier)
                                    (model-tier-quant tier))
                  #:urls (list (cons "x86_64" (model-tier-url tier))
                               (cons "aarch64" (model-tier-url tier)))
                  #:binary (model-tier-weights tier)
                  #:dir (model-weights-dir)
                  #:filename (model-tier-weights tier)
                  #:digest (model-tier-digest tier)
                  #:archive? #f
                  #:current? (lambda () (model-weights-current? tier))))

(define (install-model-weights . args)
  "Install the weights of one tier, pinned and digest-checked.

@var{args} is a tier name - @code{small}, @code{default} or @code{large} - or
nothing, which takes the tier this machine's RAM and GPU can hold.  A machine
with no room is told so, with the number, before anything is fetched, and a
machine already at the pinned digest fetches nothing.

@example
(install-model-weights \"default\")
@end example"
  (let* ((named (and (pair? args) (not (string-null? (car args))) (car args)))
         (tier-name (if named
                      (string->symbol named)
                      (model-recommended-tier)))
         (tier (and tier-name (model-tier-named tier-name))))
    (unless tier
      (error "install-model-weights: no tier to install:" (or named "none fits")))
    (let* ((bytes (model-tier-bytes tier))
           (free (model-free-bytes))
           (file (model-weights-file tier)))
      (when (and free (< free bytes))
        (error (string-append
                (format #f "install-model-weights: not enough room: ~a needs ~,1f GB"
                        (symbol->string (model-tier-name tier))
                        (/ bytes (expt 1024 3)))
                (format #f " and this machine has ~,1f GB free"
                        (/ free (expt 1024 3))))))
      (if (model-weights-current? tier)
        (begin
          (log-info s "~a weights are already installed" (model-tier-weights tier))
          (install-model-desktop)
          file)
        (let ((path (install-vendor-release (model-weights-release tier))))
          (chmod path #o644)
          (write-model-weights-stamp tier)
          (install-model-desktop)
          (log-success s "Installed weights ~a" (model-tier-weights tier))
          path)))))

(define* (model-doctor-report #:key tier)
  "Return what this machine can run, as an alist.

The probes are read once, so the report is one answer and every printer - the
lines a person reads and the JSON a script reads - is a view of it.  @var{tier},
when given as a symbol, is the tier the report speaks about instead of the one
the machine recommends; it is still reported beside what the machine recommended.

@example
(assoc-ref (model-doctor-report) 'tier)
@end example"
  (let* ((memory-kb (or (model-memory-kb) 0))
         (gpus (model-gpus))
         (recommended-name (model-recommended-tier memory-kb gpus))
         (chosen-name (or tier recommended-name))
         (chosen (and chosen-name (model-tier-named chosen-name)))
         (free (or (model-free-bytes) 0))
         (socket (model-socket-path)))
    `((runner . ((installed unquote (model-runner-current?))
                 (version unquote (model-runner-version))
                 (path unquote (model-runner-wrapper-path))))
      (machine . ((memory-gb unquote
                             (inexact->exact (round (/ memory-kb 1048576))))
                  (gpus unquote
                        (map (lambda (gpu)
                               `((name unquote (assoc-ref gpu 'name))
                                 (memory-gb unquote
                                            (assoc-ref gpu 'memory-gb))))
                             gpus))
                  (free-gb unquote
                           (inexact->exact (round (/ free (expt 1024 3)))))))
      (weights . ((installed unquote (model-weights-present))))
      (corpus unquote (corpus-state))
      (tier unquote
            (if chosen
              `((recommended unquote
                             (and recommended-name
                               (symbol->string recommended-name)))
                (chosen unquote (symbol->string (model-tier-name chosen)))
                (fits unquote (and recommended-name
                                (eq? chosen-name recommended-name)))
                (model unquote (model-tier-model chosen))
                (quant unquote (model-tier-quant chosen))
                (disk-gb unquote (model-tier-disk-gb chosen))
                (weights unquote (model-tier-weights chosen))
                (installed unquote (model-weights-current? chosen)))
              '((recommended . #f)
                (chosen . #f)
                (fits . #f))))
      (socket . ((path unquote socket)
                 (running unquote (file-exists? socket)))))))

(define (model-corpus-line corpus)
  "Return the corpus line of the doctor for @var{corpus}, a @code{corpus-state} alist."
  (let ((built (assoc-ref corpus 'built))
        (stale (assoc-ref corpus 'stale)))
    (cond
      [(not built) "not built - run: heks-model index"]
      [(null? stale) (format #f "built ~a" built)]
      [else
        (format #f "built ~a - stale: ~a (run heks-model index)"
                built
                (string-join stale ", "))])))

(define (model-doctor-lines report)
  "Return @var{report} as the lines @command{heks-model doctor} prints.

A machine that cannot run a model gets one line and no report: the answer is
\"this machine cannot run a model, because\", not a table a reader has to
interpret to find that out.  A machine that can gets the tier it recommends,
the command that installs it, and - where an override names a tier the machine
did not recommend - a line saying so."
  (let* ((machine (assoc-ref report 'machine))
         (memory-gb (assoc-ref machine 'memory-gb))
         (gpus (assoc-ref machine 'gpus))
         (free-gb (assoc-ref machine 'free-gb))
         (runner (assoc-ref report 'runner))
         (tier (assoc-ref report 'tier))
         (recommended (assoc-ref tier 'recommended))
         (chosen (assoc-ref tier 'chosen))
         (socket (assoc-ref report 'socket)))
    (if chosen
      (append
       (list
        (format #f "runner   ~a"
                (if (assoc-ref runner 'installed)
                  (format #f "llama-server b~a at ~a"
                          (assoc-ref runner 'version)
                          (assoc-ref runner 'path))
                  "not installed - run: maak install-model"))
        (format #f "machine  ~a GB RAM, ~a, ~a GB free"
                memory-gb
                (if (null? gpus)
                  "no GPU"
                  (format #f "GPU: ~a"
                          (string-join
                           (map (lambda (gpu) (assoc-ref gpu 'name)) gpus)
                           ", ")))
                free-gb)
        (format #f "tier     ~a - ~a ~a, about ~a GB (the pinned runner is the CPU build)"
                chosen
                (assoc-ref tier 'model)
                (assoc-ref tier 'quant)
                (assoc-ref tier 'disk-gb))
        (format #f "weights  ~a"
                (if (assoc-ref tier 'installed)
                  (format #f "installed (~a)" (assoc-ref tier 'weights))
                  (format #f
                          "none installed - run: maak install-model-weights -- --tier ~a"
                          chosen)))
        (format #f "corpus   ~a" (model-corpus-line
                                  (assoc-ref report 'corpus)))
        (format #f "socket   ~a (~a)"
                (assoc-ref socket 'path)
                (if (assoc-ref socket 'running) "running" "not running")))
       (cond
         [(eq? (assoc-ref tier 'fits) #t) '()]
         [recommended
           (list (format #f "note     this machine's RAM and GPU suggest ~a"
                         recommended))]
         [else
           (list "note     this machine's RAM and GPU can hold no tier")]))
      (list (string-append
             (format #f "heks-model: this machine cannot run a local model: ~a GB of RAM"
                     memory-gb)
             (format #f ", the smallest tier needs ~a GB"
                     (model-tier-ram-gb (model-tier-named 'small))))))))

(define* (model-doctor-json #:optional (report (model-doctor-report)))
  "Return @var{report} as JSON text."
  (to-json report #:pretty? #t))

;; --- The endpoint ---

;; The directory under the session's runtime directory that holds the socket.
;; #f means "ask the environment", so a case that moves the runtime directory
;; moves the socket with it.
(define model-runtime-root
  (make-parameter #f))

(define (runtime-root)
  "Return the session's runtime directory."
  (or (model-runtime-root)
    (let ((value (getenv "XDG_RUNTIME_DIR")))
      (and value (not (string=? value "")) value))
    (format #f "/run/user/~a" (getuid))))

(define (model-runtime-dir)
  "Return the directory the socket lives in, private to the account."
  (format #f "~a/heks-linux" (runtime-root)))

(define (model-socket-path)
  "Return the path of the unix socket the endpoint listens on.

@example
(model-socket-path)
@result{} \"/run/user/1000/heks-linux/model.sock\"
@end example"
  (format #f "~a/model.sock" (model-runtime-dir)))

;; The socket is created under the account's own umask, so the mode it is born
;; with is 0600: anyone who can open it has the whole API, as llama.cpp's own
;; README says, and the directory is the access control.  A parameter so the
;; case that measures the mode asks about the same number the runner is started
;; under.
(define model-serve-umask
  (make-parameter #o077))

(define (ensure-model-runtime-dir!)
  "Create the socket's directory @code{0700} and return it.

@code{mkdir} alone honors the process umask, which a shell may have set to 022;
the mode is set explicitly because the directory is what keeps another account
from opening the socket."
  (let ((directory (model-runtime-dir)))
    (ensure-directory-tree! directory)
    (chmod directory #o700)
    directory))

(define model-default-port
  (make-parameter 8080))

(define* (model-serve-argv #:key (socket (model-socket-path)) (port #f)
                           (model #f) (runner (model-runner-wrapper-path)))
  "Return the argv that starts the local endpoint.

By default llama.cpp is handed the unix socket and nothing else.  @var{port} is
the documented exception for a client that cannot be given a socket URL: it
binds @code{127.0.0.1} only, and the docs say why it is not the default.
@var{model} is a weights file to load; with none the runner answers
@code{/v1/models} with an empty list rather than failing to start.

@example
(model-serve-argv)
@result{} (\"/home/me/.local/bin/llama-server\"
             \"--host\" \"/run/user/1000/heks-linux/model.sock\")
@end example"
  (append (list runner)
          (if port
            (list "--host" "127.0.0.1" "--port" (format #f "~a" port))
            (list "--host" socket))
          (if model
            (list "--model" model "--alias" "heks-local")
            '())))

(define* (model-serve #:key (port #f))
  "Start the endpoint and return the runner's exit status.

The socket's directory is made @code{0700} and the runner starts under umask
@code{0077}, so the socket it creates is @code{0600}.  The weights of the tier
this machine can hold are loaded when they are there; a machine without them
still gets the endpoint, answering with no model loaded rather than crashing.

Nothing starts this at login: a machine that wants it up before it asks runs
this or enables a service of its own."
  (ensure-model-runtime-dir!)
  (umask (model-serve-umask))
  (let* ((tier (model-installed-tier))
         (model (and tier (model-weights-file tier))))
    (unless model
      (log-warning s
                   "No weights in ~a: the endpoint answers with no model loaded"
                   (model-weights-dir)))
    (command-run (model-serve-argv #:port port #:model model))))

;; --- The program ---

(define (model-usage port)
  "Print @command{heks-model}'s usage to @var{port}."
  (format port "heks-model ask [--show-context] [--json] [--prompt] \"QUESTION\"\n")
  (format port "heks-model doctor [--json] [--tier TIER]\n")
  (format port "heks-model eval [--report] [--model NAME]\n")
  (format port "heks-model index [--force]\n")
  (format port "heks-model mcp\n")
  (format port "heks-model serve [--port [PORT]]\n")
  (format port "The tiers are: ~a~%"
          (string-join (map (lambda (tier)
                              (symbol->string (model-tier-name tier)))
                            (model-tiers))
                       ", ")))

(define (model-argument-tier arguments)
  "Return the tier name @var{arguments} ask the doctor about, or @code{#f}."
  (let loop ((rest arguments))
    (cond
      [(null? rest) #f]
      [(string=? (car rest) "--tier") (and (pair? (cdr rest)) (cadr rest))]
      [else (loop (cdr rest))])))

(define (model-argument-port arguments)
  "Return the port @var{arguments} ask to serve on, or @code{#f}.

@option{--port} with no number means the default, so
@code{heks-model serve --port} is the documented fallback written the way a
person types it."
  (let loop ((rest arguments) (port #f))
    (cond
      [(null? rest) port]
      [(string=? (car rest) "--port")
       (let ((next (and (pair? (cdr rest)) (cadr rest))))
         (if (and next (string->number next))
           (loop (cddr rest) (string->number next))
           (loop (cdr rest) (model-default-port))))]
      [else (loop (cdr rest) port)])))

;; --- Starting the endpoint for one question ---

(define model-start-timeout-seconds
  ;; A 7B or 14B GGUF on CPU takes a minute or more to load before the socket
  ;; appears; ask starts the endpoint for one question, so it waits for the
  ;; load rather than giving up on a machine that is doing the work.
  (make-parameter 180))

(define (model-server-log)
  "Return the file the endpoint's own output goes to when ask starts it."
  (format #f "~a/server.log" (model-state-dir)))

(define (model-endpoint-running?)
  "Return @code{#t} when the session's socket is there."
  (file-exists? (model-socket-path)))

(define (model-process-alive? pid)
  "Return @code{#t} when @var{pid} is a process this machine still has."
  (catch #t (lambda () (kill pid 0) #t) (lambda _ #f)))

(define (model-start-server)
  "Start the endpoint in its own session and return its pid, or @code{#f}.

The argv is the one @code{heks-model serve} renders, started through a constant
shell line that hands the words over as arguments - nothing here is pasted into
a shell string.  The log goes to @code{model-server-log} so a failure to come
up has somewhere to be read."
  (let* ((log (model-server-log))
         (tier (model-installed-tier))
         (argv (model-serve-argv #:model (and tier (model-weights-file tier))))
         (script
          "umask 077; log=\"$1\"; shift; exec setsid \"$@\" >\"$log\" 2>&1 & echo $!"))
    ;; The socket lives in a directory this module makes 0700 and the runner
    ;; starts under umask 0077, exactly as `heks-model serve` starts it: the
    ;; endpoint ask brings up is as private as the one a person brings up.
    (ensure-model-runtime-dir!)
    (ensure-directory-tree! (dirname log))
    (let ((result (command-capture
                   (append (list "sh" "-c" script "heks" log) argv))))
      (and (zero? (car result))
        (string->number (string-trim-both (cdr result)))))))

(define (model-endpoint-ready?)
  "Return @code{#t} when the endpoint answers on its socket.

The socket file appears when the runner binds it, before a model has finished
loading and the server is listening: asking @code{/v1/models} is what says the
endpoint is ready to answer a question."
  (zero? (car (command-capture
               (list "curl" "-fsS" "--max-time" "2"
                     "--unix-socket" (model-socket-path)
                     "http://localhost/v1/models")))))

(define (model-progress control . args)
  "Write one progress line on standard error.

Progress is not part of the answer: standard output stays the text or JSON the
person or script asked for, and the status line travels on the error port."
  (apply format (current-error-port)
         (string-append "heks-model: " control "\n")
         args)
  (force-output (current-error-port)))

(define (model-wait-for-socket timeout-seconds)
  "Wait for the endpoint to answer on its socket; return @code{#t} when it does.

On a terminal a dot every two seconds says the wait is moving; a piped
invocation gets no carriage-time noise."
  (let ((interactive? (isatty? (current-error-port))))
    (let loop ((remaining (* timeout-seconds 5)))
      (cond
        [(model-endpoint-ready?) #t]
        [(<= remaining 0) #f]
        [else
          (when (and interactive? (zero? (modulo remaining 10)))
            (display "." (current-error-port))
            (force-output (current-error-port)))
          (usleep 200000)
          (loop (- remaining 1))]))))

(define (model-stop-server pid)
  "Stop the endpoint @var{pid} started and wait for it to go."
  (when (and pid (integer? pid))
    (catch #t (lambda () (kill pid SIGTERM)) (lambda _ #f))
    (let loop ((remaining 40))
      (cond
        [(not (model-process-alive? pid)) #t]
        [(<= remaining 0)
         (catch #t (lambda () (kill pid SIGKILL)) (lambda _ #f))
         #f]
        [else (usleep 50000) (loop (- remaining 1))]))
    ;; `llama-server` unlinks its own socket on the way out; a runner that did
    ;; not answer the signal may have left the path behind, and the next ask
    ;; must not read a file with no process behind it as an endpoint.
    (let ((socket (model-socket-path)))
      (when (file-exists? socket)
        (catch #t (lambda () (delete-file socket)) (lambda _ #f))))))

(define (model-with-endpoint thunk)
  "Call @var{thunk} with the endpoint up, starting and stopping what it started.

Returns what @var{thunk} returns, or an error alist when the endpoint could not
be brought up.  An endpoint already listening is used and left alone."
  (cond
    [(model-endpoint-running?) (thunk)]
    [(not (model-runner-current?))
     (list (cons 'error
                 (string-append
                  "the local endpoint is not running and the runner is not "
                  "installed - run: maak install-model")))]
    [else
      (let* ((tier (model-installed-tier))
             (pid (begin
                    (format (current-error-port)
                            "heks-model: loading the local model~@[ (~a)~]"
                            (and tier (model-tier-model tier)))
                    (force-output (current-error-port))
                    (model-start-server))))
        (if (or (not pid)
              (not (model-wait-for-socket (model-start-timeout-seconds))))
          (begin
            (format (current-error-port) " - failed~%")
            (force-output (current-error-port))
            (list (cons 'error
                        (format #f "the local endpoint did not come up - see ~a"
                                (model-server-log)))))
          (begin
            (format (current-error-port) " - ready~%")
            (force-output (current-error-port))
            (let ((result (thunk)))
              (model-stop-server pid)
              result))))]))

(define (model-prompt-question)
  "Ask for a question in a zenity entry box; return it, or @code{#f} when closed."
  (let ((result (command-capture
                 (list "zenity" "--entry" "--title=Ask the local model"
                       "--text=What do you want to ask the local model?"))))
    (and (zero? (car result))
      (let ((question (string-trim-both (cdr result))))
        (and (not (string-null? question)) question)))))

(define (model-show-answer answer)
  "Show @var{answer} in a zenity text window.

The answer is handed over on standard input of the child - never as a shell
word - so a paragraph with quotes, backticks or a dollar sign reaches the window
as the words the model wrote."
  (command-capture
   (list "zenity" "--text-info" "--title=Ask the local model"
         "--width=720" "--height=420")
   #:input answer))

(define (model-ask arguments)
  "Answer one question from the local endpoint and return the exit status.

The question is the words given, or with @option{--prompt} the one a zenity
entry box collects; @option{--show-context} prints the corpus sections the
answer came from to standard error, and @option{--json} prints a document a
script can read.  An endpoint that is not up is started for the question and
stopped when the answer is done, so nobody has to remember a service.

@example
(model-ask '(\"--show-context\" \"why is every startup line wrapped in command -v?\"))
@end example"
  (let* ((show-context? (and (member "--show-context" arguments) #t))
         (json? (and (member "--json" arguments) #t))
         (prompt? (and (member "--prompt" arguments) #t))
         (words (remove (lambda (argument)
                          (member argument '("--show-context" "--json"
                                             "--prompt")))
                        arguments))
         (asked (string-trim-both (string-join words " ")))
         (question (if (string-null? asked)
                     (and prompt? (model-prompt-question))
                     asked)))
    (cond
      [(not (file-exists? (corpus-file)))
       (format (current-error-port)
               "heks-model: no corpus yet - run: heks-model index~%")
       1]
      [(string-null? (or question ""))
       (if prompt?
         0
         (begin
           (format (current-error-port) "heks-model: ask needs a question~%")
           (model-usage (current-error-port))
           2))]
      [else
        (let ((result (model-with-endpoint
                       (lambda ()
                         (model-progress
                          "thinking (searching the corpus and asking the model)...")
                         (retrieval-ask question
                                        #:socket (model-socket-path))))))
          (if (assoc-ref result 'error)
            (begin
              (format (current-error-port) "heks-model: ~a~%"
                      (assoc-ref result 'error))
              1)
            (let ((answer (assoc-ref result 'answer)))
              (when show-context?
                (for-each (lambda (source)
                            (format (current-error-port) "context: ~a~%" source))
                          (assoc-ref result 'sections)))
              (if json?
                (begin
                  (display
                   (to-json (list (cons 'answer answer)
                                  (cons 'sections (assoc-ref result 'sections)))))
                  (newline))
                (begin
                  (when prompt? (model-show-answer answer))
                  (display answer)
                  (unless (string-suffix? "\n" answer) (newline))))
              0)))])))

(define (model-option-value arguments flag)
  "Return the word after @var{flag} in @var{arguments}, or @code{#f}."
  (let loop ((rest arguments))
    (cond
      [(null? rest) #f]
      [(string=? (car rest) flag) (and (pair? (cdr rest)) (cadr rest))]
      [else (loop (cdr rest))])))

(define (model-eval arguments)
  "Run the eval against the local endpoint and return the exit status.

The cases are @file{eval-cases.scm}'s; @option{--report} prints each case above
the totals and @option{--model} names the model in the report.  A machine with
no corpus or no model is told which command to run and exits non-zero rather
than reporting a score of zero."
  (let* ((per-case? (and (member "--report" arguments) #t))
         (model (or (model-option-value arguments "--model") "heks-local")))
    (cond
      [(not (file-exists? (corpus-file)))
       (format (current-error-port)
               "heks-model: no corpus yet - run: heks-model index~%")
       1]
      [(and (not (model-endpoint-running?)) (not (model-installed-tier)))
       (format (current-error-port)
               "heks-model: no model installed - run: maak install-model~%")
       1]
      [else
        (let ((result
               (model-with-endpoint
                (lambda ()
                  (eval-run eval-cases #:socket (model-socket-path)
                            #:model model)))))
          (if (assoc-ref result 'error)
            (begin
              (format (current-error-port) "heks-model: ~a~%"
                      (assoc-ref result 'error))
              1)
            (begin
              (for-each (lambda (line) (display line) (newline))
                        (eval-report-lines result #:per-case? per-case?))
              0)))])))

(define (model-main args)
  "Entry point for @command{heks-model}; @var{args} is @code{(command-line)}.

Three questions so far: what this machine can run (@option{doctor}), and how to
start the endpoint (@option{serve}).  The machine's own settings are read first,
as every program of this tree does.

@example
(model-main '(\"heks-model\" \"doctor\"))
@end example"
  (load-local-overrides '(heks-linux model) 'model-settings)
  (let ((command (and (pair? (cdr args)) (cadr args)))
        (rest (if (pair? (cdr args)) (cddr args) '())))
    (cond
      [(and command (member command '("-h" "--help" "help")))
       (model-usage (current-output-port))
       (exit 0)]
      [(string=? (or command "") "doctor")
       (let* ((named (model-argument-tier rest))
              (tier (and named (model-tier-named (string->symbol named)))))
         (when (and named (not tier))
           (format (current-error-port) "heks-model: no tier called ~a~%" named)
           (model-usage (current-error-port))
           (exit 2))
         (let ((report (model-doctor-report #:tier (and tier
                                                     (model-tier-name tier)))))
           (if (member "--json" rest)
             (begin (display (model-doctor-json report))
               (newline))
             (for-each (lambda (line) (display line) (newline))
                       (model-doctor-lines report)))
           (exit (if (assoc-ref (assoc-ref report 'tier) 'recommended) 0 1))))]
      [(string=? (or command "") "index")
       (corpus-index #:force? (and (member "--force" rest) #t))
       (exit 0)]
      [(string=? (or command "") "eval")
       (exit (model-eval rest))]
      [(string=? (or command "") "ask")
       (exit (model-ask rest))]
      [(string=? (or command "") "mcp")
       (retrieval-mcp)
       (exit 0)]
      [(string=? (or command "") "serve")
       (exit (model-serve #:port (model-argument-port rest)))]
      [else
        (unless (null? (cdr args))
          (format (current-error-port) "heks-model: unknown command ~a~%"
                  command))
        (model-usage (current-error-port))
        (exit 2)])))

(define (model-config)
  "Return @file{heks-model}: the launcher that runs @code{model-main}.

A file, not a download: this is what @code{maak reconfigure} writes, and the
runner it starts arrives only from @code{maak install-model}."
  (machine-launcher (model-script-filename) "heks-linux model"
                    #:form "(model-main (command-line))"))

(define (install-model-config)
  "Write @file{heks-model} into @code{model-bin-dir}, executable.

Local overrides come from @file{$XDG_CONFIG_HOME/heks-linux/model-settings.scm}
first, like every other surface."
  (load-local-overrides '(heks-linux model) 'model-settings)
  (log-info s "Installing the local model program")
  (install-config-file! #:name (model-script-filename)
                        #:dir (model-bin-dir)
                        #:contents (model-config)
                        #:perms 493)
  (log-success s "Installed heks-model"))

(define (install-model)
  "Install the runner, the program and the weights this machine can hold.

The runner is the one thing @code{maak install-model} downloads for itself;
@code{maak reconfigure} renders @file{heks-model} with the rest of the dotfiles
and downloads nothing.  When the machine can hold a tier the weights of the
tier @command{heks-model doctor} recommends are fetched too, and
@code{maak install-model-weights -- --tier NAME} installs another tier instead.
A machine that can hold no tier gets the runner and is told why.

@example
(install-model)
@end example"
  (load-local-overrides '(heks-linux model) 'model-settings)
  (install-model-runner)
  (install-model-config)
  (when (model-recommended-tier)
    (install-model-weights)))

;;; model.scm ends here
