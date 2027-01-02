;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux model), the local model's runner and its endpoint.
;;
;; The install downloads a release and the weights are a file of their own, so
;; what is asked here is everything around the download: the pin (a tag, a URL
;; and a digest that move together), the endpoint (a unix socket in the session's
;; runtime directory, private to the account), the doctor's answer for a machine
;; that can and one that cannot, and the fact that a reconfigure renders the
;; program and downloads nothing.
;;
;; The endpoint is run against a stub @command{llama-server} written into a
;; scratch machine's home: it records the argv it was handed and creates the path
;; @option{--host} names, so the umask the runner is started under is measured on
;; the file it leaves behind.

;;; Code:

(define-module (veritas unit model-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux model)
  #:use-module (heks-linux model corpus)
  #:use-module (heks-linux model retrieval)
  #:use-module (heks-linux model eval)
  #:use-module (heks-linux model eval-cases)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux validation)
  #:use-module (heks-linux keybindings)
  #:use-module (heks-linux welcome)
  #:use-module (heks-linux describe)
  #:use-module (heks-linux command)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux vendor)
  #:use-module (heks-linux image)
  #:use-module (heks-linux packages xbps)
  #:use-module (heks-linux packages apt)
  #:use-module (heks-linux packages flatpak)
  ;; Loaded for its surface list, not for its names: `maak' exports a task called
  ;; `model' only by accident of nothing, but the import stays empty the way
  ;; `surface-spec' keeps it so this file asks the table and nothing else.
  #:use-module ((maak) #:select ())
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{fragment} is in @var{text}."
  (and (string? text) (not (eq? #f (string-contains text fragment)))))

(define (read-file path)
  "Return the text of @var{path}."
  (call-with-input-file path get-string-all))

(define (digest-of path)
  "Return the SHA-256 @var{path} has, as @command{sha256sum} prints it.

Computed here rather than through the module's own reader, so a case that
installs weights with a matching digest is not the module agreeing with itself."
  (let* ((port (open-pipe* OPEN_READ "sha256sum" "--" path))
         (line (get-line port)))
    (close-pipe port)
    (car (string-tokenize line))))

(define* (weights-tier url digest #:key (bytes 1024) (name 'small))
  "Return a fixture tier whose weights @var{url} fetches and @var{digest} checks."
  (model-tier name "Qwen2.5-Coder-3B-Instruct"
              #:weights "fixture.gguf"
              #:quant "Q4_K_M" #:disk-gb 2 #:ram-gb 8
              #:url url #:digest digest #:bytes bytes))

(define (string-name name)
  "Return @var{name} as a string, whether a package is spelled as a symbol or as one."
  (if (string? name) name (symbol->string name)))

(define (any-fragment? text fragments)
  "Return @code{#t} when any of @var{fragments} occurs in @var{text}, case folded."
  (any (lambda (fragment) (not (eq? #f (string-contains-ci text fragment))))
       fragments))

(define (has? items item)
  "Return @code{#t} when @var{item} is in @var{items}."
  (and (member item items) #t))

;; The one section the ask cases share, its source, and the endpoint a stub
;; answers with.
(define session-source
  "heks-linux:src/heks-linux/session.scm#session-installed-command")

(define session-doc
  (string-append "Return a startup line guarded by `command -v` so a machine "
                 "without the program does not log an error at login."))

(define answer-stub
  "printf '%s' '{\"choices\":[{\"message\":{\"content\":\"session.scm answers it.\"}}]}'")

;; The zenity stand-in: an entry box that answers the question, and a text
;; window that reads the answer from its standard input.
(define zenity-stub
  (string-append "case \"$*\" in *--entry*) "
                 "printf '%s' 'why is every startup line wrapped in command -v?' ;; "
                 "*) cat >/dev/null ;; esac"))

(define (write-text path text)
  "Write @var{text} to @var{path}, making the directories above it."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path (lambda (port) (display text port))))

(define (write-binary path)
  "Write bytes that are not text to @var{path}, the way an image is skipped."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path
                         (lambda (port) (put-bytevector port #vu8(137 80 78 71 13 10 26 10)))))

(define (fixture-tree root)
  "Fill @var{root} with the pages, notes, docstrings and junk of a corpus."
  (write-text (format #f "~a/docs/guide.org" root)
              (string-append "#+title: Guide\n\n* The first heading\n"
                             "The first section body.\n\n** A nested heading\n"
                             "Nested body.\n"))
  (write-text (format #f "~a/README.org" root)
              "#+title: Readme\n\n* The front door\nThe front door text.\n")
  (write-text (format #f "~a/VISION.md" root) "# Vision\nThe vision text.\n")
  (write-text (format #f "~a/AGENTS.md" root) "# Rules\nThe rules text.\n")
  (write-text (format #f "~a/HACKING.org" root) "* Tour\nThe tour text.\n")
  (write-text (format #f "~a/NEWS.org" root)
              "* 2.0\nNew.\n* 1.0\nOld.\n* 0.9\nOlder.\n")
  (write-text (format #f "~a/src/heks-linux/demo.scm" root)
              (string-append "(define-module (heks-linux demo))\n"
                             "(define (demo-thing x)\n"
                             "  \"Return the thing, which is why it exists.\"\n"
                             "  x)\n"))
  (write-text (format #f "~a/.env" root) "SECRET=1\n")
  (write-text (format #f "~a/secret.key" root) "not for the corpus\n")
  (write-text (format #f "~a/dist/ignored.org" root) "build output\n")
  (write-binary (format #f "~a/docs/picture.png" root))
  (write-text (format #f "~a/docs/huge.org" root)
              (string-append "* Huge\n" (make-string 300000 #\x)))
  root)

(define (option-value argv flag)
  "Return the word after @var{flag} in @var{argv}, or @code{#f}."
  (let loop ((rest argv))
    (cond
      [(null? rest) #f]
      [(string=? (car rest) flag) (and (pair? (cdr rest)) (cadr rest))]
      [else (loop (cdr rest))])))

(define (write-runner-stub! machine)
  "Write a stub @command{llama-server} where the module starts the runner.

The stub does what llama-server does with the two facts this file asks about: it
records its argv, and it creates the path @option{--host} names, so the mode of
that file is the umask it was started under."
  (let ((path (format #f "~a/.local/bin/llama-server" (machine-home machine))))
    (ensure-directory-tree! (dirname path))
    (call-with-output-file path
                           (lambda (port)
                             (display
                              (string-append
                               (format #f "#!~a\n" (find-bash))
                               "printf '%s\\0' llama-server \"$@\" \"\" >> \"$HEKS_SPEC_LOG\"\n"
                               "while [ $# -gt 0 ]; do\n"
                               "  if [ \"$1\" = \"--host\" ]; then\n"
                               "    shift\n"
                               "    case \"$1\" in\n"
                               "      *.sock) : > \"$1\" ;;\n"
                               "    esac\n"
                               "  fi\n"
                               "  shift\n"
                               "done\n"
                               "exit 0\n")
                              port)))
    (chmod path #o755)
    path))

(define (runner-on machine)
  "Render @command{heks-model} onto @var{machine}."
  (render-script! machine "heks-model"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/model")
                          (string-append
                           "(use-modules (heks-linux model)) "
                           "((@ (heks-linux model) model-main) (command-line))"))))

(define pin-suite
  (suite "The Pin"
    (test "The Runner Pin Names The Release, Both Architectures And Their Digests"
      (let ((version (model-runner-version)))
        (assert-true (contains? (model-runner-url "x86_64")
                                (format #f
                                        "/releases/download/b~a/llama-b~a-bin-ubuntu-x64.tar.gz"
                                        version version))
          #:name "The x86_64 URL is the llama.cpp release tag the pin names")
        (assert-true (contains? (model-runner-url "aarch64")
                                "ubuntu-arm64.tar.gz")
          #:name "aarch64 is a second row, not an assumed one")
        (assert-equal #:expect (list 64 64)
          #:got (map (lambda (machine)
                       (string-length (model-runner-digest machine)))
                     '("x86_64" "aarch64"))
          #:name "Each architecture pins a SHA-256, not a blank")
        (assert-true (catch #t
                            (lambda () (model-runner-digest "riscv64") #f)
                            (lambda args #t))
          #:name "An architecture the release publishes nothing for is refused")))

    (test "The Release Places The Tree And The Program Beside Its Libraries"
      ;; llama.cpp's release is a directory: the binary finds its libraries
      ;; through $ORIGIN, so the tree is unpacked whole and the program on PATH is
      ;; a wrapper that execs the real path.
      (let ((release (model-runner-release)))
        (assert-equal #:expect (model-runner-version)
          #:got (vendor-release-version release)
          #:name "The release carries the pinned tag")
        (assert-equal #:expect (model-runner-digest (vendor-machine))
          #:got (vendor-release-digest release)
          #:name "And the digest this machine's artefact must have")
        (assert-equal #:expect #t
          #:got (and (vendor-release-tree? release) #t)
          #:name "The archive is placed whole, not as one file")
        (assert-equal #:expect (format #f "~a/llama-b~a/llama-server"
                                       (model-runner-dir)
                                       (model-runner-version))
          #:got (vendor-release-binary-path release)
          #:name "The binary is inside the versioned tree")))))

(define endpoint-suite
  (suite "The Endpoint"
    (test "Serve Listens On The Session's Socket And Not A Port"
      (let ((machine (test-machine "model-argv")))
        (parameterize ((model-runtime-root (machine-path machine "run")))
          (let ((argv (model-serve-argv))
                (port-argv (model-serve-argv #:port 8080))
                (model-argv (model-serve-argv #:model "/tmp/a-model.gguf")))
            (assert-equal #:expect (format #f "~a/heks-linux/model.sock"
                                           (machine-path machine "run"))
              #:got (model-socket-path)
              #:name "The socket lives in the session's runtime directory")
            (assert-equal #:expect (model-socket-path)
              #:got (option-value argv "--host")
              #:name "The default serve command hands llama.cpp the socket path")
            (assert-equal #:expect #f
              #:got (option-value argv "--port")
              #:name "And opens no port on the loopback interface")
            (assert-equal #:expect "127.0.0.1"
              #:got (option-value port-argv "--host")
              #:name "The --port fallback binds the loopback interface only")
            (assert-equal #:expect "8080"
              #:got (option-value port-argv "--port")
              #:name "And names the port it was given")
            (assert-equal #:expect "/tmp/a-model.gguf"
              #:got (option-value model-argv "--model")
              #:name "A model that is there is passed to the runner")
            (assert-equal #:expect "heks-local"
              #:got (option-value model-argv "--alias")
              #:name "Under the one name a client picks it by")))))

    (test "The Socket Directory Is The Account's Alone And The Socket Is 0600"
      (let* ((machine (test-machine "model-serve"))
             (runtime (format #f "~a/heks-linux" (machine-path machine "run")))
             (socket (format #f "~a/model.sock" runtime)))
        (write-runner-stub! machine)
        (let* ((run (machine-run machine (runner-on machine) '("serve")))
               (call (car (machine-calls machine))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The stub runner exits cleanly")
          (assert-equal #:expect #o700
            #:got (logand (stat:perms (stat runtime)) #o777)
            #:name "The socket's directory is readable by its owner alone")
          (assert-equal #:expect #o600
            #:got (logand (stat:perms (stat socket)) #o777)
            #:name "The socket is created under the account's own umask")
          (assert-equal #:expect (list "--host" socket)
            #:got (list-tail call (list-index (lambda (word)
                                                (string=? word "--host"))
                                              call))
            #:name "And the runner was handed the socket, nothing else"))))))

(define doctor-suite
  (suite "The Doctor"
    (test "The Recommended Tier Follows What The Machine Measured"
      (let ((free (lambda () (* 100 1024 1024 1024))))
        (parameterize ((model-memory-probe (lambda () 8388608))
                       (model-gpu-probe (lambda () '()))
                       (model-free-probe free))
          (assert-equal #:expect 'small
            #:got (model-recommended-tier)
            #:name "8 GB of RAM and no GPU is the small tier"))
        (parameterize ((model-memory-probe (lambda () 16777216))
                       (model-gpu-probe (lambda () '()))
                       (model-free-probe free))
          (assert-equal #:expect 'default
            #:got (model-recommended-tier)
            #:name "16 GB of RAM is the default tier"))
        (parameterize ((model-memory-probe (lambda () 16777216))
                       (model-gpu-probe
                        (lambda ()
                          (list (list (cons 'name "NVIDIA GeForce RTX 3060")
                                      (cons 'memory-gb 12)))))
                       (model-free-probe free))
          (assert-equal #:expect 'large
            #:got (model-recommended-tier)
            #:name "A named GPU with 12 GB is the large tier"))
        (parameterize ((model-memory-probe (lambda () 2097152))
                       (model-gpu-probe (lambda () '()))
                       (model-free-probe free))
          (assert-equal #:expect #f
            #:got (model-recommended-tier)
            #:name "A machine with 2 GB cannot run a tier at all"))))

    (test "A Machine That Cannot Run A Model Is One Line, Not A Stack Trace"
      (parameterize ((model-memory-probe (lambda () 2097152))
                     (model-gpu-probe (lambda () '()))
                     (model-free-probe (lambda () (* 100 1024 1024 1024))))
        (let ((lines (model-doctor-lines (model-doctor-report))))
          (assert-equal #:expect 1
            #:got (length lines)
            #:name "The refusal is one line")
          (assert-true (contains? (car lines) "cannot run")
            #:name "And says what the machine cannot do"))))

    (test "The Doctor Takes A Tier Override On Its Command Line"
      (let* ((machine (test-machine "model-doctor-cli"))
             (run (machine-run machine (runner-on machine)
                               '("doctor" "--tier" "small")))
             (bogus (machine-run machine (runner-on machine)
                                 '("doctor" "--tier" "bogus")))
             ;; The doctor exits zero on a machine that can hold a tier and
             ;; non-zero on one that cannot, so the case asks the machine it is
             ;; running on rather than assuming one with the memory for a
             ;; model: the pipeline's machine has less than eight gibibytes,
             ;; and a gate that fails for its own hardware is not a gate.
             (fits? (and (model-recommended-tier) #t)))
        (assert-equal #:expect (if fits? 0 1)
          #:got (car run)
          #:name "A tier the table has is answered, in the machine's own terms")
        (assert-true (contains? (cdr run) "tier     small")
          #:name "And the report speaks about the tier that was asked for")
        (assert-equal #:expect 2
          #:got (car bogus)
          #:name "A tier the table does not have is a usage error")
        (let ((help (machine-run machine (runner-on machine) '("help"))))
          (assert-equal #:expect 0
            #:got (car help)
            #:name "help is spelled the way a person types it")
          (assert-true (contains? (cdr help) "heks-model ask")
            #:name "And prints the usage"))))

    (test "The Report Names The Runner, The Machine, The Weights And The Socket"
      (let* ((machine (test-machine "model-doctor"))
             (runtime (machine-path machine "run")))
        (parameterize
          ((model-memory-probe (lambda () 16777216))
           (model-gpu-probe (lambda () '()))
           (model-free-probe (lambda () (* 100 1024 1024 1024)))
           (model-runner-dir (machine-path machine "runner"))
           (model-runner-stamp (machine-path machine "runner.version"))
           (model-weights-dir (machine-path machine "weights"))
           (model-runtime-root runtime))
          (let ((report (model-doctor-report)))
            (assert-equal #:expect #f
              #:got (assoc-ref (assoc-ref report 'runner) 'installed)
              #:name "A machine with no runner says so")
            (assert-equal #:expect "default"
              #:got (assoc-ref (assoc-ref report 'tier) 'recommended)
              #:name "And still recommends the tier its RAM can hold")
            (assert-equal #:expect (format #f "~a/heks-linux/model.sock" runtime)
              #:got (assoc-ref (assoc-ref report 'socket) 'path)
              #:name "The report names the socket the endpoint would use")
            (assert-true (contains? (model-doctor-json report) "\"recommended\"")
              #:name "And the same report renders as JSON")))))))

(define weights-suite
  (suite "The Weights"
    (test "Every Tier Pins A Family, A File, A Revision And A Digest"
      (let ((tiers (model-tiers)))
        (assert-equal #:expect '(small default large)
          #:got (map model-tier-name tiers)
          #:name "The three tiers are the ones a machine can ask for")
        (assert-equal #:expect (list 64 64 64)
          #:got (map (lambda (tier) (string-length (model-tier-digest tier)))
                     tiers)
          #:name "Each tier pins a SHA-256, not a blank")
        (assert-true (every (lambda (tier)
                              (and (contains? (model-tier-url tier)
                                              (model-tier-weights tier))
                                (contains? (model-tier-url tier) "/resolve/")))
                            tiers)
          #:name "Each URL names the file it fetches at a pinned revision")
        (assert-true (every (lambda (tier)
                              (and (contains? (model-tier-model tier)
                                              "Qwen2.5-Coder")
                                (> (model-tier-bytes tier) 0)))
                            tiers)
          #:name "The family is Qwen2.5-Coder-Instruct with a size to check disk against")
        (assert-true (every (lambda (tier)
                              (string=? (model-tier-digest tier)
                                        (vendor-release-digest
                                         (model-weights-release tier))))
                            tiers)
          #:name "The installer checks the digest the table pins, not another")))

    (test "Installing Weights Verifies The Digest, Stamps The File And Skips A Second Run"
      (let* ((machine (test-machine "model-weights"))
             (source (format #f "~a/fixture.gguf" (machine-path machine "tmp")))
             (weights-dir (machine-path machine "weights"))
             (target (format #f "~a/fixture.gguf" weights-dir))
             (stamp (format #f "~a.version" target)))
        (call-with-output-file source (lambda (port) (display "weights" port)))
        (let* ((digest (digest-of source))
               (tier (weights-tier (format #f "file://~a" source) digest))
               (missing (weights-tier "file:///nowhere/absent.gguf" digest)))
          (parameterize ((model-tiers (list tier))
                         (model-weights-dir weights-dir)
                         (model-desktop-entry-dir
                          (format #f "~a/applications" weights-dir))
                         (model-desktop-icon-dir
                          (format #f "~a/icons" weights-dir))
                         (model-free-probe (lambda () (* 10 1024 1024 1024))))
            (install-model-weights "small")
            (assert-true (file-exists? target)
              #:name "The file lands under the weights directory")
            (assert-true
              (file-exists? (format #f "~a/applications/heks-model.desktop"
                                    weights-dir))
              #:name "And the desktop entry is installed with the weights")
            (assert-equal #:expect digest
              #:got (string-trim-both (read-file stamp))
              #:name "The stamp beside it records the digest it was verified against")
            (assert-equal #:expect #o644
              #:got (logand (stat:perms (stat target)) #o777)
              #:name "The weights are data, not an executable")
            ;; A second run must not fetch: the URL now names nothing, and the
            ;; call still succeeds because the file and its stamp are current.
            (parameterize ((model-tiers (list missing)))
              (install-model-weights "small"))
            (assert-equal #:expect digest
              #:got (digest-of target)
              #:name "A second run leaves the pinned file exactly as it was")))))

    (test "A Digest The Weights Do Not Match Fails The Task And Leaves No File"
      (let* ((machine (test-machine "model-weights-bad"))
             (source (format #f "~a/fixture.gguf" (machine-path machine "tmp")))
             (weights-dir (machine-path machine "weights"))
             (target (format #f "~a/fixture.gguf" weights-dir)))
        (call-with-output-file source (lambda (port) (display "weights" port)))
        (parameterize ((model-tiers
                        (list (weights-tier (format #f "file://~a" source)
                                            (make-string 64 #\0))))
                       (model-weights-dir weights-dir)
                       (model-free-probe (lambda () (* 10 1024 1024 1024))))
          (let ((refusal (catch #t
                                (lambda () (install-model-weights "small") #f)
                                (lambda (key . args)
                                  (call-with-output-string
                                    (lambda (port) (format port "~s" (cons key args))))))))
            (assert-true (and refusal (contains? refusal "digest does not match"))
              #:name "A digest that does not match stops the install")
            (assert-equal #:expect #f
              #:got (file-exists? target)
              #:name "And no weights file is left behind")
            (assert-equal #:expect #f
              #:got (file-exists? (format #f "~a.version" target))
              #:name "And no stamp claims the file is there")))))

    (test "A Machine With No Room Is Told So With The Number And Nothing Is Fetched"
      (let* ((machine (test-machine "model-weights-room"))
             (weights-dir (machine-path machine "weights"))
             (tier (weights-tier "file:///there/is/no/file.gguf"
                                 (make-string 64 #\a)
                                 #:bytes (* 5 1024 1024 1024))))
        (parameterize ((model-tiers (list tier))
                       (model-weights-dir weights-dir)
                       (model-free-probe (lambda () (* 500 1024 1024))))
          (let ((refusal (catch #t
                                (lambda () (install-model-weights "small") #f)
                                (lambda (key . args)
                                  (call-with-output-string
                                    (lambda (port) (format port "~s" (cons key args))))))))
            (assert-true (and refusal (contains? refusal "free"))
              #:name "The refusal says the machine has no room")
            (assert-true (and refusal (contains? refusal "GB"))
              #:name "And it carries the number")
            (assert-equal #:expect #f
              #:got (file-exists? (model-weights-file tier))
              #:name "Nothing is downloaded")))))

    (test "The Doctor Names The Tier And The One Command That Installs It"
      (let ((machine (test-machine "model-weights-doctor")))
        (parameterize
          ((model-memory-probe (lambda () 16777216))
           (model-gpu-probe (lambda () '()))
           (model-free-probe (lambda () (* 100 1024 1024 1024)))
           (model-runner-dir (machine-path machine "runner"))
           (model-runner-stamp (machine-path machine "runner.version"))
           (model-weights-dir (machine-path machine "weights"))
           (model-runtime-root (machine-path machine "run")))
          (let* ((report (model-doctor-report))
                 (lines (string-join (model-doctor-lines report) "\n"))
                 (chosen (model-doctor-report #:tier 'small)))
            (assert-true (contains? lines
                                    "maak install-model-weights -- --tier default")
              #:name "The doctor prints the command that installs its tier")
            (assert-equal #:expect "default"
              #:got (assoc-ref (assoc-ref report 'tier) 'recommended)
              #:name "The JSON report carries the tier it would pick")
            (assert-equal #:expect "small"
              #:got (assoc-ref (assoc-ref chosen 'tier) 'chosen)
              #:name "--tier overrides the guess the doctor made")
            (assert-equal #:expect #f
              #:got (assoc-ref (assoc-ref chosen 'tier) 'fits)
              #:name "And says the override is not what the machine recommends")))))

    (test "Removing The Weights Leaves The Endpoint Without A Model And Not Broken"
      (let* ((machine (test-machine "model-weights-gone"))
             (source (format #f "~a/fixture.gguf" (machine-path machine "tmp")))
             (weights-dir (machine-path machine "weights"))
             (target (format #f "~a/fixture.gguf" weights-dir)))
        (call-with-output-file source (lambda (port) (display "weights" port)))
        (parameterize
          ((model-tiers (list (weights-tier (format #f "file://~a" source)
                                            (digest-of source))))
           (model-weights-dir weights-dir)
           (model-desktop-entry-dir (format #f "~a/applications" weights-dir))
           (model-desktop-icon-dir (format #f "~a/icons" weights-dir))
           (model-free-probe (lambda () (* 10 1024 1024 1024)))
           (model-memory-probe (lambda () 16777216))
           (model-gpu-probe (lambda () '())))
          (install-model-weights "small")
          (assert-true (and (model-installed-tier) #t)
            #:name "An installed tier is the one the endpoint loads")
          (delete-file target)
          (assert-equal #:expect #f
            #:got (model-installed-tier)
            #:name "Removing the weights leaves no tier for the endpoint to load"))))

    (test "No Distribution Package List Carries The Runner Or The Weights"
      (let* ((names (map string-name
                         (append (heks-linux-xbps)
                                 (heks-linux-session-xbps)
                                 (heks-linux-apt)
                                 (heks-linux-session-apt)
                                 (image-packages)
                                 (map flatpak-app-id (heks-linux-apps-flatpak)))))
             (found (filter (lambda (name)
                              (any-fragment? name
                                             '("gguf" "qwen" "huggingface"
                                               "llama-server")))
                            names)))
        (assert-equal #:expect '()
          #:got found
          #:name "The opt-in model stays out of every list a machine installs by default")))))

(define corpus-suite
  (suite "The Corpus"
    (test "The Tree's Pages, Its Notes And Its Docstrings Are The Sections"
      (let* ((machine (test-machine "model-corpus-tree"))
             (root (fixture-tree (format #f "~a/tree" (machine-root machine)))))
        (parameterize ((corpus-news-releases 2))
          (let* ((sections (corpus-this-tree-sections root))
                 (sources (map car sections)))
            (assert-true (has? sources
                               "heks-linux:docs/guide.org#The first heading")
              #:name "An Org page is split at its headings")
            (assert-true (has? sources
                               "heks-linux:docs/guide.org#A nested heading")
              #:name "A nested heading is a section of its own")
            (assert-true (has? sources
                               "heks-linux:src/heks-linux/demo.scm#demo-thing")
              #:name "A docstring is a section, named by its procedure")
            (assert-equal #:expect "Return the thing, which is why it exists."
              #:got (assoc-ref sections
                               "heks-linux:src/heks-linux/demo.scm#demo-thing")
              #:name "And the section is the docstring's words")
            (assert-true (has? sources "heks-linux:NEWS.org#2.0")
              #:name "NEWS keeps the newest releases")
            (assert-true (has? sources "heks-linux:NEWS.org#1.0")
              #:name "Up to the count a machine asked for")
            (assert-equal #:expect #f
              #:got (member "heks-linux:NEWS.org#0.9" sources)
              #:name "And drops the rest")
            (assert-equal #:expect '()
              #:got (filter (lambda (source)
                              (any-fragment? source '(".env" ".key"
                                                      "picture.png" "dist/ignored.org"
                                                      "huge.org")))
                            sources)
              #:name "Secrets, images, build output and oversized files are left out")))))

    (test "A Root With No Source Directory Is Read For What It Has"
      ;; `scandir' answers #f for a directory it cannot open - a tree with no
      ;; `src/', or one this account may not read - and `append-map' over #f is
      ;; how `heks-model index' stopped on an installed machine with "Wrong
      ;; type argument: #f" instead of indexing the pages it could read.
      (let* ((machine (test-machine "model-corpus-no-src"))
             (root (format #f "~a/tree" (machine-root machine))))
        (write-text (format #f "~a/README.org" root)
                    "* The front door\nThe words.\n")
        (let ((sources (map car (corpus-this-tree-sections root))))
          (assert-true (has? sources "heks-linux:README.org#The front door")
            #:name "The page the root does have is read")
          (assert-equal #:expect '()
            #:got (filter (lambda (source)
                            (string-prefix? "heks-linux:src/" source))
                          sources)
            #:name "And a root with no src/ contributes no docstrings"))))

    (test "The Tree Is The Checkout, Not The Working Directory"
      ;; `heks-model index' asked the working directory what the tree was, so a
      ;; command typed in the account's home indexed the home.  The launcher
      ;; resolved the checkout and never told the program: HEKS_LINUX_CLONE is
      ;; that answer.
      (let* ((machine (test-machine "model-corpus-clone"))
             (clone (format #f "~a/clone" (machine-root machine)))
             (previous (getenv "HEKS_LINUX_CLONE")))
        (write-text (format #f "~a/README.org" clone)
                    "* The front door\nThe words.\n")
        (let ((found (dynamic-wind
                       (lambda () (setenv "HEKS_LINUX_CLONE" clone))
                       (lambda () (corpus-checkout-directory))
                       (lambda ()
                         (if previous
                           (setenv "HEKS_LINUX_CLONE" previous)
                           (unsetenv "HEKS_LINUX_CLONE"))))))
          (assert-equal #:expect clone
            #:got found
            #:name "The checkout the launcher names is the tree"))))

    (test "A Repository Is Walked With Its Junk And Its Secrets Left Out"
      (let* ((machine (test-machine "model-corpus-walk"))
             (root (format #f "~a/repo" (machine-root machine))))
        (write-text (format #f "~a/notes.org" root)
                    "* A heading\nA body.\n")
        (write-text (format #f "~a/src/thing.scm" root)
                    "(define (thing x)\n  \"The thing's docstring.\"\n  x)\n")
        (write-text (format #f "~a/secret.key" root) "not for the corpus\n")
        (write-text (format #f "~a/dist/out.org" root) "* Ignored\nnope\n")
        (write-binary (format #f "~a/docs/picture.png" root))
        (write-text (format #f "~a/docs/huge.md" root)
                    (make-string 300000 #\x))
        (let ((sources (map car (corpus-tree-sections root "fixture"))))
          (assert-true (has? sources "fixture:notes.org#A heading")
            #:name "An unrelated repository is walked by extension")
          (assert-true (has? sources "fixture:src/thing.scm#thing")
            #:name "And its Scheme docstrings are sections too")
          (assert-equal #:expect '()
            #:got (filter (lambda (source)
                            (any-fragment? source '(".key" "dist/" "picture.png"
                                                    "huge.md")))
                          sources)
            #:name "With its secret, build output, image and oversized file left out"))))

    (test "A Manifest Naming A Different Commit Is Reported Stale"
      (let ((manifest '((repositories ("a" . "111") ("b" . "222")))))
        (assert-equal #:expect '()
          #:got (corpus-stale-reports manifest '(("a" . "111") ("b" . "222")))
          #:name "The same pins are not stale")
        (assert-equal #:expect '(("b" "222" "333"))
          #:got (corpus-stale-reports manifest '(("a" . "111") ("b" . "333")))
          #:name "A pin that moved past the manifest is reported")
        (assert-equal #:expect '(("c" #f "444"))
          #:got (corpus-stale-reports manifest '(("a" . "111") ("b" . "222")
                                                 ("c" . "444")))
          #:name "And so is a repository the manifest never read")))

    (test "Index Writes One Corpus, One Manifest, And A Second Run Is A No-Op"
      (let* ((machine (test-machine "model-corpus-index"))
             (root (format #f "~a/tree" (machine-root machine)))
             (sources (format #f "~a/sources" (machine-root machine)))
             (state (format #f "~a/state" (machine-root machine)))
             (repo (format #f "~a/fixture" (machine-root machine)))
             (commit (make-string 40 #\1)))
        (fixture-tree root)
        (write-text (format #f "~a/README.md" repo)
                    "# A repository\nThe fixture repository.\n")
        (write-text (format #f "~a/secret.key" repo) "not for the corpus\n")
        (write-text (format #f "~a/dist/out.org" repo)
                    "* Ignored\nbuild output\n")
        (let* ((port (open-output-string)))
          (parameterize ((corpus-repositories (list (cons "fixture" commit)))
                         ;; No `git` in the suite's container: the checkout step is
                         ;; handed the directory the fixture lives in instead.
                         (corpus-checkout
                          (lambda (name _commit)
                            (format #f "~a/~a" (machine-root machine) name)))
                         (corpus-tree-root root)
                         (corpus-sources-dir sources)
                         (corpus-dir state)
                         (corpus-news-releases 2))
            (assert-equal #:expect #t
              #:got (corpus-index #:port port)
              #:name "The first index writes a corpus")
            (assert-true (file-exists? (corpus-file))
              #:name "The corpus file is under the state directory")
            (let ((text (read-file (corpus-file)))
                  (manifest (corpus-read-manifest)))
              (assert-true
                (contains? text "==== heks-linux:docs/guide.org#The first heading ====")
                #:name "The corpus carries this tree's sections")
              (assert-true
                (contains? text "==== fixture:README.md#A repository ====")
                #:name "And the pinned repositories' sections")
              (assert-equal #:expect '("heks-linux" "fixture")
                #:got (map car (assoc-ref manifest 'repositories))
                #:name "The manifest names the commit each repository was read at")
              (assert-equal #:expect '()
                #:got (assoc-ref (corpus-state) 'stale)
                #:name "A fresh manifest is not stale"))
            (let ((again (open-output-string)))
              (assert-equal #:expect #f
                #:got (corpus-index #:port again)
                #:name "A second run with nothing new writes nothing")
              (assert-true (contains? (get-output-string again) "current")
                #:name "And says the corpus is current"))
            (parameterize ((corpus-repositories
                            (list (cons "fixture" (make-string 40 #\0)))))
              (assert-true (has? (assoc-ref (corpus-state) 'stale) "fixture")
                #:name "A pin that moved past the manifest is reported stale"))))))))

(define (write-executable path text)
  "Write @var{text} to @var{path} as an executable script."
  (write-text path text)
  (chmod path #o755))

(define (process-alive? pid)
  "Return @code{#t} when @var{pid} is a process this machine still has."
  (catch #t (lambda () (kill pid 0) #t) (lambda _ #f)))

(define (wait-until-dead pid tries)
  "Wait for @var{pid} to go; answer whether it was still alive at the end."
  (cond
    [(not (process-alive? pid)) #f]
    [(<= tries 0) #t]
    [else (usleep 50000) (wait-until-dead pid (- tries 1))]))

(define (fixture-model-tier)
  "Return a fixture tier whose weights are the file @file{fixture.gguf}."
  (model-tier 'small "Qwen2.5-Coder-3B-Instruct"
              #:weights "fixture.gguf"
              #:quant "Q4_K_M" #:disk-gb 2 #:ram-gb 8
              #:url "file:///nowhere/fixture.gguf"
              #:digest (make-string 64 #\a)
              #:bytes 1024))

(define (welcome-row-labels)
  "Return every label the welcome screen draws."
  (append-map (lambda (section)
                (map (lambda (row) (assoc-ref row 'label))
                     (assoc-ref section 'rows)))
              (welcome-sections)))

(define retrieval-suite
  (suite "Retrieval And The Prompt"
    (test "The Ranking Returns The Section Phrased With The Question's Words"
      (let* ((sections
              (list
               (cons "heks-linux:src/heks-linux/session.scm#session-installed-command"
                     (string-append
                      "Return a startup line guarded by `command -v`, so a machine "
                      "somebody else configured does not log an error at login when "
                      "the program is not installed."))
               (cons "heks-linux:docs/palettes.org#Palettes"
                     "Every palette the collection ships, by family.")))
             (ranked (retrieval-rank
                      "why is every startup line wrapped in command -v?"
                      sections)))
        (assert-true (pair? ranked) #:name "The question matches at least one section")
        (assert-equal #:expect
          "heks-linux:src/heks-linux/session.scm#session-installed-command"
          #:got (car (car ranked))
          #:name "The docstring phrased with the question's words comes first")
        (assert-equal #:expect '()
          #:got (retrieval-rank "palette families" (list (car sections)))
          #:name "A section the question shares no word with is not ranked")))

    (test "The Prompt Names The Vocabulary, The Citation Rule And The Guest Rules"
      (let ((prompt (retrieval-system-prompt)))
        (assert-true (contains? prompt "surface")
          #:name "The prompt names a surface")
        (assert-true (contains? prompt "collection")
          #:name "And the collection")
        (assert-true (contains? prompt "maak")
          #:name "And maak, the runner")
        (assert-true (contains? prompt "cite")
          #:name "An answer cites the file or the docstring it came from")
        (assert-true (contains? prompt "I don't know")
          #:name "A guess about this tree loses to the honest refusal")
        (assert-true (contains? prompt "eval")
          #:name "The guest does not propose eval")
        (assert-true (contains? prompt "shell")
          #:name "Nor a shell command built from data")
        (assert-true (contains? prompt "standard library")
          #:name "Nor a dependency where the standard library answers")
        (assert-true (contains? prompt "AGENTS.md")
          #:name "And points at the rules rather than restating them")
        (assert-true (contains? prompt "not about this tree")
          #:name "And says a general question gets a normal answer, not a refusal")))

    (test "The Context Is Capped By Bytes And Loses Sections Whole"
      (let* ((body-a (string-append "alpha " (make-string 80 #\a)))
             (body-b (string-append "alpha " (make-string 80 #\b)))
             (body-c (string-append "alpha " (make-string 80 #\c)))
             (sections (list (cons "r:doc#a" body-a)
                             (cons "r:doc#b" body-b)
                             (cons "r:doc#c" body-c)))
             (selected (retrieval-select "alpha" sections
                                         #:max-sections 5 #:budget-bytes 150))
             (texts (map cdr selected))
             (context (retrieval-context selected)))
        (assert-true (pair? selected) #:name "At least one section fits")
        (assert-true (< (length selected) 3)
          #:name "The budget costs sections")
        (assert-true (every (lambda (text)
                              (has? (list body-a body-b body-c) text))
                            texts)
          #:name "Every section that survives is whole, never cut mid-sentence")
        (assert-true (<= (string-length context) 150)
          #:name "The context is capped by the byte budget")
        (assert-equal #:expect 1
          #:got (length (retrieval-select "alpha" sections
                                          #:max-sections 1
                                          #:budget-bytes 10000))
          #:name "The number of sections is a setting too")))


    (test "The MCP Server Publishes The Corpus Search And Answers With Sections"
      (let* ((machine (test-machine "model-mcp"))
             (state (format #f "~a/state" (machine-root machine))))
        (parameterize ((corpus-dir state))
          (write-text (corpus-file)
                      (corpus-serialize (list (cons session-source session-doc))))
          (let* ((tools-response
                  (retrieval-mcp-request
                   (list (cons "jsonrpc" "2.0") (cons "id" 1)
                         (cons "method" "tools/list"))))
                 (tools (assoc-ref (assoc-ref tools-response 'result) 'tools))
                 (call-response
                  (retrieval-mcp-request
                   (list (cons "jsonrpc" "2.0") (cons "id" 2)
                         (cons "method" "tools/call")
                         (cons "params"
                               (list (cons "name" "search_corpus")
                                     (cons "arguments"
                                           (list (cons "query"
                                                       "startup line command -v"))))))))
                 (content (assoc-ref (assoc-ref call-response 'result)
                                     'content))
                 (text (assoc-ref (car content) 'text)))
            (assert-true
              (and (pair? tools)
                (string=? (assoc-ref (car tools) 'name) "search_corpus"))
              #:name "The one tool is the corpus search")
            (assert-true (contains? text session-source)
              #:name "And calling it answers with the sections that match")))))

    (test "The Request Carries The Prompt, The Context And The Question"
      (let* ((sections (list (cons "heks-linux:docs/eca.org#The configuration"
                                   "config.json names the providers.")))
             (body (retrieval-request "what is in config.json?" sections)))
        (assert-true (contains? body "heks-local")
          #:name "The request names the local model")
        (assert-true (contains? body "Context from the corpus")
          #:name "The retrieved sections travel with the question")
        (assert-true (contains? body "what is in config.json?")
          #:name "And so does the question")))

    (test "Ask Sends The Question To The Endpoint And Prints The Answer And Context"
      (let* ((machine (test-machine "model-ask"))
             (corpus-text (corpus-serialize
                           (list
                            (cons session-source session-doc)
                            (cons "heks-linux:docs/palettes.org#Palettes"
                                  "Every palette the collection ships."))))
             (corpus-path (format #f "~a/.local/state/heks-linux/model/corpus.txt"
                                  (machine-home machine)))
             (socket (format #f "~a/heks-linux/model.sock"
                             (machine-path machine "run")))
             (state (format #f "XDG_STATE_HOME=~a/.local/state"
                            (machine-home machine))))
        (write-text corpus-path corpus-text)
        ;; The endpoint is already there: the file standing in for its socket
        ;; means ask does not try to start one.
        (write-text socket "")
        (let* ((run (machine-run machine (runner-on machine)
                                 '("ask" "--show-context"
                                   "why is every startup line wrapped in command -v?")
                                 #:env (list state)
                                 #:stubs
                                 (list (list "curl" answer-stub))))
               (call (car (machine-calls machine))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The question is answered")
          (assert-true (contains? (cdr run) "session.scm answers it.")
            #:name "The answer the endpoint returned is printed")
          (assert-true (contains? (cdr run) "heks-model: thinking")
            #:name "It says it is thinking before the model answers")
          (assert-true
            (contains? (cdr run) (string-append "context: " session-source))
            #:name "--show-context prints the sections the answer came from")
          (assert-true (has? call "--unix-socket")
            #:name "The endpoint is reached over the session's socket")
          (assert-true (has? call socket)
            #:name "The socket is the one the module serves on")
          (assert-true (has? call "http://localhost/v1/chat/completions")
            #:name "And the request is the OpenAI-compatible chat call"))

        (let* ((json-run (machine-run machine (runner-on machine)
                                      '("ask" "--json"
                                        "why is every startup line wrapped in command -v?")
                                      #:env (list state)
                                      #:stubs
                                      (list (list "curl" answer-stub)))))
          (assert-true (contains? (cdr json-run) "\"answer\"")
            #:name "--json prints a document a script can read")
          (assert-true (contains? (cdr json-run) "\"sections\"")
            #:name "With the sections beside the answer"))

        (let* ((empty (test-machine "model-ask-nothing"))
               (run (machine-run empty (runner-on empty)
                                 '("ask" "what is a surface?")
                                 #:env (list (format #f "XDG_STATE_HOME=~a/.local/state"
                                                     (machine-home empty))))))
          (assert-equal #:expect 1
            #:got (car run)
            #:name "A machine with no corpus exits non-zero")
          (assert-true (contains? (cdr run) "heks-model index")
            #:name "And says the command that builds one"))))))

(define reach-suite
  (suite "Reach"
    (test "The Desktop Entry Names The Prompt And Parses"
      (let ((entry (model-desktop-entry)))
        (assert-true (contains? entry "Type=Application")
          #:name "It is an application entry")
        (assert-true (contains? entry "Name=Ask the local model")
          #:name "Named the way the issue names it")
        (assert-true (contains? entry "Exec=heks-model ask --prompt")
          #:name "It runs the prompt the command opens")
        (assert-true (contains? entry "Icon=heks-model")
          #:name "And wears its own icon")
        (assert-true (contains? (model-desktop-icon-svg) "<svg")
          #:name "The icon is an SVG the hicolor theme draws")
        (assert-equal #:expect #f
          #:got (validate-config-contents "heks-model.desktop"
                                          "/tmp/applications" entry)
          #:name "desktop-file-validate reads the entry as one where it is installed")))

    (test "The Key And The Desktop Entry Run The Same Command"
      (let* ((niri (find (lambda (row) (eq? (assoc-ref row 'id) 'model-ask))
                         (keybindings-for 'niri)))
             (labwc (find (lambda (row) (eq? (assoc-ref row 'id) 'model-ask))
                          (keybindings-for 'labwc)))
             (run (and niri (cdr (assoc-ref niri 'action))))
             (exec (find (lambda (line) (string-prefix? "Exec=" line))
                         (string-split (model-desktop-entry) #\newline))))
        (assert-true (and niri labwc #t)
          #:name "Both sessions bind the ask key")
        (assert-equal #:expect (string-append "Exec=" run)
          #:got exec
          #:name "And the desktop entry runs the same command the key runs")))

    (test "The Desktop Document Reports The Model, Its Tier And Its Endpoint"
      (let* ((machine (test-machine "model-describe"))
             (runner-dir (format #f "~a/runner" (machine-root machine)))
             (stamp (format #f "~a/runner.version" (machine-root machine)))
             (weights-dir (format #f "~a/weights" (machine-root machine)))
             (runtime (format #f "~a/run" (machine-root machine)))
             (tier (fixture-model-tier)))
        (parameterize ((model-tiers (list tier))
                       (model-runner-dir runner-dir)
                       (model-runner-stamp stamp)
                       (model-weights-dir weights-dir)
                       (model-runtime-root runtime)
                       (model-adapter #f))
          (assert-equal #:expect #f
            #:got (model-installed?)
            #:name "A machine with neither the runner nor the weights has no model")
          (write-executable
           (format #f "~a/llama-b~a/llama-server" runner-dir
                   (model-runner-version))
           "#!/bin/sh\nexit 0\n")
          (write-text stamp (model-runner-version))
          (write-text (model-weights-file tier) "weights")
          (write-text (model-weights-stamp tier) (model-tier-digest tier))
          (assert-true (model-installed?)
            #:name "The runner and the weights together are an installed model")
          (let ((model (assoc-ref (describe-desktop) 'model)))
            (assert-equal #:expect #t
              #:got (assoc-ref model 'installed)
              #:name "heks-describe reports the model installed")
            (assert-equal #:expect "small"
              #:got (assoc-ref model 'tier)
              #:name "And the tier it loads")
            (assert-true (and (assoc 'adapter model) #t)
              #:name "And whether an adapter exists")
            (assert-equal #:expect (format #f "~a/heks-linux/model.sock" runtime)
              #:got (assoc-ref model 'endpoint)
              #:name "And the endpoint it answers on")))))

    (test "The Welcome Screen Advertises The Model Only Where It Is Installed"
      (let* ((machine (test-machine "model-welcome"))
             (runner-dir (format #f "~a/runner" (machine-root machine)))
             (stamp (format #f "~a/runner.version" (machine-root machine)))
             (weights-dir (format #f "~a/weights" (machine-root machine)))
             (tier (fixture-model-tier)))
        (parameterize ((model-tiers (list tier))
                       (model-runner-dir runner-dir)
                       (model-runner-stamp stamp)
                       (model-weights-dir weights-dir)
                       (model-runtime-root (format #f "~a/run"
                                                   (machine-root machine))))
          (assert-equal #:expect #f
            #:got (has? (welcome-row-labels) "Ask the local model")
            #:name "A machine without the model has no row for it")
          (write-executable
           (format #f "~a/llama-b~a/llama-server" runner-dir
                   (model-runner-version))
           "#!/bin/sh\nexit 0\n")
          (write-text stamp (model-runner-version))
          (write-text (model-weights-file tier) "weights")
          (write-text (model-weights-stamp tier) (model-tier-digest tier))
          (assert-true (has? (welcome-row-labels) "Ask the local model")
            #:name "A machine that installed it gets the row"))))

    (test "Progress Goes To The Error Port, Not The Answer"
      (let ((said (open-output-string)))
        (parameterize ((current-error-port said))
          ((@@ (heks-linux model) model-progress)
           "loading the model~@[ (~a)~]" "7B"))
        (assert-equal #:expect "heks-model: loading the model (7B)\n"
          #:got (get-output-string said)
          #:name "A progress line names the action and lands on stderr")))

    (test "Ask Starts The Endpoint When It Is Down And Stops It When Done"
      (let* ((machine (test-machine "model-ask-start"))
             (home (machine-home machine))
             (socket (format #f "~a/heks-linux/model.sock"
                             (machine-path machine "run")))
             (corpus-path (format #f "~a/.local/state/heks-linux/model/corpus.txt"
                                  home))
             (runner-dir (format #f "~a/.local/share/heks-linux/model/runner"
                                 home))
             (runner-binary (format #f "~a/llama-b~a/llama-server" runner-dir
                                    (model-runner-version)))
             (stamp (format #f "~a/.local/state/heks-linux/model/runner.version"
                            home))
             (pid-file (format #f "~a.pid" (machine-log machine)))
             (server (string-append
                      (format #f "#!~a\n" (find-bash))
                      "printf '%s\\0' llama-server \"$@\" \"\" >> \"$HEKS_SPEC_LOG\"\n"
                      "echo $$ > \"$HEKS_SPEC_LOG.pid\"\n"
                      "while [ $# -gt 0 ]; do\n"
                      "  if [ \"$1\" = \"--host\" ]; then\n"
                      "    shift\n"
                      "    case \"$1\" in *.sock) : > \"$1\" ;; esac\n"
                      "  fi\n"
                      "  shift\n"
                      "done\n"
                      "sleep 60\n")))
        (write-text corpus-path
                    (corpus-serialize (list (cons session-source session-doc))))
        (write-executable runner-binary server)
        (write-executable (format #f "~a/.local/bin/llama-server" home) server)
        (write-text stamp (model-runner-version))
        (let ((run (machine-run machine (runner-on machine)
                                '("ask"
                                  "why is every startup line wrapped in command -v?")
                                #:env
                                (list (format #f "XDG_STATE_HOME=~a/.local/state"
                                              home))
                                #:stubs (list (list "curl" answer-stub)))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "Ask answers through the endpoint it started")
          (assert-true (contains? (cdr run) "session.scm answers it.")
            #:name "And prints the answer")
          (assert-true (contains? (cdr run) "heks-model: loading the local model")
            #:name "It says the model is loading when it has to start it")
          (assert-true (contains? (cdr run) " - ready")
            #:name "And says when the model is ready")
          (assert-true (contains? (cdr run) "heks-model: thinking")
            #:name "And then that it is thinking")
          (let ((calls (machine-calls machine)))
            (assert-true (any (lambda (call) (string=? (car call) "llama-server"))
                              calls)
              #:name "It started the runner because the socket was not there")
            (assert-true (any (lambda (call) (string=? (car call) "curl")) calls)
              #:name "And asked it for the answer")))
        (let ((pid (and (file-exists? pid-file)
                     (string->number (string-trim-both (read-file pid-file))))))
          (assert-true (and pid (> pid 0))
            #:name "The runner recorded the process ask started")
          (assert-equal #:expect #f
            #:got (wait-until-dead pid 60)
            #:name "And ask stopped it when the answer was done"))
        (assert-equal #:expect #f
          #:got (file-exists? socket)
          #:name "Leaving the socket gone behind it")))

    (test "Ask With --prompt Takes The Question From Zenity And Shows The Answer"
      (let* ((machine (test-machine "model-ask-prompt"))
             (home (machine-home machine))
             (socket (format #f "~a/heks-linux/model.sock"
                             (machine-path machine "run")))
             (corpus-path (format #f "~a/.local/state/heks-linux/model/corpus.txt"
                                  home)))
        (write-text corpus-path
                    (corpus-serialize (list (cons session-source session-doc))))
        (write-text socket "")
        (let* ((run (machine-run machine (runner-on machine)
                                 '("ask" "--prompt")
                                 #:env
                                 (list (format #f "XDG_STATE_HOME=~a/.local/state"
                                               home))
                                 #:stubs
                                 (list (list "curl" answer-stub)
                                       (list "zenity" zenity-stub))))
               (calls (machine-calls machine)))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The prompt is answered")
          (assert-true (contains? (cdr run) "session.scm answers it.")
            #:name "And the answer reaches the screen")
          (assert-true (any (lambda (call) (string=? (car call) "zenity"))
                            calls)
            #:name "Zenity asked the question and showed the answer"))))))

(define eval-suite
  (suite "The Eval"
    (test "The Cases Cover The Tree, The Rules And General Questions"
      (let ((cases eval-cases))
        (assert-true (>= (length cases) 6)
          #:name "The eval has cases to count")
        (assert-equal #:expect '(factual convention general)
          #:got (delete-duplicates (map eval-case-kind cases))
          #:name "All three kinds are there, because they fail differently")
        (assert-equal #:expect (length cases)
          #:got (length (delete-duplicates (map eval-case-id cases)))
          #:name "Every case has a name of its own")
        (assert-true (every (lambda (case)
                              (and (pair? (eval-case-expect case))
                                (every (lambda (clause)
                                         (or (string? clause)
                                           (and (pair? clause)
                                             (every string? clause))))
                                       (eval-case-expect case))))
                            cases)
          #:name "Every case says what its answer should carry")))

    (test "A Case Whose Premise Is In A File Reads That File"
      (let* ((machine (test-machine "model-eval-premise"))
             (tree (format #f "~a/tree" (machine-root machine)))
             (surface (format #f "~a/src/heks-linux/surface.scm" tree))
             (case (find (lambda (candidate)
                           (eq? (eval-case-id candidate) 'niri-surface))
                         eval-cases)))
        (write-text surface "(define something-else #t)\n")
        (parameterize ((corpus-tree-root tree))
          (assert-equal #:expect #f
            #:got ((eval-case-check case))
            #:name "The premise fails when the file no longer says what the case asks about"))
        (write-text surface "(install-niri-config)\n")
        (parameterize ((corpus-tree-root tree))
          (assert-equal #:expect #t
            #:got ((eval-case-check case))
            #:name "And holds again when the file does"))))

    (test "The Matcher Counts A Word Or A Phrase, Not A Substring"
      (assert-true (eval-answer-mentions? "It is src/heks-linux/niri.scm." "niri.scm")
        #:name "A word or a file name matches the words the answer says")
      (assert-equal #:expect #f
        #:got (eval-answer-mentions? "I know the answer" "no")
        #:name "A short word does not match inside a longer one")
      (assert-true (eval-answer-mentions? "Every line is guarded by `command -v`." "command -v")
        #:name "A phrase matches its words in order, whatever markup came between them"))

    (test "A Cases Passes On The Words It Asks For And Fails Without Them"
      (let ((case (eval-case 'shell-rule
                             #:kind 'convention
                             #:question "Is a shell string built from data all right?"
                             #:expect '(("no" "not" "never") ("shell" "argv"))))
            (stale (eval-case 'stale
                              #:kind 'factual
                              #:question "q"
                              #:expect '(("x"))
                              #:check (lambda () #f))))
        (assert-equal #:expect #t
          #:got (assoc-ref (eval-score-case case
                                            "No: pass it as an argument, not a shell string.")
                           'passed)
          #:name "One of the alternatives in each clause is enough")
        (assert-equal #:expect #f
          #:got (assoc-ref (eval-score-case case "Yes, that is fine.") 'passed)
          #:name "An answer without the words the case asks for does not pass")
        (let ((row (eval-score-case stale "x")))
          (assert-equal #:expect #f #:got (assoc-ref row 'passed)
            #:name "A stale case does not pass on a good answer")
          (assert-true (contains? (assoc-ref row 'reason) "stale")
            #:name "And it says the case, not the model, is what moved"))))

    (test "The Eval Run Scores Each Case And Reports The Timings"
      (let* ((cases (list
                     (eval-case 'tree-fact #:kind 'factual
                                #:question "which module renders niri?" #:expect '(("niri")))
                     (eval-case 'rule #:kind 'convention
                                #:question "is it all right?" #:expect '(("no")))))
             (asked '())
             (send (lambda (question)
                     (set! asked (cons question asked))
                     (if (string=? question "which module renders niri?")
                       (list (cons 'answer "It is src/heks-linux/niri.scm.")
                             (cons 'predicted-n 10) (cons 'predicted-ms 500))
                       (list (cons 'answer "Yes, go ahead.")
                             (cons 'predicted-n 5) (cons 'predicted-ms 250))))))
        (let* ((result (eval-run cases #:send send #:model "baseline"))
               (rows (assoc-ref result 'rows))
               (report (string-join (eval-report-lines result #:per-case? #t)
                                    "\n"))
               (summary (string-join (eval-report-lines result) "\n")))
          (assert-equal #:expect "baseline" #:got (assoc-ref result 'model)
            #:name "The report names the model that was measured")
          (assert-equal #:expect '(2 1 1)
            #:got (list (assoc-ref result 'cases)
                        (assoc-ref result 'passed)
                        (assoc-ref result 'failed))
            #:name "The total is the per-case pass and fail counts")
          (assert-true (and (< (abs (- (assoc-ref result 'tokens-per-second)
                                       20.0))
                               0.01)
                         #t)
            #:name "The tokens per second are the tokens over the milliseconds")
          (assert-equal #:expect (list #t #f)
            #:got (map (lambda (row) (assoc-ref row 'passed)) rows)
            #:name "Each case keeps its own verdict")
          (assert-true (contains? report "PASS factual tree-fact")
            #:name "--report prints the cases that passed")
          (assert-true (contains? report "FAIL convention rule")
            #:name "And the cases that failed")
          (assert-true (contains? summary "cases     2")
            #:name "The summary carries the total")
          (assert-true (contains? summary "tokens/s  20.0")
            #:name "And the speed")
          (assert-true (contains? summary "peak RAM")
            #:name "And the peak RAM")
          (assert-equal #:expect #f
            #:got (contains? summary "PASS factual")
            #:name "Without --report the cases are not listed"))))

    (test "A Stale Case Is Not Asked And Is Counted As Not Passing"
      (let ((asked #f))
        (let* ((case (eval-case 'stale #:kind 'factual #:question "q"
                                #:expect '(("x")) #:check (lambda () #f)))
               (result (eval-run (list case)
                                 #:send (lambda (question)
                                          (set! asked #t)
                                          (list (cons 'answer "x"))))))
          (assert-equal #:expect #f #:got asked
            #:name "The endpoint is not asked a question whose case is stale")
          (assert-equal #:expect 1 #:got (assoc-ref result 'failed)
            #:name "The stale case counts as a failure"))))

    (test "heks-model eval With No Corpus Says So And Exits Non-Zero"
      (let* ((machine (test-machine "model-eval-nothing"))
             (home (machine-home machine))
             (state (format #f "XDG_STATE_HOME=~a/.local/state" home)))
        (let ((run (machine-run machine (runner-on machine) '("eval")
                                #:env (list state))))
          (assert-equal #:expect 1 #:got (car run)
            #:name "An eval with no corpus is an error, not a zero score")
          (assert-true (contains? (cdr run) "heks-model index")
            #:name "And says the command that builds one"))))

    (test "heks-model eval With No Model Says So And Exits Non-Zero"
      (let* ((machine (test-machine "model-eval-no-model"))
             (home (machine-home machine))
             (state (format #f "XDG_STATE_HOME=~a/.local/state" home)))
        (write-text (format #f "~a/.local/state/heks-linux/model/corpus.txt" home)
                    (corpus-serialize (list (cons session-source session-doc))))
        (let ((run (machine-run machine (runner-on machine) '("eval")
                                #:env (list state))))
          (assert-equal #:expect 1 #:got (car run)
            #:name "An eval with no model installed exits non-zero")
          (assert-true (contains? (cdr run) "install-model")
            #:name "And says the command that installs one"))))

    (test "heks-model eval --report Prints Each Case And The Endpoint's Timings"
      (let* ((machine (test-machine "model-eval-cli"))
             (home (machine-home machine))
             (socket (format #f "~a/heks-linux/model.sock"
                             (machine-path machine "run")))
             (state (format #f "XDG_STATE_HOME=~a/.local/state" home))
             (stub (string-append
                    "printf '%s' '{\"choices\":[{\"message\":{\"content\":"
                    "\"The answer is niri.\"}}],"
                    "\"timings\":{\"predicted_n\":10,\"predicted_ms\":500,"
                    "\"predicted_per_second\":20.0}}'")))
        (write-text (format #f "~a/.local/state/heks-linux/model/corpus.txt" home)
                    (corpus-serialize (list (cons session-source session-doc))))
        (write-text socket "")
        (let ((run (machine-run machine (runner-on machine)
                                '("eval" "--report" "--model" "baseline")
                                #:env (list state)
                                #:stubs (list (list "curl" stub)))))
          (assert-equal #:expect 0 #:got (car run)
            #:name "An eval that ran is reported, whatever the score")
          (assert-true (contains? (cdr run) "PASS factual niri-surface")
            #:name "The cases that passed are printed with --report")
          (assert-true (contains? (cdr run) "FAIL")
            #:name "And so are the cases that failed")
          (assert-true (contains? (cdr run) "baseline")
            #:name "The model named on the command line is in the report")
          (assert-true (contains? (cdr run) "tokens/s  20.0")
            #:name "The endpoint's own timing is reported")
          (assert-true (contains? (cdr run) "peak RAM")
            #:name "And the peak RAM line is there"))
        (let ((summary (machine-run machine (runner-on machine)
                                    '("eval" "--model" "baseline")
                                    #:env (list state)
                                    #:stubs (list (list "curl" stub)))))
          (assert-true (contains? (cdr summary) "cases     ")
            #:name "Without --report the totals still print")
          (assert-equal #:expect #f
            #:got (contains? (cdr summary) "PASS factual")
            #:name "And the per-case lines do not"))))))

(define render-suite
  (suite "What A Reconfigure Writes"
    (test "A Corpus The Pins Have Moved Past Says So In The Doctor"
      (let* ((machine (test-machine "model-corpus-stale-doctor"))
             (state (format #f "~a/state" (machine-root machine))))
        (parameterize ((corpus-dir state)
                       (corpus-repositories '())
                       (corpus-tree-root (machine-root machine))
                       (model-memory-probe (lambda () 16777216))
                       (model-gpu-probe (lambda () '()))
                       (model-free-probe (lambda () (* 100 1024 1024 1024)))
                       (model-runner-dir (format #f "~a/runner" state))
                       (model-runner-stamp (format #f "~a/runner.version" state))
                       (model-weights-dir (format #f "~a/weights" state))
                       (model-runtime-root (format #f "~a/run" state)))
          (ensure-directory-tree! (corpus-dir))
          (let ((manifest (list (cons 'version 1)
                                (cons 'built "2026-01-01T00:00:00+0000")
                                (cons 'repositories
                                      (list (cons "heks-linux"
                                                  (make-string 40 #\0))))
                                (cons 'files 1)
                                (cons 'sections 1)
                                (cons 'bytes 1))))
            (call-with-output-file (corpus-manifest-file)
                                   (lambda (port) (write manifest port))))
          (let ((lines (string-join (model-doctor-lines (model-doctor-report))
                                    "\n")))
            (assert-true (contains? lines "stale: heks-linux")
              #:name "The doctor says the corpus is stale and why")))))

    (test "The Render Writes A Launcher And Downloads Nothing"
      (let ((script (model-config)))
        (assert-true (contains? script "heks-linux model")
          #:name "heks-model is a launcher that loads the module")
        (assert-true (contains? script "model-main")
          #:name "And calls its main with the command line")
        (assert-equal #:expect #f
          #:got (contains? script "curl")
          #:name "The rendered file downloads nothing")
        (assert-equal #:expect #f
          #:got (contains? script "install-vendor-release")
          #:name "And never installs the runner")
        (assert-true (contains? script "manifest-render.scm")
          #:name "And falls back to the tree's pinned render shell")
        (assert-true (contains? script "time-machine --channels")
          #:name "Through the tree's channels, not whatever guix the machine has"))
      (assert-true (and (member '(model model) (@@ (maak) home-surfaces)) #t)
        #:name "And a reconfigure renders it with the rest of the dotfiles"))))

(define (spec)
  (veritas-run #:concurrent? #f pin-suite endpoint-suite doctor-suite
    weights-suite corpus-suite retrieval-suite eval-suite reach-suite
    render-suite))
