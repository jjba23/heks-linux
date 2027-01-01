;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The corpus the local model reads: what a useful answer about this tree is
;; allowed to come from.
;;
;; The model is not fine-tuned to know this desktop - that is a second gear and
;; a much later one.  The cheap gear is the text: the pages that already explain
;; the desktop, the docstrings that already say why a procedure exists, and the
;; repositories the desktop is built from.  `heks-model index' turns that into one
;; file under the state directory, plus a manifest that stamps every repository
;; with the commit it was read at.
;;
;; @heading What is read
;;
;; This tree, always: @file{docs/*.org}, @file{README.org}, @file{VISION.md},
;; @file{AGENTS.md}, @file{NEWS.org} (the newest
;; @code{corpus-news-releases} releases, not the whole history),
;; @file{HACKING.org}, and the docstring of every procedure the modules under
;; @file{src/} define.  Then the repositories the desktop is built from - the
;; writing, the desktop's own programs, the collection and the Lisp projects - as
;; one list, pinned to a commit each, so two machines that ran the index read the
;; same bytes.
;;
;; What no model needs is left out: @file{.git}, build output, @file{dist},
;; @file{reports}, images and binaries, files over @code{corpus-max-file-bytes},
;; and anything shaped like a secret (@file{.env}, key files).
;;
;; @heading Where it lives
;;
;; The corpus and its manifest are state, under
;; @file{$XDG_STATE_HOME/heks-linux/model/}; the shallow checkouts are cache,
;; under @file{$XDG_CACHE_HOME/heks-linux/model/sources/}.  A second run with
;; the pins unmoved writes nothing and fetches nothing, and a manifest naming a
;; commit the pins have moved past is reported stale.

;;; Code:

(define-module (heks-linux model corpus)
  #:declarative? #t
  #:use-module (heks-linux command)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (corpus-dir
            corpus-sources-dir
            corpus-file
            corpus-manifest-file
            corpus-pinned
            corpus-news-releases
            corpus-max-file-bytes
            corpus-tree-root
            corpus-checkout-directory
            corpus-repositories
            corpus-repository-base
            corpus-repository-url
            corpus-skip-directories
            corpus-secret-name?
            corpus-text-file?
            corpus-text-sections
            corpus-scm-sections
            corpus-file-sections
            corpus-tree-sections
            corpus-this-tree-sections
            corpus-serialize
            corpus-parse
            corpus-sections
            corpus-read-manifest
            corpus-stale-reports
            corpus-state
            corpus-checkout
            corpus-index))

;; --- What this tree's own pages and repositories are ---

(define (corpus-home)
  "Return the home directory the corpus is placed under."
  (or (getenv "HOME") "/tmp"))

(define corpus-dir
  (make-parameter
   (format #f "~a/heks-linux/model"
           (xdg-directory "XDG_STATE_HOME"
                          (format #f "~a/.local/state" (corpus-home))))))

(define corpus-sources-dir
  (make-parameter
   (format #f "~a/heks-linux/model/sources"
           (xdg-directory "XDG_CACHE_HOME"
                          (format #f "~a/.cache" (corpus-home))))))

(define (corpus-file)
  "Return the path of the one corpus file."
  (format #f "~a/corpus.txt" (corpus-dir)))

(define (corpus-manifest-file)
  "Return the path of the manifest that stamps the corpus."
  (format #f "~a/corpus.manifest" (corpus-dir)))

(define (corpus-checkout-directory)
  "Return the checkout this tree is in: @env{HEKS_LINUX_CLONE}, or the working
directory when the launcher named none.

The launcher resolves the checkout before it starts an interpreter, so a command
typed in the account's home still reads the tree it belongs to rather than the
directory it was typed in.  That is the whole of the answer: no search and no
guess."
  (let ((clone (getenv "HEKS_LINUX_CLONE")))
    (if (and clone (not (string=? clone ""))) clone (getcwd))))

(define corpus-tree-root
  (make-parameter (corpus-checkout-directory)))

(define corpus-news-releases
  (make-parameter 5))

(define corpus-max-file-bytes
  (make-parameter (* 256 1024)))

(define corpus-repository-base
  (make-parameter "https://github.com/jjba23/"))

(define (corpus-repository-url name)
  "Return the clone URL of the repository @var{name}."
  (format #f "~a~a" (corpus-repository-base) name))

;; The repositories the model reads besides this tree, each pinned to a commit.
;; The list is the whole of it: a repository is cloned shallow at the commit
;; named here, so two machines that ran the index read the same bytes, and a pin
;; that moves is a stale manifest until the index runs again.
(define corpus-repositories
  (make-parameter
   '(("jointhefreeworld" . "fe85138024ca78c06e4b4d254e0aa2b2cbdefa3e")
     ("guix-jointhefreeworld" . "8ebfc672387fcbecf1e47bbcc4e5ac9378b1b833")
     ("nix-jointhefreeworld" . "e41bf91c634ac03aa89e719118112db0608dde06")
     ("heks-emacs" . "f2efc5979d7be60e31fbc7edc5d2bb42852be5bd")
     ("heks-bash" . "7774a8ef9c3e38afa792f90eef9f621929cb5e0e")
     ("heks-vps" . "3787867c3fe75c53bb9f91d109dc0f48b5dbe171")
     ("balkr" . "c75120644ec09cccf3633f7fc64d994c324002bb")
     ("gagn" . "88717786929df2d80dd9ea731196e3c5889ac1b6")
     ("gna" . "3c19e1a4b51ccf12f51b865ecbe6be52087fdbc3")
     ("skyla" . "72e5a035c663117d8a2dfd742715c1473130baf7")
     ("kveld" . "2168d6b961582f1b2cbe257e3de270d3a0f01565")
     ("loka" . "a7517a17856d3b3b8c05b3f8e873334cafae68da")
     ("hittir" . "463fc7e7e72a6a8168340306d64c01f2729dde84")
     ("auga-lens" . "d1f760e7f2e7ab6506ee697809d457b249bd8b28")
     ("heill" . "bf664c637940d4f80d2e17b775eba7c6e27ac776")
     ("lambdock" . "e12fcec329c40fd18a62d08879a3338f98ff0591")
     ("vindauga" . "29fa129d1ebb25b0713ca35b2a33cefd4de5d995")
     ("maak" . "35dd460cf68fb3fac19af4683325c1e8d38097d2")
     ("veritas" . "2b6d4852bd442297faf01dd67fe90ec1efd6bafb")
     ("sift" . "088b1c22481ba0f317cbe5b906fc0d75e42babe8")
     ("scriba" . "c3ca69a3ae1545965a01fa7338a7c44a56162d57")
     ("guile-dokgen" . "c638a549a1e9b138a45da6f5932901c3ed16301e")
     ("guile-openapi-generator" . "046d218776ff6dc69581eb7386cb1a5b6a281da8")
     ("ggg" . "e8f5bc917d80b31adf691f0c1475deb0a81ff806")
     ("skapa" . "f3f7a0213e17c05e304897184a27c95b36268a72")
     ("araneola" . "1721ad66ffe79c6df4cfc105a5a61852babcd1c6")
     ("iter-vitae" . "be3b6f61a5237418b58bdd8caf06c6a32da2e332")
     ("lenkesamler" . "f7c2683b730447e4055f881c879a551a6e8b4d20")
     ("mutastructura" . "add161933e4bd84da93969eb6d8198cd2b550c7e")
     ("mimir" . "4ea12929c3c1b3000af0d1e02bb89ad5ad728103")
     ("orgwebalchemy" . "afb3fa981b42960d399ff5549a6f960c2602fbb6")
     ("byggsteg" . "f96e5725e54224b07f1369ebef7a27341b51cec1")
     ("anansi" . "8cb787f1fda75384af38e77a747724870eabd3c0")
     ("wikimusic" . "8a2ad938d4780aab480bf6c23048b726eceedefc")
     ("lucidplan" . "a3ad06bb178e0a05d795f36e245c03b40a123fe4")
     ("hygguile" . "47df43c7c95f26a3f3afdebd75f7362785bafdce")
     ("torikomi" . "220279ca2a9f403021e8feade451c3c8e4841c3b")
     ("symbanta" . "46d0e1cafa4c69caf59dba303b6746aa52623838")
     ("bragi.el" . "6777fbc4d633bdac6c72f6140dff0e371197c68a")
     ("maak.el" . "e79372c39c85ffa5b124fa3fdd7c450ffd8d16c1")
     ("welkomscherm.el" . "f3f843e3e7e029911ad5b639ad635af1ce3c0f68")
     ("modusregel" . "5ea7f5b70509e28fbf95f3642f242eddbdee2002"))))

;; --- What is read, and what is skipped ---

(define (corpus-skip-directories)
  "Return the directories no corpus reads: history, build output and images."
  '(".git" "dist" "reports" "doc" "node_modules" "target" "build" "out"
    ".cache" ".direnv" "__pycache__" "vendor"))

(define corpus-text-extensions
  '("org" "md" "scm" "el" "sh" "bash" "txt" "ron" "kdl" "ini" "toml" "yaml"
    "yml" "json" "css" "nix" "xml" "desktop" "service" "conf" "cfg"))

(define (corpus-secret-name? name)
  "Return @code{#t} when @var{name} is shaped like a secret no corpus reads.

The corpus is text a person could have read anyway; a key file or an
@file{.env} is the one thing in a repository that was never meant to be pasted
into a prompt."
  (or (string=? name ".env")
    (string-prefix? ".env." name)
    (string-prefix? "id_rsa" name)
    (string-prefix? "id_ed25519" name)
    (string=? name "secrets")
    (string-suffix-ci? ".key" name)
    (string-suffix-ci? ".pem" name)
    (string-suffix-ci? ".p12" name)
    (string-suffix-ci? ".pfx" name)
    (string-suffix-ci? ".gpg" name)
    (string-suffix-ci? ".keystore" name)))

(define (corpus-extension name)
  "Return @var{name}'s extension, lower case, or @code{#f} when it has none."
  (let ((dot (string-index-right name #\.)))
    (and dot (> dot 0) (string-downcase (substring name (1+ dot))))))

(define (corpus-text-file? name)
  "Return @code{#t} when @var{name} is a file a corpus reads as text."
  (let ((extension (corpus-extension name)))
    (and extension (member extension corpus-text-extensions) #t)))

(define (corpus-read-text path)
  "Return the text of @var{path}, or @code{#f} when it cannot be read."
  (catch #t
         (lambda () (call-with-input-file path get-string-all))
         (lambda _ #f)))

(define (corpus-directory? path)
  "Return @code{#t} when @var{path} is a directory."
  (catch #t
         (lambda () (eq? 'directory (stat:type (stat path))))
         (lambda _ #f)))

;; --- Turning files into sections ---

(define (corpus-org-heading? line)
  "Return @code{#t} when @var{line} starts an Org heading."
  (let ((length (string-length line)))
    (and (> length 0)
      (char=? (string-ref line 0) #\*)
      (or (= length 1)
        (let ((next (string-ref line 1)))
          (or (char=? next #\space) (char=? next #\*)))))))

(define (corpus-drop-leading line character)
  "Return @var{line} without the run of @var{character} at its start."
  (let loop ((index 0))
    (if (and (< index (string-length line))
          (char=? (string-ref line index) character))
      (loop (+ index 1))
      (substring line index))))

(define (corpus-markdown-heading? line)
  "Return @code{#t} when @var{line} starts a Markdown heading."
  (and (string-prefix? "#" line)
    (let ((rest (corpus-drop-leading line #\#)))
      (or (string-null? rest) (char=? (string-ref rest 0) #\space)))))

(define (corpus-heading-title line kind)
  "Return the title of the heading @var{line}, without its markers."
  (string-trim-both
   (corpus-drop-leading line (if (eq? kind 'org) #\* #\#))))

(define (corpus-flush-section source anchor lines sections)
  "Return @var{sections} with the lines collected as the section before @var{anchor}."
  (let ((body (string-trim-both (string-join (reverse lines) "\n"))))
    (if (string-null? body)
      sections
      (cons (cons (if anchor (format #f "~a#~a" source anchor) source) body)
            sections))))

(define (corpus-text-sections source text kind)
  "Split @var{text} into sections at the headings of @var{kind}.

@var{kind} is @code{'org} or @code{'markdown}.  Each section is the pair
@code{(SOURCE#HEADING . TEXT)}, and the text before the first heading is a
section of its own when it has any words in it."
  (let loop ((lines (string-split text #\newline))
             (anchor #f)
             (collected '())
             (sections '()))
    (cond
      [(null? lines)
       (reverse (corpus-flush-section source anchor collected sections))]
      [(if (eq? kind 'org)
         (corpus-org-heading? (car lines))
         (corpus-markdown-heading? (car lines)))
       (loop (cdr lines)
             (corpus-heading-title (car lines) kind)
             '()
             (corpus-flush-section source anchor collected sections))]
      [else
        (loop (cdr lines) anchor (cons (car lines) collected) sections)])))

(define (corpus-scm-sections source text)
  "Return one section per docstring @var{text}'s Scheme definitions carry.

The form is read rather than matched with a pattern: a docstring is the first
string of a procedure or variable definition, and Guile already knows how to
read its own source."
  (let ((forms (catch #t
                      (lambda ()
                        (call-with-input-string text
                          (lambda (port)
                            (let loop ((collected '()))
                              (let ((form (read port)))
                                (if (eof-object? form)
                                  (reverse collected)
                                  (loop (cons form collected))))))))
                      (lambda _ '()))))
    (filter-map
     (lambda (form)
       (and (pair? form)
         (memq (car form) '(define define*))
         (let* ((target (and (pair? (cdr form)) (cadr form)))
                (rest (cddr form))
                (doc (and (pair? rest) (string? (car rest)) (car rest)))
                (name (cond
                        [(pair? target)
                         (and (symbol? (car target)) (car target))]
                        [(symbol? target) target]
                        [else #f])))
           (and doc name (or (pair? target) (pair? (cdr rest)))
             (cons (format #f "~a#~a" source (symbol->string name))
                   (string-trim-both doc))))))
     forms)))

(define (corpus-file-sections repository root relative)
  "Return the sections @file{@var{root}/@var{relative}} contributes.

The section's source is @code{@var{repository}:@var{relative}} - with the
heading or the procedure name after a @code{#} - so an answer can say where it
came from.  A file no corpus reads contributes no sections rather than a
failure, because a walk does not have to ask twice."
  (let* ((path (format #f "~a/~a" root relative))
         (name (basename relative))
         (size (catch #t
                      (lambda () (stat:size (stat path)))
                      (lambda _ (corpus-max-file-bytes)))))
    (if (or (corpus-secret-name? name)
          (not (corpus-text-file? name))
          (> size (corpus-max-file-bytes)))
      '()
      (let ((text (corpus-read-text path))
            (source (format #f "~a:~a" repository relative)))
        (if text
          (let ((extension (corpus-extension name)))
            (cond
              [(string=? extension "org")
               (corpus-text-sections source text 'org)]
              [(string=? extension "md")
               (corpus-text-sections source text 'markdown)]
              [(string=? extension "scm")
               (corpus-scm-sections source text)]
              [else
                (let ((body (string-trim-both text)))
                  (if (string-null? body)
                    '()
                    (list (cons source body))))]))
          '())))))

(define (corpus-directory-names directory predicate)
  "Return the names @var{predicate} accepts in @var{directory}, or @code{'()}.

@command{scandir} answers @code{#f} for a directory it cannot open - one that is
not there, which is a tree with no @file{src/}, or one this account may not read -
and a walk reads that as a directory with nothing in it.  Handing the @code{#f}
on to @code{append-map} was an index that stopped with \"Wrong type argument:
#f\" on a machine whose tree was not where the command was typed."
  (let ((names (catch #t
                      (lambda () (scandir directory predicate))
                      (lambda _ #f))))
    (if names names '())))

(define (corpus-walk root relative)
  "Return the relative paths under @var{root}/@var{relative} a corpus reads."
  (let ((directory (if (string-null? relative)
                     root
                     (format #f "~a/~a" root relative))))
    (append-map
     (lambda (name)
       (let ((child (if (string-null? relative)
                      name
                      (format #f "~a/~a" relative name)))
             (path (format #f "~a/~a" directory name)))
         (cond
           [(member name '("." "..")) '()]
           [(member name (corpus-skip-directories)) '()]
           [(corpus-directory? path) (corpus-walk root child)]
           [(corpus-secret-name? name) '()]
           [(corpus-text-file? name) (list child)]
           [else '()])))
     (corpus-directory-names directory (lambda (name)
                                         (not (member name '("." ".."))))))))

(define (corpus-tree-sections root repository)
  "Return the sections of every readable file under @var{root}.

@var{repository} is the name each section's source starts with."
  (append-map (lambda (relative)
                (corpus-file-sections repository root relative))
              (corpus-walk root "")))

(define (corpus-path-names root directory predicate)
  "Return the names @var{predicate} accepts in @var{root}/@var{directory}."
  (filter predicate
          (corpus-directory-names (format #f "~a/~a" root directory)
                                  (lambda (name)
                                    (not (member name '("." "..")))))))

(define (corpus-news-excerpt text)
  "Return the newest @code{corpus-news-releases} release sections of @var{text}.

NEWS.org is the whole history of the tree, and a model needs the recent
releases rather than every one of them.  A release is a top-level @code{*}
heading; the preamble before the first one is kept."
  (let loop ((lines (string-split text #\newline)) (kept '()) (releases 0))
    (cond
      [(null? lines) (string-join (reverse kept) "\n")]
      [(string-prefix? "* " (car lines))
       (if (>= releases (corpus-news-releases))
         (string-join (reverse kept) "\n")
         (loop (cdr lines) (cons (car lines) kept) (1+ releases)))]
      [else (loop (cdr lines) (cons (car lines) kept) releases)])))

(define (corpus-this-tree-sections root)
  "Return the sections this tree contributes: pages, notes and docstrings.

Exactly the text this project is written in: the manual's pages, the front
door, the vision and agent rules, the hacking guide, the newest releases, and
the docstring of every definition under @file{src/}."
  (let* ((page (lambda (relative)
                 (corpus-file-sections "heks-linux" root relative)))
         (docs (append-map (lambda (name)
                             (page (format #f "docs/~a" name)))
                           (corpus-path-names root "docs"
                                              (lambda (name)
                                                (string-suffix? ".org" name)))))
         (news (let ((path (format #f "~a/NEWS.org" root)))
                 (let ((text (corpus-read-text path)))
                   (if (and text (file-exists? path))
                     (corpus-text-sections "heks-linux:NEWS.org"
                                           (corpus-news-excerpt text)
                                           'org)
                     '()))))
         (docstrings
          (append-map
           (lambda (relative)
             (let* ((path (format #f "~a/~a" root relative))
                    (text (corpus-read-text path)))
               (if text
                 (corpus-scm-sections (format #f "heks-linux:~a" relative) text)
                 '())))
           (filter (lambda (relative) (string-suffix? ".scm" relative))
                   (corpus-walk root "src")))))
    (append docs
            (page "README.org")
            (page "VISION.md")
            (page "AGENTS.md")
            (page "HACKING.org")
            news
            docstrings)))

;; --- The corpus file and its manifest ---

(define (corpus-serialize sections)
  "Return @var{sections} as the text of the corpus file."
  (string-join
   (map (lambda (section)
          (format #f "==== ~a ====\n~a\n" (car section) (cdr section)))
        sections)
   "\n"))

(define (corpus-header-source line)
  "Return the source a section header @var{line} names, or @code{#f}."
  (and (string-prefix? "==== " line)
    (string-suffix? " ====" line)
    (>= (string-length line) 10)
    (substring line 5 (- (string-length line) 5))))

(define (corpus-parse text)
  "Return the sections of the corpus @var{text}, in the order they were written.

The inverse of @code{corpus-serialize}: a header line names the section that
follows it, and everything up to the next header is that section's text."
  (let loop ((lines (string-split text #\newline))
             (source #f)
             (collected '())
             (sections '()))
    (define (flush)
      (if source
        ;; `string-copy' detaches the header (and the body) from the one big
        ;; corpus text they were sliced out of: a shared substring makes every
        ;; later `string-downcase' walk the whole file's buffer.
        (cons (cons (string-copy source)
                    (string-copy
                     (string-trim-both (string-join (reverse collected) "\n"))))
              sections)
        sections))
    (cond
      [(null? lines) (reverse (flush))]
      [(corpus-header-source (car lines))
       (loop (cdr lines)
             (corpus-header-source (car lines))
             '()
             (flush))]
      [else (loop (cdr lines) source (cons (car lines) collected) sections)])))

(define (corpus-sections)
  "Return the sections of the corpus file, or @code{#f} when it has not been built."
  (let ((path (corpus-file)))
    (if (file-exists? path)
      (let ((text (corpus-read-text path)))
        (and text (corpus-parse text)))
      #f)))

(define (corpus-file-count sections)
  "Return how many distinct files @var{sections} were read from."
  (length
   (delete-duplicates
    (map (lambda (section)
           (let ((source (car section)))
             (let ((at (string-index source #\#)))
               (if at (substring source 0 at) source))))
         sections))))

(define (corpus-timestamp)
  "Return the current local time as an ISO 8601 string."
  (strftime "%Y-%m-%dT%H:%M:%S%z" (localtime (current-time))))

(define (corpus-tree-commit)
  "Return this tree's commit, or @code{#f} when it is not a work tree."
  (command-output (list "git" "-C" (corpus-tree-root) "rev-parse" "HEAD")))

(define (corpus-pinned)
  "Return this tree followed by the pinned repositories, as @code{(NAME . COMMIT)}."
  (cons (cons "heks-linux" (corpus-tree-commit)) (corpus-repositories)))

(define (corpus-read-manifest)
  "Return the manifest on disk as an alist, or @code{#f} when there is none."
  (let ((path (corpus-manifest-file)))
    (if (file-exists? path)
      (catch #t
             (lambda () (call-with-input-file path read))
             (lambda _ #f))
      #f)))

(define (corpus-write-manifest manifest)
  "Write @var{manifest} beside the corpus file."
  (let ((path (corpus-manifest-file)))
    (ensure-directory-tree! (dirname path))
    (call-with-output-file path
                           (lambda (port)
                             (write manifest port)
                             (newline port)))))

(define (corpus-stale-reports manifest pins)
  "Return the @code{(NAME RECORDED CURRENT)} rows where @var{pins} moved past @var{manifest}."
  (let ((recorded (assoc-ref manifest 'repositories)))
    (filter-map
     (lambda (pin)
       (let* ((name (car pin))
              (current (cdr pin))
              (entry (assoc name recorded)))
         (cond
           [(not entry) (list name #f current)]
           [(equal? (cdr entry) current) #f]
           [else (list name (cdr entry) current)])))
     pins)))

(define (corpus-state)
  "Return what the corpus on disk says about itself, as an alist.

@code{built} is the timestamp of the manifest and @code{stale} is the names of
the repositories whose pins have moved past it; a machine that never ran the
index has no manifest and no staleness to report."
  (let ((manifest (corpus-read-manifest)))
    (if manifest
      `((built unquote (assoc-ref manifest 'built))
        (stale unquote
               (map car (corpus-stale-reports manifest (corpus-pinned)))))
      '((built . #f)
        (stale . ())))))

;; --- Checking the repositories out ---

(define (corpus-git . args)
  "Run @command{git} on @var{args} and raise when it fails."
  (let ((argv (cons "git" args)))
    (unless (zero? (command-run argv))
      (error "corpus: git failed:" argv))))

(define (corpus-checkout-from-git name commit)
  "Return the directory @var{name} is checked out at @var{commit}.

Nothing is fetched when the checkout is already at @var{commit}: a second index
run reads the sources that are there.  A checkout missing the commit fetches
that one commit, shallow, and checks it out detached."
  (let* ((base (corpus-sources-dir))
         (directory (format #f "~a/~a" base name))
         (url (corpus-repository-url name)))
    (ensure-directory-tree! base)
    (unless (file-exists? directory)
      (corpus-git "clone" "-q" "--depth" "1" url directory))
    (let ((head (command-output (list "git" "-C" directory "rev-parse" "HEAD"))))
      (unless (equal? head commit)
        (unless (zero? (car (command-capture
                             (list "git" "-C" directory "cat-file" "-e"
                                   (format #f "~a^{commit}" commit)))))
          (corpus-git "-C" directory "fetch" "-q" "--depth" "1" "origin" commit))
        (corpus-git "-C" directory "checkout" "-q" commit)))
    directory))

;; The checkout step is a parameter because the suite has no `git`: a case
;; hands `corpus-index` a directory it prepared and the index reads it the same
;; way it reads a shallow clone.
(define corpus-checkout
  (make-parameter corpus-checkout-from-git))

;; --- The index ---

(define* (corpus-index #:key (force? #f) (port (current-output-port)))
  "Build the corpus, or say it is current and write nothing.

Returns @code{#t} when it wrote the corpus and the manifest, and @code{#f} when
the manifest and the pins agree and nothing was written.  @var{force?} rewrites
anyway.  What it read is printed to @var{port}, one line per repository.

@example
(corpus-index)
@end example"
  (let* ((pins (corpus-pinned))
         (manifest (corpus-read-manifest))
         (stale (and manifest (corpus-stale-reports manifest pins))))
    (if (and (not force?) manifest (file-exists? (corpus-file)) (null? stale))
      (begin
        (format port "corpus is current: built ~a from ~a section(s)~%"
                (assoc-ref manifest 'built)
                (assoc-ref manifest 'sections))
        #f)
      (let* ((tree (corpus-tree-root))
             (tree-sections (corpus-this-tree-sections tree))
             (repository-sections
              (append-map
               (lambda (pin)
                 (let* ((name (car pin))
                        (commit (cdr pin))
                        (directory ((corpus-checkout) name commit))
                        (sections (corpus-tree-sections directory name)))
                   (format port "read ~a at ~a: ~a section(s)~%"
                           name commit (length sections))
                   sections))
               (corpus-repositories)))
             (sections (append tree-sections repository-sections))
             (text (corpus-serialize sections))
             (stamp `((version . 1)
                      (built unquote (corpus-timestamp))
                      (repositories unquote (map (lambda (pin)
                                                   (cons (car pin) (cdr pin)))
                                                 pins))
                      (files unquote (corpus-file-count sections))
                      (sections unquote (length sections))
                      (bytes unquote (string-length text)))))
        (ensure-directory-tree! (corpus-dir))
        (call-with-output-file (corpus-file)
                               (lambda (output) (display text output)))
        (corpus-write-manifest stamp)
        (format port "wrote ~a: ~a file(s), ~a section(s), ~a byte(s)~%"
                (corpus-file)
                (assoc-ref stamp 'files)
                (assoc-ref stamp 'sections)
                (assoc-ref stamp 'bytes))
        #t))))

;;; corpus.scm ends here
