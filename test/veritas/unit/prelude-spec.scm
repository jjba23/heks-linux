;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux prelude), the small helper layer every config
;; module is built on: list flattening, key/value rendering and the file
;; installer.

;;; Code:

(define-module (veritas unit prelude-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux dconf)
  #:use-module (json)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define scratch-dir
  (format #f "/tmp/heks-prelude-spec-~a" (getpid)))

(define (read-file path)
  (let ((port (open-input-file path)))
    (let ((contents (get-string-all port)))
      (close-port port)
      contents)))

(define (symlinked-install)
  "Install a config over a symlink and report what became of it.

Returns a list of the path's type, the contents read through the link and the
contents of the file the link points at - which is the whole question: does the
installer write through a dotfile linked into a repository, or replace the link
with a regular file?"
  (let* ((root (format #f "~a/symlinked" scratch-dir))
         (repo (format #f "~a/repo" root))
         (conf (format #f "~a/conf" root))
         (real (format #f "~a/linked.conf" repo))
         (link (format #f "~a/linked.conf" conf)))
    (ensure-directory-tree! repo)
    (ensure-directory-tree! conf)
    (call-with-output-file real
                           (lambda (port) (display "old\n" port)))
    (symlink real link)
    (install-config-file! #:name "linked.conf" #:dir conf #:contents "new\n")
    (list (stat:type (lstat link)) (read-file link) (read-file real))))

;; Computed once, at load time: the setup creates a symlink, so a second run
;; would fail on the link it made itself.
(define symlinked-install-result (symlinked-install))

(define prelude-suite
  (suite "Prelude Helper Suite"
    (test "List Flattening"
      (assert-equal #:expect '(1 2 3 4 5)
        #:got (flatten-list '(1 (2 (3 4)) 5))
        #:name "Nested lists should be flattened")
      (assert-equal #:expect '()
        #:got (flatten-list '())
        #:name "Flattening the empty list should stay empty"))

    (test "Key Value Rendering"
      (assert-equal #:expect "host=localhost\nport=80\n"
        #:got (mk-kv-conf-lines '((host . "localhost")
                                  (port . 80)))
        #:name "Pairs should render with the default template")
      (assert-equal #:expect "host = localhost\n"
        #:got (mk-kv-conf-lines '((host . "localhost"))
                                #:template
                                spaced-equal-conf-pair)
        #:name "The template should be overridable")
      (assert-equal #:expect "  color: black;\n"
        #:got (mk-kv-conf-lines '((color . "black"))
                                #:template
                                css-conf-pair)
        #:name "CSS pairs should render indented"))

    (test "Nested Structures Render As Ini Sections"
      (assert-equal #:expect "\n[settings]\nport=8080\n"
        #:got (mk-rec-kv-conf-lines '((settings
                                       (port . 8080)))
                                    #:template "~a=~a\n")
        #:name
        "A nested list should become an INI section header"))

    (test "Directory Trees Are Created Recursively"
      (ensure-directory-tree! (format #f "~a/a/b/c" scratch-dir))
      (assert-true (file-exists? (format #f "~a/a/b/c" scratch-dir))
        #:name
        "Missing parents should be created, not just the leaf")
      (assert-true (eqv? 'directory
                         (stat:type (stat (format #f "~a/a/b/c"
                                                  scratch-dir))))
        #:name "The created leaf should really be a directory"))

    (let ((target-dir (format #f "~a/installed/nested" scratch-dir)))
      (install-config-file! #:name "deep.conf"
                            #:dir target-dir
                            #:contents "hello\n")
      (test "Config Files Install Into Missing Directories"
        (assert-true (file-exists? (format #f "~a/deep.conf"
                                           target-dir))
          #:name
          "The installer should create its directory tree")
        (assert-equal #:expect "hello\n"
          #:got (read-file (format #f "~a/deep.conf"
                                   target-dir))
          #:name "The installer should write the contents")
        (assert-equal #:expect 420
          #:got (stat:perms (stat (format #f "~a/deep.conf"
                                          target-dir)))
          #:name
          "The default permissions should be #o644")))

    (test "Config Files Are Written Through Symlinks"
      (assert-equal #:expect 'symlink
        #:got (list-ref symlinked-install-result 0)
        #:name
        "A dotfile linked into a repository should stay linked")
      (assert-equal #:expect "new\n"
        #:got (list-ref symlinked-install-result 1)
        #:name
        "Reading through the link should give the new contents")
      (assert-equal #:expect "new\n"
        #:got (list-ref symlinked-install-result 2)
        #:name
        "The file the link points at should be the one rewritten"))

    (test "Executable Config Files Get Executable Permissions"
      (let ((target-dir (format #f "~a/bin" scratch-dir)))
        (install-config-file! #:name "script.sh"
                              #:dir target-dir
                              #:contents "#!/usr/bin/env bash\n"
                              #:perms 493)
        (assert-equal #:expect 493
          #:got (stat:perms (stat (format #f "~a/script.sh"
                                          target-dir)))
          #:name
          "Passing #o755 should make the file executable")))

    (test "A Render Never Reuses A Temporary Name"
      ;; The temporary file is created exclusively, so a second render of one
      ;; file cannot be handed a name that is already taken.  That is the
      ;; property the installer relies on: a parallel reconfigure renders one
      ;; file twice, and the suites render it from more than one fiber.  The
      ;; names are checked while every one of the files is still open, which a
      ;; scheme that invented its suffix could not promise.
      (let ((target (format #f "~a/exclusive.config" scratch-dir)))
        (ensure-directory-tree! (dirname target))
        (let* ((ports (map (lambda (i) (create-temp-file target))
                           (iota 16)))
               (names (map port-filename ports)))
          (assert-equal #:expect 16
            #:got (length (delete-duplicates names))
            #:name "Sixteen renders should get sixteen names")
          (assert-true (every file-exists? names)
            #:name
            "Every one of them should be a file while the others are open")
          (for-each close-port ports)
          (for-each delete-file names))))

    (test "A Render Runs Every Surface It Is Given"
      ;; The task file names surfaces as (module function) data, and the render
      ;; turns that back into a call - in parallel, because each surface waits on
      ;; a validator program and seven waits run one after another are the seven
      ;; programs, not the seven files.  DConf is the surface this test can point
      ;; at a scratch directory and then read back.
      (let ((dir (format #f "~a/surfaces" scratch-dir)))
        (parameterize ((dconf-config-dir dir))
          (render-surfaces! '((dconf dconf))))
        (assert-true
          (file-exists? (format #f "~a/~a" dir (dconf-config-filename)))
          #:name "The module's renderer ran and wrote its file")))

    (test "An Unchanged File Is Not Written Again"
      ;; A write is an inotify event, and a session's surfaces reload when their
      ;; file changes: Niri re-reads its KDL, each of the collection's programs
      ;; rebuilds, and the dock re-resolves every launcher icon.  A reconfigure
      ;; that rewrote what was already there made a machine stutter for nothing,
      ;; so a render that would write the same bytes with the same mode leaves
      ;; the file alone - timestamp, inode and all, because that is what a
      ;; watcher sees.
      (let* ((dir (format #f "~a/unchanged" scratch-dir))
             (file (format #f "~a/same.conf" dir)))
        (install-config-file! #:name "same.conf" #:dir dir
                              #:contents "stable\n")
        (let ((old (- (stat:mtime (stat file)) 1000)))
          (utime file old old)
          (install-config-file! #:name "same.conf" #:dir dir
                                #:contents "stable\n")
          (assert-equal #:expect old
            #:got (stat:mtime (stat file))
            #:name "The file keeps its timestamp when the contents match")
          (install-config-file! #:name "same.conf" #:dir dir
                                #:contents "changed\n")
          (assert-equal #:expect "changed\n"
            #:got (read-file file)
            #:name "And a different content is still written"))))

    (test "A Render Leaves Nothing Behind"
      (let ((target-dir (format #f "~a/repeated" scratch-dir)))
        (for-each (lambda (i)
                    (install-config-file! #:name "same.conf"
                                          #:dir target-dir
                                          #:contents "racy\n"))
                  (iota 16))
        (assert-equal #:expect "racy\n"
          #:got (read-file (format #f "~a/same.conf" target-dir))
          #:name "The last render should be the one on disk")
        (assert-equal #:expect '("same.conf")
          #:got (scandir target-dir
                         (lambda (name)
                           (not (member name '("." "..")))))
          #:name "No temporary file should be left beside it")))

    (test "A Message With No Catalogue Is Its Own Translation"
      ;; gettext answers with the msgid when no catalogue is installed, which
      ;; is what lets the prose be written in English and translated later.
      (assert-equal #:expect "no catalogue has this message"
        #:got (G_ "no catalogue has this message")
        #:name "An untranslated message should come back unchanged"))

    (test "The Catalogue Binds One Project Domain"
      (assert-equal #:expect "heks-linux"
        #:got text-domain
        #:name "The text domain should be the project's name")
      (let ((previous (getenv "XDG_DATA_HOME"))
            (data (format #f "~a/xdg-data" scratch-dir)))
        (setenv "XDG_DATA_HOME" data)
        (let ((answer (locale-directory)))
          (if previous
            (setenv "XDG_DATA_HOME" previous)
            (unsetenv "XDG_DATA_HOME"))
          (assert-equal #:expect (format #f "~a/locale" data)
            #:got answer
            #:name "The catalogue should live under the XDG data directory"))))

    (test "The Catalogue Compiles Where gettext Looks"
      (let ((target (format #f "~a/catalogue" scratch-dir)))
        (install-locale-catalogue #:target-dir target)
        (assert-true (file-exists? (format #f "~a/nl/LC_MESSAGES/~a.mo"
                                           target text-domain))
          #:name "po/nl.po should compile into the domain's catalogue")))

    (test "A Render With No msgfmt Keeps The Catalogue The Medium Shipped"
      ;; A machine renders its own home and it is not a development machine:
      ;; gettext's compiler is in the render shell, but the render itself runs in
      ;; the machine's own environment, and a reconfigure that died on a missing
      ;; `msgfmt' would be a desktop that never got rendered.  What it cannot
      ;; compile, it takes from the catalogue the image build already installed.
      (let* ((shipped (format #f "~a/shipped" scratch-dir))
             (target (format #f "~a/fallback" scratch-dir))
             (languages '("de" "es" "fr" "ja" "nl" "pt" "ru" "zh")))
        (for-each (lambda (language)
                    (let ((where (format #f "~a/~a/LC_MESSAGES" shipped language)))
                      (ensure-directory-tree! where)
                      (call-with-output-file (format #f "~a/~a.mo" where text-domain)
                                             (lambda (port)
                                               (display "the medium's catalogue" port)))))
                  languages)
        ;; The compiler is a name that is on no PATH rather than a PATH with
        ;; nothing on it: the suite runs its files beside each other, and an
        ;; environment one of them rewrites is an environment the others read.
        (parameterize ((system-locale-directory shipped)
                       (catalogue-compiler "msgfmt-this-tree-has-not-installed"))
          (install-locale-catalogue #:target-dir target))
        (assert-equal #:expect "the medium's catalogue"
          #:got (call-with-input-file (format #f "~a/nl/LC_MESSAGES/~a.mo"
                                              target text-domain)
                                      get-string-all)
          #:name "The catalogue the machine already has is the one it keeps")))))

;; A serializer is judged on the escaping table and not on its happy shape: a
;; document that renders every ordinary value is a document `format' already
;; rendered, and the reason to have a serializer is the value nobody typed by
;; hand - a machine name with a quote in it, a command with a backslash.
(define serializer-suite
  (suite "Serializers"
    (test "TOML Writes A Table Of Values"
      (assert-equal #:expect "[display]\nshow_time = true\nwidth = 60\n"
        #:got (serialize-toml (list (cons 'display
                                          '((show_time . #t)
                                            (width . 60)))))
        #:name "A boolean is TOML's word for it, and a number is bare"))

    (test "TOML Escapes What A Basic String Cannot Carry"
      ;; TOML forbids a raw quote, a raw backslash and every control character
      ;; but a tab inside a basic string.  Written through unescaped, one of
      ;; these is a config.toml greetd refuses to read - and the tree's only
      ;; escaper remembered two of the seven characters.
      (let ((title (string-append "he said " (string #\")
                                  "no" (string #\")
                                  " " (string #\\)
                                  " " (string #\tab)
                                  (string #\newline)
                                  (string (integer->char 1)))))
        (assert-equal
          #:expect
          (string-append "[display]\n"
                         "custom_title = \"he said \\\"no\\\" \\\\ \\t\\n\\u0001\"\n")
          #:got (serialize-toml (list (cons 'display
                                            (list (cons 'custom_title title)))))
          #:name "Every character TOML cannot carry raw gets an escape")))

    (test "TOML Keeps The Comment Block A Generated File Carries"
      (assert-equal #:expect "# generated, DO NOT EDIT!\n\n[terminal]\nvt = 1\n"
        #:got (serialize-toml (list "# generated, DO NOT EDIT!"
                                    (cons 'terminal '((vt . 1)))))
        #:name "A string element is written as it is, so the file still says it is generated"))

    (test "TOML Writes A List As An Array"
      (assert-equal #:expect "[display]\ncolumns = [20, 38, 42]\n"
        #:got (serialize-toml (list (cons 'display
                                          '((columns . (20 38 42))))))
        #:name "A list of numbers is an array, not the word a list prints as"))

    (test "JSON Escapes Every Control Character"
      ;; The break: the escaper remembered a quote, a backslash, a newline and a
      ;; tab, so a carriage return - or any other C0 character - was written raw
      ;; and the document was not JSON at all.  `heks-describe --json',
      ;; `maak surfaces --json' and `heks-pins --json' are the readers, and a
      ;; parser reading the answer back is the assertion.
      (let ((value (string-append "a" (string #\")
                                  "b" (string #\\)
                                  "c" (string #\newline)
                                  (string #\return)
                                  (string #\tab)
                                  (string (integer->char 1)))))
        (assert-equal #:expect value
          #:got (let ((document
                       (catch #t
                              (lambda ()
                                (json-string->scm
                                 (to-json (list (cons 'value value)))))
                              (lambda (key . args) #f))))
                  (and document (assoc-ref document "value")))
          #:name "What a JSON parser reads back is the string that went in")))

    (test "KDL Writes A Node Around Its Declarations"
      (assert-equal #:expect "layout {\n  gaps 10\n}"
        #:got (serialize-kdl (rul 'layout (dec 'gaps 10))
                             #:indent "  ")
        #:name "A rule opens with its selector and closes over its declarations"))

    (test "KDL Writes The Shapes A Declaration Carries"
      (assert-equal #:expect "on"
        #:got (serialize-declaration (dec 'on #t))
        #:name "A true value is the property alone, with no trailing space")
      (assert-equal #:expect ""
        #:got (serialize-declaration (dec 'off #f))
        #:name "A false value writes nothing at all")
      (assert-equal #:expect "ratio 1.0"
        #:got (serialize-declaration (dec 'ratio 1.0))
        #:name "A number is bare")
      (assert-equal #:expect "draw true"
        #:got (serialize-declaration (dec 'draw 'true))
        #:name "A symbol is KDL's own word, written as it is"))

    (test "KDL Escapes A String It Writes Into"
      ;; Niri's config is valid KDL or it is a file `niri validate' refuses, and
      ;; the validator is what gates the install: one unescaped quote is a
      ;; reconfigure that fails on a config nobody was asked to change.
      (let ((value (string-append "a" (string #\")
                                  "b" (string #\\)
                                  "c" (string #\newline)
                                  (string #\tab)
                                  (string (integer->char 1)))))
        (assert-equal #:expect "title \"a\\\"b\\\\c\\n\\t\\u{1}\""
          #:got (serialize-declaration (dec 'title value))
          #:name "A quote, a backslash, a newline, a tab and a control character are escaped")))

    (test "RON Writes A String With Its Quotes"
      ;; The player's theme is a RON document whose colours are the palette's,
      ;; and a palette is a setting a person edits: spliced between two quotes
      ;; by hand, a colour carrying one ends the string it sits in.
      (assert-equal #:expect "\"#89dceb\""
        #:got (serialize-ron "#89dceb")
        #:name "A string is a quoted RON string")
      (assert-equal #:expect "true"
        #:got (serialize-ron #t)
        #:name "A boolean is RON's own word for it")
      (assert-equal #:expect "1.5"
        #:got (serialize-ron 1.5)
        #:name "A number is bare")
      (assert-equal #:expect "[\"a\", \"Bold\"]"
        #:got (serialize-ron (list "a" "Bold"))
        #:name "A list is a RON list, each element written the same way"))

    (test "RON Escapes What Its String Cannot Carry"
      (let ((value (string-append "a" (string #\")
                                  "b" (string #\\)
                                  "c" (string #\newline)
                                  (string #\tab)
                                  (string (integer->char 1)))))
        (assert-equal #:expect "\"a\\\"b\\\\c\\n\\t\\u{1}\""
          #:got (serialize-ron value)
          #:name "A quote, a backslash, a newline, a tab and a control character are escaped")))

    (test "KDL Writes A Number As It Was Spelled"
      ;; Guile prints this value as 1.0e-4, and a config a person reads should
      ;; say 0.0001: the number travels as a `kdl-number' and is written bare.
      (assert-equal #:expect "epsilon 0.0001"
        #:got (serialize-declaration (dec 'epsilon (kdl-number "0.0001")))
        #:name "The spelling a person wrote is the spelling the file keeps"))

    (test "KDL Writes A Property Group With Its Strings Quoted Once"
      ;; A caller used to pass `"\"^kitty$\""' - quotes it had written itself,
      ;; through a serializer that quoted nothing - so the group was the one
      ;; place in the tree where a string's delimiters lived in the caller.
      (assert-equal #:expect "match namespace=\"^kitty$\""
        #:got (serialize-declaration (dec 'match
                                          (prop '((namespace "^kitty$")))))
        #:name "A string in a property group is a KDL string the serializer writes")
      (assert-equal #:expect "offset x=0 y=8"
        #:got (serialize-declaration (dec 'offset
                                          (prop '((x 0)
                                                  (y 8)))))
        #:name "A number in a property group stays bare"))))

;; ==== Machine settings ====
;;
;; `load-local-overrides' is where a machine's own settings file is read, and it
;; is the one file a person edits by hand - so it is the one file that will be
;; wrong.  Two promises are held here: a file that will not read is reported and
;; the render carries on with the tree's defaults, and a machine may keep its
;; differences in `machines/<host>/' beside the file every machine shares, with
;; the shared one winning where they disagree.
;;
;; The parameter watched is dconf's directory: one value, one setter, and no file
;; written on the way.

(define (contains? text fragment)
  "Return #t when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (with-variable name value thunk)
  "Call @var{thunk} with environment variable @var{name} set to @var{value}.

A @code{#f} value unsets it, and the previous value goes back afterwards: the
suite runs its cases in one process, and a variable one case left set is a
variable the next one reads."
  (with-environment (list (cons name value)) thunk))

(define (settings-file path contents)
  "Write a settings file holding @var{contents} at @var{path}."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path
                         (lambda (port) (display contents port))))

(define (case-config-dir name)
  "Return the scratch config directory of one case, named @var{name}."
  (format #f "~a/overrides/~a" scratch-dir name))

(define (settings-value config-dir profile)
  "Read @var{profile}'s settings for (heks-linux dconf) and report what became of it.

The answer is a three-element list: the value @code{dconf-config-dir} held, the
value @code{dconf-config-filename} held, and what was said on stderr.  A load
that raised answers @code{(raised . KEY)} in the first two places instead of
dying, so a case can assert on the failure.  The parameterization is what keeps
a settings file out of the cases after it, and both values are read inside it,
before the write the file makes is undone."
  (let ((said (open-output-string)))
    (list (parameterize ((dconf-config-dir (dconf-config-dir))
                         (dconf-config-filename (dconf-config-filename))
                         (current-error-port said))
            (with-variable "XDG_CONFIG_HOME" config-dir
                           (lambda ()
                             (catch #t
                                    (lambda ()
                                      (load-local-overrides
                                       '(heks-linux dconf)
                                       profile)
                                      (cons (dconf-config-dir)
                                            (dconf-config-filename)))
                                    (lambda (key . args)
                                      (cons (cons 'raised key)
                                            (cons 'raised key)))))))
          (get-output-string said))))

(define (settings-cases)
  (suite "A Machine's Settings File"
    ;; Sequential, and not for speed: every case here sets $XDG_CONFIG_HOME (and
    ;; one sets $HEKS_MACHINE) for the duration of a load, and the runner spreads
    ;; tests over fibers - two cases at once would each read the other's
    ;; directory, and the failure would move between runs.
    #:concurrent? #f
    (test "A Stray Paren Does Not Stop The Render"
      ;; A render is one Guile process for every surface, so a file that aborts
      ;; it leaves every surface after it unwritten and the person who edited
      ;; the file is shown a backtrace that does not name it.
      (let* ((dir (case-config-dir "stray-paren"))
             (profile 'stray-paren-settings)
             (file (format #f "~a/heks-linux/~a.scm" dir profile))
             (answer (begin
                       (settings-file
                        file
                        "(dconf-config-dir \"/tmp/from-a-broken-file\"\n")
                       (settings-value dir profile))))
        (assert-equal #:expect (dconf-config-dir)
          #:got (car (list-ref answer 0))
          #:name "The parameter the file meant to set keeps its default")
        (assert-true (contains? (list-ref answer 1) file)
          #:name "The report names the file a person has to fix")
        (assert-true (contains? (list-ref answer 1) "unexpected end of input")
          #:name "And the form the reader could not read")))

    (test "A Setter The Module Does Not Have Is A Report, Not A Stop"
      (let* ((dir (case-config-dir "unbound-setter"))
             (profile 'unbound-settings)
             (answer (begin
                       (settings-file
                        (format #f "~a/heks-linux/~a.scm" dir profile)
                        "(no-such-setting \"x\")\n")
                       (settings-value dir profile))))
        (assert-equal #:expect (dconf-config-dir)
          #:got (car (list-ref answer 0))
          #:name "A typo in a setter leaves the tree's default in place")
        (assert-true (contains? (list-ref answer 1) "no-such-setting")
          #:name "And the report names the form that was not there")))

    (test "A Task Can Make The Same File Fatal"
      ;; A desktop rendered with defaults nobody asked for is worse than a task
      ;; that stops, for the task that would rather know.  The environment and
      ;; the parameter are bound inside the thunk: `assert-error' runs it when
      ;; the assertion runs, not where it is written.
      (let ((dir (case-config-dir "strict")))
        (settings-file (format #f "~a/heks-linux/strict-settings.scm" dir)
                       "(no-such-setting \"x\")\n")
        (assert-error (lambda ()
                        (with-variable "XDG_CONFIG_HOME" dir
                                       (lambda ()
                                         (parameterize ((local-overrides-strict?
                                                         #t))
                                           (load-local-overrides
                                            '(heks-linux dconf)
                                            'strict-settings)))))
          #:name "The parameter makes the same file raise")
        (assert-error (lambda ()
                        (with-variable "XDG_CONFIG_HOME" dir
                                       (lambda ()
                                         (with-variable "HEKS_STRICT_SETTINGS"
                                                        "1"
                                                        (lambda ()
                                                          (load-local-overrides
                                                           '(heks-linux dconf)
                                                           'strict-settings))))))
          #:name "And the variable does too, for a task with no Scheme to edit")))

    ;; The machine's own directory: config travels by git, one directory per
    ;; machine, so a machine's differences are files in a repository rather than
    ;; edits made on the machine - and the file every machine shares has the
    ;; last word where the two disagree.

    (test "A File Under machines/<host>/ Is The Machine's, And It Is Read"
      (let* ((dir (case-config-dir "machine-only"))
             (profile 'machine-settings))
        (settings-file (format #f "~a/heks-linux/machines/laptop/~a.scm"
                               dir profile)
                       "(dconf-config-dir \"/tmp/the-machine-s-value\")\n")
        (assert-equal #:expect "/tmp/the-machine-s-value"
          #:got (car (list-ref (with-variable "HEKS_MACHINE" "laptop"
                                              (lambda ()
                                                (settings-value dir profile)))
                               0))
          #:name "The machine's own file is read")))

    (test "The Machine's File Wins Where Both Set The Same Parameter"
      (let* ((dir (case-config-dir "machine-wins"))
             (profile 'machine-wins-settings))
        (settings-file (format #f "~a/heks-linux/machines/laptop/~a.scm"
                               dir profile)
                       "(dconf-config-dir \"/tmp/the-machine-s-value\")\n")
        (settings-file (format #f "~a/heks-linux/~a.scm" dir profile)
                       (string-append "(dconf-config-dir \"/tmp/the-plain-file-s-value\")\n"
                                      "(dconf-config-filename \"the-plain-file-ran\")\n"))
        (let ((answer (with-variable "HEKS_MACHINE" "laptop"
                                     (lambda ()
                                       (settings-value dir profile)))))
          (assert-equal #:expect "/tmp/the-machine-s-value"
            #:got (car (list-ref answer 0))
            #:name "The machine's file is the later word")
          (assert-equal #:expect "the-plain-file-ran"
            #:got (cdr (list-ref answer 0))
            #:name "And the file every machine shares was read before it, not instead"))))

    (test "HEKS_MACHINE Selects The Directory"
      (let* ((dir (case-config-dir "machine-selects"))
             (profile 'selects-settings)
             (host (heks-machine)))
        (settings-file (format #f "~a/heks-linux/machines/laptop/~a.scm"
                               dir profile)
                       "(dconf-config-dir \"/tmp/the-laptop-s-value\")\n")
        (settings-file (format #f "~a/heks-linux/machines/~a/~a.scm"
                               dir host profile)
                       "(dconf-config-dir \"/tmp/the-host-s-value\")\n")
        (assert-equal #:expect "/tmp/the-laptop-s-value"
          #:got (car (list-ref (with-variable "HEKS_MACHINE" "laptop"
                                              (lambda ()
                                                (settings-value dir profile)))
                               0))
          #:name "The directory is the one the variable names")
        (assert-equal #:expect "/tmp/the-host-s-value"
          #:got (car (list-ref (with-variable "HEKS_MACHINE" #f
                                              (lambda ()
                                                (settings-value dir profile)))
                               0))
          #:name "And the machine's own name when nothing names one")
        (assert-equal #:expect "laptop"
          #:got (with-variable "HEKS_MACHINE" "laptop" heks-machine)
          #:name "heks-machine is the name the variable names")
        (assert-equal #:expect (string-trim-right (gethostname) #\nul)
          #:got (with-variable "HEKS_MACHINE" #f heks-machine)
          #:name "And the hostname, as Guile returns it, when it names none")))

    (test "No Machine Directory Is The Normal Case, And Silent"
      (let ((answer (settings-value (case-config-dir "silent") 'silent-settings)))
        (assert-equal #:expect (dconf-config-dir)
          #:got (car (list-ref answer 0))
          #:name "There is nothing to read, and that is not a failure")
        (assert-true (not (contains? (list-ref answer 1) "machines"))
          #:name "And a directory that is not there is not said")))

    (test "A Render For Another Machine Reads Neither File"
      (let* ((dir (case-config-dir "another-machine"))
             (profile 'another-settings))
        (settings-file (format #f "~a/heks-linux/machines/laptop/~a.scm"
                               dir profile)
                       "(dconf-config-dir \"/tmp/the-machine-s-value\")\n")
        (settings-file (format #f "~a/heks-linux/~a.scm" dir profile)
                       "(dconf-config-dir \"/tmp/the-plain-file-s-value\")\n")
        (assert-equal #:expect (dconf-config-dir)
          #:got (car (list-ref (with-variable "HEKS_MACHINE" "laptop"
                                              (lambda ()
                                                (parameterize ((local-overrides? #f))
                                                  (settings-value dir profile))))
                               0))
          #:name "A render for another machine reads neither file")))))

;;; A render prints exactly one file on standard output, and the install pages
;;; pipe that straight into the file's path - `guile -c '(display
;;; (greetd-config))' | sudo tee /etc/greetd/config.toml'.  The logger holds the
;;; port it was built with, so no parameterization here can move it: the only
;;; honest way to ask what a reader would get is to run the render in a child,
;;; with the two streams apart.

(define (slurp-port port)
  "Return everything left to read on @var{port}, as a string."
  (let loop ((lines '()) (line (read-line port)))
    (if (eof-object? line)
      (string-concatenate-reverse lines)
      (loop (cons (string-append line "\n") lines) (read-line port)))))

(define (render-in-a-child config-dir expression)
  "Return @code{(STANDARD-OUTPUT . STANDARD-ERROR)} of @var{expression}.

The child runs with @var{config-dir} as its @env{XDG_CONFIG_HOME}, so it reads
the settings this case wrote and nothing of the machine's own.  The variable is
set by the child's own first form and not by the parent before the fork: the
runner has every case of the suite in flight at once, and a child forked while
another case held @env{XDG_CONFIG_HOME} read that case's settings - a render
with no @code{vt} in it, which is the failure this case was written to catch."
  (let ((error-file (format #f "~a/stderr" config-dir)))
    (let ((output (with-error-to-file
                   error-file
                   (lambda ()
                     (let ((port (open-pipe* OPEN_READ "guile" "-L" "./src" "-c"
                                             (format #f "(putenv ~s) ~a"
                                                     (format #f "XDG_CONFIG_HOME=~a"
                                                             config-dir)
                                                     expression))))
                       (let ((text (slurp-port port)))
                         (close-pipe port)
                         text))))))
      (cons output (call-with-input-file error-file slurp-port)))))

(define (render-stream-cases)
  (suite "The Render's Own Stream"
    (test "A Log Line Never Lands In The File A Page Pipes"
      ;; The reader of the Debian and Void pages writes a settings file first and
      ;; then renders, which is exactly when the loader has something to say.  A
      ;; log line in that pipe is a greetd config that will not parse, and the
      ;; page would be blamed for it.  The loader's own lines are debug now, so a
      ;; default render is quiet; asking for debug puts them on the error port.
      (let* ((dir (case-config-dir "render-stream"))
             (settings (format #f "~a/heks-linux/greeter-settings.scm" dir)))
        (settings-file settings "(greeter-vt 3)\n")
        (let ((answer (render-in-a-child
                       dir
                       "(display ((@ (heks-linux greeter) greetd-config)))"))
              (debug
               (render-in-a-child
                dir
                "(putenv \"SCRIBA_LOG_LEVEL=debug\")
                 (display ((@ (heks-linux greeter) greetd-config)))")))
          (assert-true (contains? (car answer) "vt = 3")
            #:name "The rendered file reaches standard output")
          (assert-true (not (contains? (car answer) "load-local-overrides"))
            #:name "And no log line does")
          (assert-true (not (contains? (cdr answer) "load-local-overrides"))
            #:name "The loader is quiet at the default level")
          (assert-true (not (contains? (car debug) "load-local-overrides"))
            #:name "Debug lines still stay off the rendered file")
          (assert-true (contains? (cdr debug) "load-local-overrides")
            #:name "And at debug level they reach the error port"))))))

(define (spec)
  (veritas-run prelude-suite
    serializer-suite
    (settings-cases)
    (render-stream-cases)))
