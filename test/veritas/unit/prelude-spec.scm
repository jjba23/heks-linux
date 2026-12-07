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
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux dconf)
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

(define (spec)
  (veritas-run prelude-suite serializer-suite))
