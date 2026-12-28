;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux prelude)
  #:declarative? #f
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:use-module (heks-linux command)
  #:use-module (heks-linux profile)
  #:use-module (heks-linux validation)
  #:export (xdg-directory
            G_ setup-i18n text-domain locale-directory
            system-locale-directory
            catalogue-compiler
            install-locale-catalogue
            shell-single-quote
            shell-double-quote
            syscall
            flatten-list
            spaced-conf-pair
            mk-lines
            mk-kv-conf-lines
            serialize-rec-conf-item
            mk-rec-kv-conf-lines
            serialize-toml
            serialize-ron
            rule
            make-rule
            rule?
            rule-selector
            rule-declarations
            set-rule-selector!
            declaration
            make-declaration
            declaration?
            declaration-property
            declaration-value
            prop
            make-declaration-prop
            declaration-prop
            declaration-prop-props
            rul
            dec
            kdl-number
            kdl-number?
            kdl-string-escape
            serialize-declaration
            serialize-kdl
            spaced-equal-conf-pair
            equal-conf-pair
            equal-conf-quote-value-pair
            load-local-overrides
            local-overrides?
            local-overrides-strict?
            heks-machine
            dry-run?
            render-dir
            symlink?
            to-json
            validate-configs?
            css-conf-pair
            ensure-directory-tree!
            remove-directory-tree!
            create-temp-file
            config-file-current?
            run-scripts
            render-surface!
            render-surfaces!
            render-writes
            validate-writes!
            install-writes!
            render-configs!
            install-config-file!
            nix-profile-install
            fill-template
            template-leftovers
            mk-css-conf-lines))

;; The log goes to the error port, not to standard output: a render's whole job
;; is to print one file on standard output, and an install page pipes that
;; straight into the file's path (`guile -c '(display (greetd-config))' | sudo
;; tee /etc/greetd/config.toml`).  A log line on that stream is a broken config
;; file, which is the one failure a reader would blame on the tree.
(define s
  (scriba-auto-logger #:out-port (current-error-port)))

;; The gettext domain the project's own prose is translated under.  It is the
;; project's name because that is what a translator sees, and what the
;; catalogue files under `po/' are named after.
(define text-domain
  "heks-linux")

(define (xdg-directory variable default)
  "Return the directory @env{@var{variable}} names, or @var{default}.

An empty variable is what a task leaves behind when it means to say nothing, so
it is read as unset.  @var{default} is a full path, because the three variables
this tree asks about fall back to three different places under the home.

@example
(xdg-directory \"XDG_CONFIG_HOME\" \"/home/me/.config\")
@end example"
  (let ((value (getenv variable)))
    (if (and value (not (string=? value ""))) value default)))

(define (locale-directory)
  "Return the directory gettext reads the project's catalogues from.

It is @file{$XDG_DATA_HOME/locale}, defaulting to @file{~/.local/share/locale},
which is where @code{maak install-locale} compiles @file{po/*.po} into.  The
value is computed at call time, so a session that changes either variable is
observed rather than baked in when the module loaded."
  (let ((data-home (getenv "XDG_DATA_HOME")))
    (format #f "~a/locale"
            (if (and data-home (not (string=? data-home "")))
              data-home
              (format #f "~a/.local/share" (or (getenv "HOME") "/tmp"))))))

(define i18n-ready?
  #f)

;; `G_` is the name the extraction tool looks for (`xgettext --keyword=G_`), so it
;; keeps its underscore: renaming it would stop every translated sentence in this
;; tree from reaching the catalogue.
;; sift:disable-next-line naming-convention
(define (G_ msg)
  "Translate @var{msg} with the current text domain.

The catalogue is bound on the first call rather than when this module loads,
because the locale and the data directory are part of the environment a session
is started with.  A message with no catalogue entry is returned unchanged, so
the prose can be written in English and translated later.

@example
(G_ \"Hello\")
@end example"
  (unless i18n-ready?
    (set! i18n-ready? #t)
    (setup-i18n))
  (gettext msg))

(define (setup-i18n)
  "Point gettext at the project's catalogue in the session's locale.

Safe to call more than once: the first call comes from @code{G_}, and a caller
that changed the locale or the data directory can bind the domain again.  An
environment that cannot be set up is reported and the msgids are used as
written, because a translation is not worth failing a render over."
  (catch #t
         (lambda ()
           (setlocale LC_MESSAGES "")
           (bindtextdomain text-domain (locale-directory))
           (textdomain text-domain))
         (lambda (key . args)
           (format #t "error setting i18n up: ~a: ~a" key args))))

(define system-locale-directory
  (make-parameter "/usr/share/locale"))

;; The compiler a catalogue is built with.  A parameter so a caller can ask for
;; one that is not there - the test of what a machine without `msgfmt' keeps -
;; without taking the whole process's PATH away from the threads beside it.
(define catalogue-compiler
  (make-parameter "msgfmt"))

(define (on-path? program)
  "Return @code{#t} when @var{program} is an executable on @env{PATH}.

The question is @code{(heks-linux command)}'s: a renderer that asks whether
@command{msgfmt} is there and a wizard that asks whether @command{dialog} is are
asking the same thing about the same @env{PATH}, and one answer is the one that
stays true.
  "
  (command-on-path? program))

(define (shipped-catalogue language target)
  "Copy the catalogue the medium installed for @var{language} to @var{target}.

A machine has the compiled catalogues already - the image build puts them in
@file{/usr/share/locale} and the payload carries them - and a render that has no
@command{msgfmt} can take that one instead of writing one.  It is the same
catalogue, compiled at the release the machine was installed from."
  (let ((shipped (format #f "~a/~a/LC_MESSAGES/~a.mo"
                         (system-locale-directory) language text-domain)))
    (and (file-exists? shipped)
      (begin (copy-file shipped target) #t))))

(define* (install-locale-catalogue #:key (source-dir "po")
                                   (target-dir (locale-directory)))
  "Compile every @file{.po} in @var{source-dir} into @var{target-dir}.

Each catalogue lands at @file{TARGET/LANG/LC_MESSAGES/heks-linux.mo}, the layout
@code{bindtextdomain} reads.  The compile is @command{msgfmt} from GNU
gettext, which is part of the development and render manifests; a machine
without it - a render is not a development machine - keeps the catalogue the
medium shipped, which is the same one compiled on the day it was installed.  A
catalogue that will not compile still stops the run: that is a broken source,
not a missing tool."
  (for-each (lambda (file)
              (let* ((language (substring file 0 (- (string-length file) 3)))
                     (source (format #f "~a/~a" source-dir file))
                     (target (format #f "~a/~a/LC_MESSAGES/~a.mo"
                                     target-dir language text-domain))
                     ;; A catalogue older than its .po is the only one worth
                     ;; rebuilding: a reconfigure runs this before it renders, and
                     ;; a machine that has not touched po/ should not pay msgfmt
                     ;; and a directory walk for it.
                     (current? (and (file-exists? target)
                                 (>= (stat:mtime (stat target))
                                     (stat:mtime (stat source))))))
                (unless current?
                  (ensure-directory-tree!
                   (format #f "~a/~a/LC_MESSAGES" target-dir language))
                  (if (on-path? (catalogue-compiler))
                    (unless (zero? (system* (catalogue-compiler) "-o" target source))
                      (error "install-locale-catalogue: msgfmt failed:" file))
                    (unless (shipped-catalogue language target)
                      (format (current-error-port)
                              "no msgfmt and no catalogue for ~a: the rendered ~
prose is English~%"
                              language))))))
            (if (file-exists? source-dir)
              (scandir source-dir
                       (lambda (name)
                         (string-suffix? ".po" name)))
              '())))

(define (shell-single-quote text)
  "Return @var{text} as one POSIX shell word, single-quoted.

A single quote inside the text is closed, escaped and reopened, which is the
only way to put one inside a single-quoted word.  Text that reaches a shell from
a catalogue is data: a translation with an apostrophe in it must not be able to
end the string it was written into.

@example
(shell-single-quote \"it's\")
@result{} \"'it'\\\\''s'\"
@end example"
  (string-append "'"
                 (string-replace-substring text "'" "'\\''")
                 "'"))

(define (shell-double-quote text)
  "Return @var{text} escaped for a POSIX shell double-quoted word.

Double quotes, dollar signs, backticks and backslashes are the characters a
double-quoted shell word still reads.  Escaping them lets a translated message
be a word inside @code{\"...\"} without becoming a command substitution or a
variable."
  (let ((escaped (string-replace-substring text "\\" "\\\\")))
    (string-append
     (string-replace-substring
      (string-replace-substring
       (string-replace-substring escaped "\"" "\\\"") "$" "\\$")
      "`" "\\`"))))

(define* (syscall cmd
                  #:key (silent? #f))
  "Execute the system command @var{cmd} via an input pipe and return its stdout.
If @var{silent?} is true, the output is also printed to the current output port.

@example
(syscall \"echo 'hello'\")
@result{} \"hello
\"
@end example"
  (let* ((process (open-input-pipe cmd))
         (process-output (get-string-all process)))
    (close-pipe process)
    (unless silent?
      (display process-output)) process-output))

;; ==== Renderers ====
;;
;; Two kinds of document, and which one to reach for is a fact about the format
;; rather than a taste.  A config with a grammar of its own - TOML, KDL, RON -
;; goes through its serializer below, which is the one place that knows what a
;; string cannot carry.  A line-oriented config - `key=value`, an INI section, a
;; CSS ruleset - goes through the `mk-*-conf-lines' helpers here, with one of the
;; pair templates defined under them.

(define (mk-lines items)
  "Join a list of @var{items} into a single string, appending a newline to each item.

@example
(mk-lines '(\"foo\" \"bar\"))
@result{} \"foo
bar
\"
@end example"
  (with-output-to-string (lambda ()
                           (for-each (lambda (x)
                                       (format #t "~a\n" x)) items))))

(define (fill-template template substitutions)
  "Replace every @code{@@token@@} in @var{template} from @var{substitutions}.

@var{substitutions} is a list of @code{(token . value)} pairs; a token with no
value is left in place.  Pages and stylesheets that carry a dozen palette
colours are written this way rather than as positional @code{format} arguments,
where a missing value silently shifts every colour after it."
  (fold (lambda (pair text)
          (string-replace-substring text (car pair) (cdr pair)))
        template
        substitutions))

(define (template-leftovers document)
  "Return the @code{@@token@@}s left in @var{document}.

A leftover means a value was never supplied and the browser would show the
placeholder, so a renderer's spec can assert the document is complete instead of
trusting the argument list."
  (let loop ((index 0) (found '()))
    (let ((open (and (< index (string-length document))
                  (string-index document #\@ index))))
      (if open
        (let ((close (and (< (1+ open) (string-length document))
                       (string-index document #\@ (1+ open)))))
          (if close
            (loop (1+ close)
                  (cons (substring document open (1+ close)) found))
            (reverse found)))
        (reverse found)))))

(define* (mk-css-conf-lines pairs)
  "Format an association list of @var{pairs} into a CSS ruleset string.

@example
(mk-css-conf-lines '((body (color . \"black\") (margin . 0))))
@result{} \"body {
  color: black;
  margin: 0;
}
\"
@end example"
  (with-output-to-string (lambda ()
                           (for-each (lambda (x)
                                       (format #t "~a {\n"
                                               (car x))
                                       (display (mk-kv-conf-lines (cdr x)
                                                                  #:template css-conf-pair))
                                       (display "}\n\n")) pairs))))

(define* (mk-kv-conf-lines pairs
                           #:key (template "~a=~a\n"))
  "Format an association list of @var{pairs} into configuration lines using @var{template}.

@example
(mk-kv-conf-lines '((host . \"localhost\") (port . 80)))
@result{} \"host=localhost
port=80
\"
@end example"
  (with-output-to-string (lambda ()
                           (for-each (lambda (x)
                                       (cond
                                         [(pair? x)
                                          (format #t template
                                                  (car x)
                                                  (cdr x))]
                                         [else (format #t "~a" x)])) pairs))))

(define (serialize-rec-conf-item template item)
  "Serialize a single configuration @var{item} using @var{template} to the current output port.
If the item's value is a list, it formats the key as an INI-style section header.

@example
(with-output-to-string
  (lambda () (serialize-rec-conf-item \"~a=~a
\" '(port . 80))))
@result{} \"port=80
\"
@end example"
  (cond
    [(list? (cdr item))
     (cond
       [(string? (car item))
        (display (string-append "\n["
                                (car item) "]\n"))]
       [else (display (string-append "\n["
                                     (symbol->string (car item)) "]\n"))])
     (display (mk-rec-kv-conf-lines (cdr item)
                                    #:template template))]
    [else (format #t template
                  (car item)
                  (cdr item))]))

(define* (mk-rec-kv-conf-lines pairs
                               #:key (template equal-conf-pair))
  "Recursively format nested configuration @var{pairs} into a string using @var{template}.
This handles both top-level key-values and nested blocks as INI-style sections.

@example
(mk-rec-kv-conf-lines '((settings (port . 8080))) #:template \"~a=~a
\")
@result{} \"
[settings]
port=8080
\"
@end example"
  (with-output-to-string (lambda ()
                           (for-each (lambda (item)
                                       (serialize-rec-conf-item template item))
                                     pairs))))

(define (toml-escape text)
  "Return @var{text} escaped for a TOML basic string.

A basic string carries no raw quote, no raw backslash and no control character
but a tab, so each one is written as the escape that spells it.  Everything else
is written as itself, which is what makes a value nobody typed by hand - a
machine name with a quote in it, a command with a backslash - a value the file's
reader still sees in one piece."
  (string-join (map (lambda (character)
                      (let ((code (char->integer character)))
                        (cond
                          [(char=? character #\") "\\\""]
                          [(char=? character #\\) "\\\\"]
                          [(char=? character #\backspace) "\\b"]
                          [(char=? character #\tab) "\\t"]
                          [(char=? character #\newline) "\\n"]
                          [(char=? character #\page) "\\f"]
                          [(char=? character #\return) "\\r"]
                          [(or (< code #x20) (= code #x7f))
                           (format #f "\\u~4,'0X" code)]
                          [else (string character)])))
                    (string->list text))
               ""))

(define (serialize-toml-value value)
  "Return @var{value} spelled the way TOML spells it.

A boolean is TOML's own word for it, a number is bare, a string is a basic
string, and a list is an array."
  (cond
    [(eq? value #t) "true"]
    [(eq? value #f) "false"]
    [(string? value) (format #f "\"~a\"" (toml-escape value))]
    [(list? value)
     (format #f "[~a]" (string-join (map serialize-toml-value value) ", "))]
    [else (format #f "~a" value)]))

(define (serialize-toml document)
  "Return @var{document} as TOML text.

@var{document} is a list of elements, written in the order they are given.  A
string element is written as it is, which is how the comment block that says a
file is generated gets in; nothing else is prose, so a table cannot be written
out as one by mistake.  A pair element is a table: its car names it, and its cdr
is an alist of keys and values, rendered by @code{serialize-toml-value}.

A document is the whole file, so this is what a module rendering one reaches for
instead of @code{format} with an escaper that remembers half of TOML's escapes.

@example
(serialize-toml (list \"# generated, DO NOT EDIT!\"
                      (cons 'terminal '((vt . 1)))))
@result{} \"# generated, DO NOT EDIT!

[terminal]
vt = 1
\"
@end example"
  (string-append
   (string-join
    (map (lambda (element)
           (if (string? element)
             element
             (format #f "[~a]~%~a"
                     (car element)
                     (string-join (map (lambda (entry)
                                         (format #f "~a = ~a"
                                                 (car entry)
                                                 (serialize-toml-value
                                                  (cdr entry))))
                                       (cdr element))
                                  "\n"))))
         document)
    "\n\n")
   "\n"))

;; ==== RON ====
;;
;; The player's theme is RON, and most of it is literal text that reads better
;; where it is written.  What is not literal is the palette, and this is the
;; writer for those values: a colour spliced between two hand-written quotes is
;; a colour that can end the string it sits in.

(define (ron-escape text)
  "Return @var{text} escaped for a RON string.

RON reads a backslash as the start of an escape and an unescaped double quote
ends the string, so both are doubled, and the control characters a single-line
string has no room for are spelled out.  Everything else is written as itself."
  (string-join (map (lambda (character)
                      (let ((code (char->integer character)))
                        (cond
                          [(char=? character #\\) "\\\\"]
                          [(char=? character #\") "\\\""]
                          [(char=? character #\newline) "\\n"]
                          [(char=? character #\return) "\\r"]
                          [(char=? character #\tab) "\\t"]
                          [(or (< code #x20) (= code #x7f))
                           (format #f "\\u{~x}" code)]
                          [else (string character)])))
                    (string->list text))
               ""))

(define (serialize-ron value)
  "Return @var{value} as RON text: the value spellings a RON document holds.

A string is a quoted RON string, a boolean is RON's own word for it, a number is
bare and a list is a RON list - each element written the same way.  It writes
values, not documents: the shape of the document is its own, and a module that
has one writes it where it can be read.

@example
(serialize-ron (list \"fg\" 1.5))
@result{} \"[\\\"fg\\\", 1.5]\"
@end example"
  (cond
    [(string? value) (format #f "\"~a\"" (ron-escape value))]
    [(eq? value #t) "true"]
    [(eq? value #f) "false"]
    [(list? value)
     (format #f "[~a]" (string-join (map serialize-ron value) ", "))]
    [else (format #f "~a" value)]))

;; ==== KDL ====
;;
;; One shape for the node-and-property configs: a rule is a node with
;; declarations (or rules) inside it, and a declaration-prop is the group of
;; key/value pairs one property carries.  `serialize-kdl' writes them, escaping
;; every string, so a module describes its document and never writes a quote.

(define-record-type rule
  (make-rule selector declarations) rule?
  (selector rule-selector set-rule-selector!)
  (declarations rule-declarations set-rule-declarations!))

(define* (rul selector . args)
  "Construct a KDL node with the given @var{selector} and nested @var{args}.

A rule is a node: a selector, and the declarations or nested rules inside it.
@code{serialize-kdl} is what turns one into text.

@example
(rul 'cursor (dec 'size 24))
@end example"
  (make-rule selector (flatten-list args)))

(define-record-type declaration
  (make-declaration property value) declaration?
  (property declaration-property)
  (value declaration-value))

(define (dec property value)
  "Construct a KDL declaration from a @var{property} and its @var{value}.

The property is usually a symbol such as @code{layout} or @code{theme}; the
value is whatever that property expects, a string being a KDL string that
@code{serialize-declaration} quotes and escapes.  A @code{#f} value writes
nothing, which is how a declaration is turned off without leaving a comment
where it stood, and @code{#t} writes the property alone."
  (make-declaration property value))

(define-record-type declaration-prop
  (make-declaration-prop props) declaration-prop?
  (props declaration-prop-props))

(define (prop props)
  "Construct a KDL property group from a list of @var{props}.

Unlike @code{dec}, which carries a single property and its value, this wraps a
whole group of @code{(key value)} pairs after one property - which is how a
compositor's rules express a nested table.  A string value is quoted and escaped
here, so a caller writes the value and not its delimiters.

@example
(serialize-declaration (dec 'offset (prop '((x 0) (y 8)))))
@result{} \"offset x=0 y=8\"
@end example"
  (make-declaration-prop props))

(define (kdl-string-escape text)
  "Return @var{text} escaped for the KDL string it is about to be written into.

KDL reads a backslash as the start of an escape and a bare double quote ends the
string early, so the quoting a shell command carries - the @code{'\\''} a nested
single quote needs, the @code{\\n} a @code{printf} is given - has to be doubled
to reach the shell as it was written.  A newline and the other control characters
are escaped too: a single-line KDL string has no room for them.  Any one left raw
is a file @command{niri validate} rejects, and a reconfigure then refuses to
install a config nobody was asked to change."
  (string-join (map (lambda (character)
                      (let ((code (char->integer character)))
                        (cond
                          [(char=? character #\\) "\\\\"]
                          [(char=? character #\") "\\\""]
                          [(char=? character #\newline) "\\n"]
                          [(char=? character #\return) "\\r"]
                          [(char=? character #\tab) "\\t"]
                          [(char=? character #\backspace) "\\b"]
                          [(char=? character #\page) "\\f"]
                          [(or (< code #x20) (= code #x7f))
                           (format #f "\\u{~x}" code)]
                          [else (string character)])))
                    (string->list text))
               ""))

;; A number whose spelling this tree chooses: @code{0.0001}, where Guile prints
;; @code{1.0e-4}.  A string would be quoted and a symbol is written with bars, so
;; the value travels as its own record and the declaration writes it bare.
(define-record-type <kdl-number>
  (kdl-number text) kdl-number?
  (text kdl-number-text))

(define (kdl-value value)
  "Return @var{value} spelled the way KDL spells it in a declaration.

A string is a KDL string - quoted and escaped here - and everything else is
written the way it prints, which is how a number, a symbol such as @code{true}
and a dashless word all reach the file as themselves.  A @code{kdl-number} is
written as it was spelled, which is how a number Guile would print in another
notation reaches the file in the one a person wrote."
  (cond
    [(string? value) (format #f "\"~a\"" (kdl-string-escape value))]
    [(kdl-number? value) (kdl-number-text value)]
    [else (format #f "~a" value)]))

(define (serialize-declaration xs)
  "Convert the declaration @var{xs} into structurally typed KDL syntax.

A @code{#f} value writes an empty string, so a declaration can be turned off and
leave no line behind; @code{#t} writes the property alone.  A property group is
written after its property as @code{key=value} pairs, every string among them
quoted once."
  (let ((val (declaration-value xs))
        (property (declaration-property xs)))
    (cond
      [(not val) ""]
      [(eq? #t val) (format #f "~a" property)]
      [(declaration-prop? val)
       (format #f "~a ~a" property
               (string-join (map (lambda (entry)
                                   (format #f "~a=~a"
                                           (car entry)
                                           (kdl-value (cadr entry))))
                                 (declaration-prop-props val))
                            " "))]
      [else (format #f "~a ~a" property (kdl-value val))])))

(define* (serialize-kdl xs
                        #:key (indent ""))
  "Recursively transform rules and declarations @var{xs} into KDL text.

A node is written with its declarations indented inside it and its closing brace
back at the node's own column, which @var{indent} says.  A list is serialized
element by element, each one a node of the same level.

@example
(serialize-kdl (rul 'layout (dec 'gaps 10)) #:indent \"  \")
@result{} \"  layout {
  gaps 10
}\"
@end example"
  (let ((new-indent (format #f "~a~a" indent "  ")))
    (cond
      [(list? xs)
       (map (lambda (x)
              (serialize-kdl x
                             #:indent new-indent)) xs)]
      [(rule? xs)
       (format #f
               "~a {\n~a~a\n~a}"
               (rule-selector xs)
               indent
               (cond
                 [(rule? (rule-declarations xs))
                  (serialize-kdl (rule-declarations xs)
                                 #:indent new-indent)]
                 [(list? (rule-declarations xs))
                  (string-join (map (lambda (xx)
                                      (cond
                                        [(rule? xx)
                                         (serialize-kdl xx
                                                        #:indent new-indent)]
                                        [(declaration? xx)
                                         (serialize-declaration xx)]
                                        [else (format #f "~a" xx)]))
                                    (rule-declarations xs))
                               (format #f "\n~a" indent))]
                 [else (serialize-declaration (rule-declarations xs))])
               (string-drop indent (min 2 (string-length indent))))]
      [(declaration? xs)
       (serialize-declaration xs)]
      [else (format #f "~a" xs)])))

(define spaced-equal-conf-pair
  "~a = ~a\n")

(define equal-conf-pair
  "~a=~a\n")

(define equal-conf-quote-value-pair
  "~a=\"~a\"\n")

(define spaced-conf-pair
  "~a ~a\n")

(define css-conf-pair
  "  ~a: ~a;\n")

;; A render is usually a write, and `heks-audit' is the one caller that wants the
;; text without the write.  When @env{HEKS_RENDER_DIR} names a directory, a
;; config write is recorded there instead: the target is written into the manifest
;; and its contents into a numbered file, and nothing on the machine changes.
;;
;; The variable is consulted at call time rather than read once, so a process can
;; render, compare, and then render again for real.
;; A staged render binds this for its own dynamic extent instead of setting the
;; environment: the suite runs its specs as concurrent fibers, and an environment
;; variable is shared by all of them - a render that set one for four seconds
;; made every other spec's writes go into its scratch tree.  A parameter is the
;; same thing to the code that asks, and belongs to the fiber that bound it.
(define render-directory-override
  (make-parameter #f))

(define (render-dir)
  "Return the directory a dry render records into, or @code{#f}.

@env{HEKS_RENDER_DIR} is what a process started for a dry render sets, and a
staged render binds `render-directory-override' for the render it is doing."
  (or (render-directory-override) (getenv "HEKS_RENDER_DIR")))

(define (dry-run?)
  "Return @code{#t} when this process must not write to the live tree."
  (and (render-dir) #t))

(define* (record-render! target contents perms)
  "Record a render of @var{contents} at @var{target} in the dry-run directory.

One file per write, numbered in the order the render produced them, and one line
of manifest per write.  The number is the index, so a module that writes two
files with the same name in different directories stays two files; the target is
carried verbatim because a path is data, not something to re-derive."
  (let* ((directory (render-dir))
         (manifest (format #f "~a/manifest.tsv" directory))
         (index (if (file-exists? manifest)
                  (length (call-with-input-file manifest
                                                (lambda (port)
                                                  (let loop ((lines '()))
                                                    (let ((line (read-line port)))
                                                      (if (eof-object? line)
                                                        lines
                                                        (loop (cons line
                                                                    lines))))))))
                  0))
         (files (format #f "~a/files" directory))
         (name (format #f "~a/~6,'0d" files index)))
    (unless (file-exists? files)
      (catch 'system-error
             (lambda () (mkdir files))
             (lambda (key . args)
               (unless (file-exists? files)
                 (apply throw key args)))))
    (call-with-output-file name
                           (lambda (port)
                             (set-port-encoding! port "UTF-8")
                             (display contents port)))
    (let ((port (open-file manifest "a")))
      (set-port-encoding! port "UTF-8")
      ;; The content file's own name is recorded rather than its index, so the
      ;; reader cannot disagree with the writer about padding.
      (format port "~a\t~a\t~a\n" (basename name) perms target)
      (close-port port))
    target))

(define validate-configs?
  (make-parameter #t))

(define (nix-profile-install x)
  "Install the Nix package specified by the attribute path @var{x} via system call.

@example
(nix-profile-install \"nixpkgs.tmux\")
@end example"
  (syscall (format #f "nix-env -iA ~a" x)))

(define (flatten-list xs)
  "Recursively flatten a nested list structure @var{xs} into a single flat list.

@example
(flatten-list '(1 (2 (3 4)) 5))
@result{} (1 2 3 4 5)
@end example"
  (cond
    [(null? xs)
     '()]
    [(pair? xs)
     (append (flatten-list (car xs))
             (flatten-list (cdr xs)))]
    [else (list xs)]))

(define (ensure-directory-tree! dir)
  "Create @var{dir} and every missing parent directory leading to it.
Unlike a bare @code{mkdir}, this also works for nested targets such as
@file{~/.config/systemd/user} on a machine where @file{~/.config/systemd}
does not exist yet.

@example
(ensure-directory-tree! \"~/.config/systemd/user\")
@end example"
  (unless (or (dry-run?) (file-exists? dir))
    (let ((parent (dirname dir)))
      (unless (string=? parent dir)
        (ensure-directory-tree! parent))
      (log-info s "Creating directory: ~a" dir)
      (catch 'system-error
             (lambda ()
               (mkdir dir))
             (lambda (key . args)
               ;; Tolerate a concurrent creator; anything else is real.
               (unless (file-exists? dir)
                 (apply throw key args)))))))

(define (remove-directory-tree! dir)
  "Delete @var{dir} and everything in it, and mind a directory that is not there.

The counterpart of @code{ensure-directory-tree!}, and the reason both exist: a
renderer that owns a directory whole empties it before it writes.  A tree that
is only added to keeps what it held the last time - the settings file of a
program that has since left the collection, say - and a medium built from it
carries that file, because nothing on the way to the medium knows it is stale.

@example
(remove-directory-tree! \"dist/image/root\")
@end example"
  (unless (dry-run?)
    (when (file-exists? dir)
      (log-info s "Removing directory: ~a" dir))
    (unless (zero? (system* "rm" "-rf" dir))
      (error (format #f "could not remove ~a" dir)))))

(define (symlink? path)
  "Whether @var{path} is a symbolic link, dangling or not."
  (catch 'system-error
         (lambda () (eq? 'symlink (stat:type (lstat path))))
         (lambda _ #f)))

(define (install-target path)
  "Return where a config file at @var{path} really lives.

A dotfile that is a symlink into a repository stays one: the write goes to what
it points at, which is what writing through a symlink always did, and the rename
that makes the write atomic happens there rather than here.  Chained links are
followed; after eight hops the file is treated as a link that points at itself.
The target has to be resolved before the temp file is named, because a rename is
only atomic inside one directory."
  (let loop ((path path) (hops 0))
    (if (or (>= hops 8) (not (symlink? path)))
      path
      (let ((link (readlink path)))
        (loop (if (eqv? #\/ (string-ref link 0))
                link
                (format #f "~a/~a" (dirname path) link))
              (1+ hops))))))

(define (config-file-current? path contents perms)
  "Return @code{#t} when @var{path} already holds @var{contents} with @var{perms}.

The comparison is the whole of why a reconfigure can be cheap: writing is a
rename, and a rename is an inotify event that every surface watching the file
answers - Niri re-reads its KDL, the collection's programs rebuild their windows,
the dock resolves every launcher icon again.  A render asked to write what is
there already has nothing to tell them, so it writes nothing.

A file that cannot be read is reported as different, and is written: a broken
read is not a reason to leave a config file alone."
  (and (file-exists? path)
    (eqv? (logand (stat:perms (stat path)) #o7777) perms)
    (catch #t
           (lambda ()
             (string=? (call-with-input-file path get-string-all) contents))
           (lambda (key . args) #f))))

(define (render-surface! surface)
  "Render one surface, named as @code{(module function)}.

The pair names @code{install-FUNCTION-config} in @code{(heks-linux MODULE)},
which is the convention every renderer of this tree follows: the task file names
surfaces as data, and this is what turns the data back into a call."
  (let* ((module (resolve-interface (list 'heks-linux (car surface))))
         (name (symbol-append 'install-
                              (cadr surface)
                              '-config))
         (render (module-ref module name)))
    (render)))

(define (render-surfaces! surfaces)
  "Render every surface in @var{surfaces}, in the order they are given.

One at a time, and not in parallel, which is a decision rather than an omission:
the renderers log through one shared port, and two threads writing one port made
Guile raise `conversion to port encoding failed` in the middle of a reconfigure
when the log line carried a colour escape.  The slow part of a render is the
validator program each changed file starts - seven of them for a palette switch -
and that is the price of writing a file only after its own reader agrees it is
the file it meant to write.

A surface that cannot be written raises here, in the caller, so the render fails
loudly rather than leaving one file of the session rendered."
  (for-each render-surface! surfaces))

;;; ====== A render is a transaction ======
;;;
;;; `install-config-file!' makes each file atomic: a reader sees the old file or
;;; the new one, never half of one.  Nothing made the *set* of them atomic - the
;;; eighth surface of a reconfigure to raise left the first seven written, and
;;; the session that watched those seven files reloaded into a desktop nobody
;;; asked for.  This is the other half, and the cheap one: render every surface
;;; into a scratch tree first, ask each changed file's own reader, and write only
;;; a set that came through whole.
;;;
;;; The recording is the one `heks-audit' already reads - `render-dir' points the
;;; installers at a scratch directory instead of the machine - so there is still
;;; one answer to "what would this render write".

(define (make-render-scratch-directory)
  "Return a scratch directory for one staged render.

@code{mkstemp!} names it, so two renders in one process cannot share one, and
the render that made it is the one that removes it."
  (let* ((template (format #f "~a/heks-render-XXXXXX"
                           (or (getenv "TMPDIR") "/tmp")))
         (port (mkstemp! template)))
    (close-port port)
    (delete-file template)
    (mkdir template)
    template))

(define (remove-render-scratch-directory directory)
  "Delete DIRECTORY and what a staged render recorded in it.

Removed even in a dry run: the directory is this process's own, and a run that
leaked one per render would fill a machine's @file{/tmp}."
  (catch #t
         (lambda () (system* "rm" "-rf" directory))
         (lambda (key . args) #f)))

(define (read-staged-writes directory)
  "Return what a staged render recorded in DIRECTORY, as @code{(TARGET PERMS CONTENTS)}.

The manifest is read as text rather than as Scheme: it is written by
`record-render!', one line per write, with three tab-separated fields - the
numbered content file, the permissions, the target.  A malformed line is skipped,
because a render that died mid-write is already an error and a half line is not
worth a second one."
  (let ((manifest (format #f "~a/manifest.tsv" directory)))
    (if (file-exists? manifest)
      (let loop ((lines (call-with-input-file manifest
                                              (lambda (port)
                                                (let collect ((acc '()))
                                                  (let ((line (read-line port)))
                                                    (if (eof-object? line)
                                                      (reverse acc)
                                                      (collect (cons line acc))))))))
                 (writes '()))
        (if (null? lines)
          (reverse writes)
          (let ((fields (string-split (car lines) #\tab)))
            (loop (cdr lines)
                  (if (= (length fields) 3)
                    (cons (list (third fields)
                                (string->number (second fields))
                                (call-with-input-file
                                 (format #f "~a/files/~a" directory
                                         (first fields))
                                 get-string-all))
                          writes)
                    writes)))))
      '())))

(define (render-writes surfaces)
  "Return every write @var{surfaces} produce, rendered into a scratch tree.

Nothing on the machine changes: `render-dir' points the installers at a scratch
directory, so `install-config-file!' records what it would have written instead
of writing it.  The answer is a list of @code{(TARGET PERMS CONTENTS)}, in the
order the surfaces produced them, and it is what `install-writes!' writes.

A surface that raises leaves nothing behind - the scratch tree goes, the render
directory is the one the caller had, and the error travels up to a caller that
has written no file."
  (let ((directory (make-render-scratch-directory)))
    (catch #t
           (lambda ()
             (parameterize ((render-directory-override directory))
               (render-surfaces! surfaces)
               (let ((writes (read-staged-writes directory)))
                 (remove-render-scratch-directory directory)
                 writes)))
           (lambda (key . args)
             (remove-render-scratch-directory directory)
             (apply throw key args)))))

(define (validate-writes! writes)
  "Ask each write's own reader about the ones that would change a file.

A write the machine already holds is not asked about: it is not going to be
written, so it needs no second opinion - and the readers are subprocesses, one
per changed file.  A refusal raises here, before the first file of the set has
been written."
  (when (validate-configs?)
    (for-each (lambda (write)
                (let ((target (first write))
                      (perms (second write))
                      (contents (third write)))
                  (unless (config-file-current? target contents perms)
                    (let ((problem (validate-config-contents
                                    (basename target)
                                    (dirname target)
                                    contents)))
                      (when problem
                        (error (format #f "refusing to write ~a: ~a"
                                       target problem)))))))
              writes)))

(define (install-writes! writes)
  "Write @var{writes}, each file atomically, and leave the current ones alone.

The readers were asked by `validate-writes!' before the first file of the set
was written, so every file here is a write and not a decision."
  (parameterize ((validate-configs? #f))
    (for-each (lambda (write)
                (install-config-file! #:name (basename (first write))
                                      #:dir (dirname (first write))
                                      #:contents (third write)
                                      #:perms (second write)))
              writes)))

(define (run-scripts . paths)
  "Run each script in @var{paths} in order, and return @code{#t} when they ran.

Used for the passes that have to happen between two renders in one Guile
process - the dconf writers between the GTK files and the surfaces that reload
themselves.  A path that is not there and a script that fails are the same
answer: the render it belongs to has already written what it had to write, and a
palette switch must not stop because a machine has no dconf.

@var{paths} are argv words, so a path with a space in it stays one word."
  (for-each (lambda (path)
              (catch #t
                     (lambda ()
                       (zero? (status:exit-val (system* path))))
                     (lambda (key . args) #f)))
            paths))

(define* (render-configs! gtk others #:key (scripts '()))
  "Render @var{gtk}, run @var{scripts}, then render @var{others} - as a transaction.

@var{gtk} is the pass that has to be on disk before the dconf keys are applied,
@var{others} is everything after it and @var{scripts} are the dconf writers that
sit between the two; the order is the one the icons need, and
@file{maak.scm}'s `render-configs' is where it is argued.

Both passes are rendered into scratch trees before either is written, and every
file that would change is asked of its own reader.  A surface that raises, or a
file its reader refuses, therefore leaves the machine as it was: the GTK files
are written first, then the scripts run, and only then is the rest written -
which is the only ordering the dock's icons survive."
  (let ((gtk-writes (render-writes gtk))
        (other-writes (render-writes others)))
    (validate-writes! (append gtk-writes other-writes))
    (install-writes! gtk-writes)
    (apply run-scripts scripts)
    (install-writes! other-writes)))

(define (create-temp-file target)
  "Create a temporary file beside @var{target} and return its open output port.

The port knows its own name (@code{port-filename}), so no caller has to invent
one, and @code{mkstemp!} creates the file exclusively: a name that is already
taken is refused rather than reused.

The creation is what makes the name safe.  A caller that invented a suffix could
only hope that two renders of one target did not pick the same one - and this
tree renders one file twice whenever a reconfigure runs beside a spec suite.  A
name the kernel hands out cannot be handed out twice.

@example
(port-filename (create-temp-file \"/etc/myapp/config\"))
@result{} \"/etc/myapp/config.a1b2C3\"
@end example"
  (mkstemp! (string-append target ".XXXXXX")))

(define* (install-config-file! #:key name dir contents
                               (perms 420))
  "Write @var{contents} to a file named @var{name} inside directory @var{dir}.
If @var{dir} (or any of its parents) does not exist, it is created
automatically.  @var{perms} is applied to the written file with
@code{chmod}; the default @code{#o644} is readable by everyone, while
executable scripts pass @code{#o755} (493).

The file is written beside the target and renamed into place, so it is either
the old file or the new one and never half of one.  That matters for the
generated scripts: re-rendering one of them from inside itself - which is what
a palette switch does - must not pull the file out from under a running
interpreter.  A path that is a symlink is written through, so a dotfile linked
into a repository stays linked.

@example
(install-config-file! #:name \"config.toml\"
                      #:dir \"/etc/myapp\"
                      #:contents \"[settings]
port = 8080\")
@end example"
  (if (dry-run?)
    (record-render! (format #f "~a/~a" dir name) contents perms)
    (let* ((path-to-file (format #f "~a/~a" dir name))
           ;; A symlinked dotfile is written through, not replaced, so the target
           ;; is what gets the temporary file and the rename.
           (target (install-target path-to-file)))
      (if (config-file-current? target contents perms)
        (begin
          ;; Reading and comparing is cheaper than writing, and it is much
          ;; cheaper than what a write costs downstream: every surface that
          ;; watches its file reloads when it changes, so a render that writes
          ;; what is already there is a session that stutters for nothing.
          (log-info s "Config already current: ~a" path-to-file)
          target)
        (begin
          ;; The target's own reader is asked before anything is written.  A file
          ;; that fails the check is reported and left alone: the old file stays, the
          ;; task fails, and the session that would have read it keeps working.
          (when (validate-configs?)
            (let ((problem (validate-config-contents name dir contents)))
              (when problem
                (error (format #f "refusing to write ~a/~a: ~a"
                               dir name problem)))))
          (ensure-directory-tree! dir)
          (let* (;; Written beside the target and renamed over it, because a rename
                 ;; is atomic: every reader sees either the old file or the new one,
                 ;; never half of one.  One of those readers is the palette picker
                 ;; itself - re-rendering that script from inside the script is
                 ;; exactly what a palette switch does - and truncating it in place
                 ;; makes Bash carry on reading from an offset that no longer means
                 ;; what it did.
                 ;;
                 ;; The file is created exclusively by `create-temp-file', so two
                 ;; renders of one target cannot pick the same name.
                 (file-port (create-temp-file target))
                 (temp-file (port-filename file-port)))
            (log-info s "Writing config to file: ~a" path-to-file)
            ;; The clean-up is a `catch' handler and not a `dynamic-wind'
            ;; after-thunk, on purpose: the runner that executes this tree's specs
            ;; runs its suites as concurrent fibers, and a winder that fires on a
            ;; fiber switch deletes the temporary file *while the body is still
            ;; writing it*.  The body then resumes, finds nothing to rename, and
            ;; dies in `chmod' with "No such file or directory" - a failure that
            ;; moves between runs because it depends on when a fiber happened to
            ;; yield.  A handler runs when the body throws and at no other time.
            (catch #t
                   (lambda ()
                     (set-port-encoding! file-port "UTF-8")
                     (display contents file-port)
                     (close-output-port file-port)
                     ;; The permissions go on before the rename, so the file never
                     ;; exists under its own name with the wrong ones.  `mkstemp!'
                     ;; made it #o600.
                     (chmod temp-file perms)
                     (rename-file temp-file target))
                   (lambda (key . args)
                     (close-port file-port)
                     (when (file-exists? temp-file)
                       (delete-file temp-file))
                     (apply throw key args)))))))))

(define (get-config-dir xdg-config)
  "Return the configuration directory used for local override files.
@var{xdg-config} is the value of @code{$XDG_CONFIG_HOME}.  When it is unset or
empty this falls back to @file{~/.config}, the XDG default, so overrides keep
working in minimal sessions and inside systemd units or cron jobs where the
variable is absent."
  (if (and xdg-config
        (not (string=? xdg-config "")))
    (begin
      (log-debug s "load-local-overrides: Using $XDG_CONFIG_HOME: ~a"
                 xdg-config) xdg-config)
    (let ((home (getenv "HOME")))
      (if home
        (begin
          (log-debug s
                     (string-append "load-local-overrides: $XDG_CONFIG_HOME empty/unset, "
                                    "falling back to $HOME/.config"))
          (format #f "~a/.config" home))

        (begin
          (log-debug s
                     (string-append "load-local-overrides: Warning - Neither $XDG_CONFIG_HOME "
                                    "nor $HOME is defined."))
          #f)))))

;; Whether a module reads this machine's own override files at all.  A renderer
;; that writes for *another* machine - the image build renders a home for the
;; machine its medium installs - sets this to @code{#f}, so the artefact carries
;; this tree's defaults instead of the desktop of whoever built it.
(define local-overrides?
  (make-parameter #t))

;; Whether a settings file that will not load stops the render.  A render is one
;; Guile process for every surface, so the default carries on and says which file
;; to fix; a task that would rather stop than write a desktop nobody asked for
;; sets this or @env{HEKS_STRICT_SETTINGS}.
(define local-overrides-strict?
  (make-parameter #f))

(define (env-value name)
  "Return what environment variable @var{name} holds, or @code{#f} if nothing.

An empty variable is what a task leaves behind when it means to say nothing, so
it is read as unset - and it is read at call time, so a session that sets it is
observed rather than baked in when this module loaded."
  (let ((value (getenv name)))
    (and value (not (string=? value "")) value)))

(define (heks-machine)
  "Return the name of this machine, spelled the way its settings directory is.

@env{HEKS_MACHINE} when it is set, which is how a task renders for a machine that
is not the one it runs on; otherwise @code{(gethostname)}, as Guile returns it -
a domain part, when the system has one, is part of the name.

@example
(heks-machine)
@result{} \"heks-laptop\"
@end example"
  (or (env-value "HEKS_MACHINE")
    (string-trim-right (gethostname) #\nul)))

(define (settings-strict?)
  "Return @code{#t} when a settings file that will not load must stop the render."
  (or (local-overrides-strict?)
    (and (env-value "HEKS_STRICT_SETTINGS") #t)))

(define (condition-line key args)
  "Return the one line a raised condition spells, naming the form that failed.

A condition raised by the reader or the evaluator carries its own message and
the values that go in it, which is what makes the line say
@code{unbound variable: gaps} instead of dumping a record."
  (catch #t
         (lambda ()
           (if (and (>= (length args) 3) (string? (cadr args)))
             (apply format #f (cadr args) (caddr args))
             (format #f "~a: ~s" key args)))
         (lambda _ (format #f "~a: ~s" key args))))

(define (report-settings-failure module-name file key args)
  "Say on stderr that @var{file} would not load, and what the render did instead.

Two lines: the file and the condition that stopped it, then the defaults the
render carried on with.  A machine's settings file is the one file a person
edits by hand, so it is the one file that will be wrong, and a warning that
names it is worth more than a backtrace that does not - or than a render that
stops writing every surface after it."
  (let* ((message (condition-line key args))
         ;; A reader error already opens with the file and the position it
         ;; stopped at, and the line below puts the file in front of it; the
         ;; position stays, the repeated path does not.
         (prefix (format #f "~a:" file))
         (said (if (string-prefix? prefix message)
                 (string-trim (substring message (string-length prefix))
                              #\space)
                 message)))
    (format (current-error-port)
            "heks-linux: ~a: ~a~%\
heks-linux: using the tree's defaults for ~a; fix or remove the file~%"
            file said module-name)))

(define* (load-settings-file module-name file #:key (log-missing? #t))
  "Load the settings @var{file} into @var{module-name}, and never take the render down.

The file is evaluated with @var{module-name} as the current module, using
@code{save-module-excursion}, so the module's parameters and internal
definitions are bound where the file is written to reach them.

A file that fails to read or evaluate is reported on stderr and the module keeps
the tree's defaults, because one Guile process renders every surface and a
settings file that stopped the run would leave every surface after it unwritten.
@code{settings-strict?} makes the same failure raise instead.  A file that is not
there is not a failure: @var{log-missing?} says whether it is worth a line."
  (if (file-exists? file)
    (begin
      (log-debug s
                 "load-local-overrides: Loading ~a into ~a scope..."
                 file module-name)
      (save-module-excursion
       (lambda ()
         (set-current-module (resolve-module module-name))
         (catch #t
                (lambda ()
                  (load file)
                  (log-debug s
                             "load-local-overrides: Successfully loaded ~a"
                             file))
                (lambda (key . args)
                  (if (settings-strict?)
                    (apply throw key args)
                    (report-settings-failure module-name file key args)))))))
    (when log-missing?
      (log-debug s
                 "load-local-overrides: No override file found at ~a. Skipping."
                 file))))

(define (load-local-overrides module-name profile-name)
  "Apply this machine's own settings to @var{module-name}.

Two files may speak, in this order: the one every machine shares at
@file{$XDG_CONFIG_HOME/heks-linux/@var{profile-name}.scm} - @file{~/.config}
when @env{XDG_CONFIG_HOME} is unset or empty - and then the machine's own at
@file{$XDG_CONFIG_HOME/heks-linux/machines/@var{host}/@var{profile-name}.scm}.
The machine's file has the last word, because it is the more specific one.
@var{host} is @code{(heks-machine)}: config travels by git, one directory per
machine, so a machine's differences are files in a repository rather than edits
made on the machine.

A settings file is the one file a person edits by hand, so it is the one file
that will be wrong, and it is reported rather than raised: the render continues
with the tree's defaults for @var{module-name} and says on stderr which file to
fix.  @code{local-overrides-strict?} - or @env{HEKS_STRICT_SETTINGS} - makes
that failure fatal instead.  A file that is not there is skipped, and a machine
directory that is not there is the normal case and is not said.

@example
(load-local-overrides '(heks-linux balkr) 'balkr-settings)
@end example"
  (if (local-overrides?)
    (begin
      (log-debug s
                 (string-append "load-local-overrides: Attempting override resolution for "
                                "module ~a with profile '~a'")
                 module-name profile-name)
      (let* ((xdg-config (getenv "XDG_CONFIG_HOME"))
             (config-dir (get-config-dir xdg-config)))
        ;; A profile is data and is applied first; the override files, when there
        ;; are any, are code and are loaded after it, so the more specific wins.
        (when config-dir
          (apply-active-profile! #:config-dir config-dir))
        (if config-dir
          (begin
            ;; The file every machine shares first, so the machine's own is the
            ;; later word where both set the same parameter.
            (load-settings-file module-name
                                (format #f "~a/heks-linux/~a.scm" config-dir
                                        profile-name))
            (load-settings-file module-name
                                (format #f "~a/heks-linux/machines/~a/~a.scm"
                                        config-dir (heks-machine) profile-name)
                                #:log-missing? #f))
          (log-debug s
                     (string-append "load-local-overrides: Could not resolve a config "
                                    "directory. Skipping.")))))
    (log-debug s
               "load-local-overrides: read nothing for ~a: this render is for another machine"
               module-name)))

(define (json-escape text)
  "Return @var{text} with every character JSON wants escaped, and no others.

JSON carries no raw control character below U+0020, so each one is written as the
escape that spells it - the short ones JSON names, and a u-escape for the rest.  A
carriage return left raw is a document no parser reads, and the readers here are
@code{heks-describe --json}, @code{maak surfaces --json}, @code{heks-pins --json}
and @code{heks-users --json}."
  (list->string
   (append-map (lambda (char)
                 (let ((code (char->integer char)))
                   (cond
                     [(char=? char #\") (list #\\ #\")]
                     [(char=? char #\\) (list #\\ #\\)]
                     [(char=? char #\newline) (list #\\ #\n)]
                     [(char=? char #\return) (list #\\ #\r)]
                     [(char=? char #\tab) (list #\\ #\t)]
                     [(char=? char #\backspace) (list #\\ #\b)]
                     [(char=? char #\page) (list #\\ #\f)]
                     [(< code #x20)
                      (string->list (format #f "\\u~4,'0X" code))]
                     [else (list char)])))
               (string->list text))))

(define (json-object? object)
  "Return @code{#t} when @var{object} is an alist to be written as an object."
  (and (pair? object)
    (every (lambda (entry)
             (and (pair? entry) (not (pair? (car entry)))))
           object)))

(define* (to-json object #:key (pretty? #f) (indent 0))
  "Return @var{object} as JSON text.

The project exports documents as alists because that is what a Scheme reader
wants; the writer is here rather than taken from @code{(json)} because keys are
symbols and the JSON library wants strings, and converting on the way out is one
function instead of an agreement about spelling."
  (define (pad level)
    (if pretty? (make-string (* 2 level) #\space) ""))
  (define (break _level)
    (if pretty? "\n" ""))
  (cond
    [(eq? object #t) "true"]
    [(eq? object #f) "false"]
    [(eq? object 'null) "null"]
    [(null? object) "[]"]
    [(string? object) (format #f "\"~a\"" (json-escape object))]
    [(number? object) (format #f "~a" object)]
    [(json-object? object)
     (format #f "{~a~a~a}"
             (break (1+ indent))
             (string-join
              (map (lambda (entry)
                     (format #f "~a~a: ~a"
                             (pad (1+ indent))
                             (to-json (if (symbol? (car entry))
                                        (symbol->string (car entry))
                                        (car entry)))
                             (to-json (cdr entry)
                                      #:pretty? pretty?
                                      #:indent (1+ indent))))
                   object)
              (string-append "," (break (1+ indent))))
             (pad indent))]
    [(list? object)
     (format #f "[~a~a~a]"
             (break (1+ indent))
             (string-join
              (map (lambda (element)
                     (format #f "~a~a"
                             (pad (1+ indent))
                             (to-json element
                                      #:pretty? pretty?
                                      #:indent (1+ indent))))
                   object)
              (string-append "," (break (1+ indent))))
             (pad indent))]
    [else (format #f "\"~a\"" (json-escape (format #f "~a" object)))]))
