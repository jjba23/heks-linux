;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders @file{heks-theme-menu}, the program that switches the desktop's
;; palette.
;;
;; A palette switch is more than a colour: it rewrites the override file two
;; settings live in, re-renders every surface that embeds a colour, puts the new
;; palette's wallpaper on the screen and asks the running Emacs to load the theme
;; the palette wears.  Doing that by hand is four commands and a shell session;
;; this script is the four commands, with the bookkeeping in between, so that the
;; bar's palette glyph and the compositor's palette key run the same switch.
;;
;; It is a *generated* Bash script for one reason: its caller is a program, not a
;; person.  hittir reads @code{WHELK_RETV=0} from it to draw the swatch list -
;; the launcher's menu script protocol - and runs the same file with
;; @code{WHELK_RETV=1} and the palette's name when a swatch is chosen.
;;
;; What this module refuses to do: it does not know which surfaces depend on the
;; palette (that list is @code{theme-surfaces} in @code{maak.scm}), and it does
;; not decide which Emacs theme a palette wears (the registry does, because
;; several palettes wear a theme called something else).

;;; Code:

(define-module (heks-linux palette-picker)
  #:declarative? #t
  #:use-module (heks-linux bridges)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:use-module (srfi srfi-1)
  #:export (install-palette-picker-config
            make-theme-picker-script
            palette-picker-argv
            palette-picker-command
            theme-picker-filename
            theme-picker-dir
            theme-config-home
            theme-local-settings
            theme-log-file
            theme-progress-file
            theme-swatch-dir
            theme-clone-dir
            theme-emacs-bridge
            theme-wallpaper-command
            theme-menu-port
            theme-menu-error-port
            palette-known?
            palette-emacs-theme-name
            palette-swatch-colors
            palette-swatch-signature
            palette-swatch-path
            palette-swatch-argv
            palette-swatch-build
            theme-imagemagick
            theme-menu-rows
            theme-menu-line
            theme-setting-line?
            theme-setting-lines
            theme-setting-write!
            theme-progress
            theme-notify
            theme-notify-start-argv
            theme-notify-done-argv
            theme-notify-failed-argv
            theme-notification-id
            theme-render
            theme-wallpaper
            theme-emacs-reload
            theme-menu-apply
            theme-menu-list
            theme-menu-main))

(define s
  (scriba-auto-logger))

;; ===========================================
;; Where the picker keeps what it makes
;; ===========================================

;; Every path below is read when the program runs, not written into it when the
;; launcher is rendered: the picker runs on the machine whose settings it
;; changes, so the machine's own answers are the right ones - and a palette
;; switch that moved the clone or the Emacs bridge is followed without waiting
;; for the next render.

(define (theme-config-home)
  "Return the directory this machine keeps its settings under.

@env{XDG_CONFIG_HOME}, or @file{~/.config} where it is unset, computed at call
time: the session that starts the picker is what names it.
  "
  (let ((config (getenv "XDG_CONFIG_HOME")))
    (if (and config (not (string-null? config)))
      config
      (format #f "~a/.config" (or (getenv "HOME") "/tmp")))))

(define (theme-local-settings)
  "Return the override file the switch rewrites."
  (format #f "~a/heks-linux/local-settings.scm" (theme-config-home)))

(define (theme-log-file)
  "Return the file the render's output is kept in.

The failure notification points at this file, so a switch that failed can be read
back rather than guessed at.
  "
  (format #f "~a/heks-theme.log" (or (getenv "TMPDIR") "/tmp")))

(define (theme-progress-file)
  "Return the file the switch writes its stage into.

The gallery page reads one line - the stage, when the switch started, and the
palette - to say what is happening and how long it has been happening.
  "
  (format #f "~a/heks-theme-progress"
          (let ((runtime (getenv "XDG_RUNTIME_DIR")))
            (if (and runtime (not (string-null? runtime))) runtime "/tmp"))))

(define (theme-swatch-dir)
  "Return the cache directory the palette swatches are drawn into."
  (format #f "~a/heks-linux/palette-swatches"
          (let ((cache (getenv "XDG_CACHE_HOME")))
            (if (and cache (not (string-null? cache)))
              cache
              (format #f "~a/.cache" (or (getenv "HOME") "/tmp"))))))

(define (theme-clone-dir)
  "Return the checkout the render runs in, with a leading @file{~/} expanded.

@code{maak install-theme} is the task that knows which surfaces depend on the
palette, and it runs from the tree it is a task of.  A tilde at the front is
expanded here: the default is written the way a person writes a path, and
@code{file-exists?} does not expand it - a switch on a machine that used the
default stopped at @code{(file-exists? \"~/Hacking/heks-linux\")} and reported
failed with nothing rendered.
  "
  (let ((clone (heks-linux-clone-dir)))
    (if (and (string? clone) (string-prefix? "~/" clone))
      (format #f "~a/~a" (or (getenv "HOME") "/tmp") (substring clone 2))
      clone)))

(define (theme-emacs-bridge)
  "Return the bridge file the running Emacs is asked to re-read."
  (format #f "~a/~a" (emacs-bridge-dir) (emacs-bridge-filename)))

;; The wallpaper engine is a program on @env{PATH}, like every other package of
;; the desktop: its verb picks from the set the new palette put on the wall.
(define theme-wallpaper-command
  (make-parameter "skyla"))

(define theme-menu-port
  (make-parameter (current-output-port)))

(define theme-menu-error-port
  (make-parameter (current-error-port)))

;; ===========================================
;; A palette's answers
;; ===========================================

(define (palette-known? name)
  "Return @code{#t} when @var{name} is one of the registered palettes.

The page checks its cards against the same table, but a picker can be called by
anything - a stale bookmark, a hand-typed name - and a name that is not a palette
would be written into the user's settings and then break every configuration
that reads them.

@example
(palette-known? \"nord\")
@result{} #t
@end example"
  (and (member name (map symbol->string (palette-names))) #t))

(define (palette-emacs-theme-name palette)
  "Return @var{palette}'s Emacs theme as a bare symbol name.

Palettes declare their Emacs theme as the quoted symbol the bridge hands to
@code{load-theme}, so the leading quote has to come off before the name can be
written into a settings file.

@example
(palette-emacs-theme-name 'heavy-metal)
@result{} \"ef-tritanopia-dark\"
@end example"
  (let ((theme (get-emacs-theme palette)))
    (if (and (string? theme)
          (positive? (string-length theme))
          (char=? (string-ref theme 0) #\'))
      (substring theme 1)
      (if (symbol? theme) (symbol->string theme) theme))))

(define (palette-swatch-colors palette)
  "Return the four colours a palette's swatch is painted with, as a list.

The order is what the swatch draws, top left to bottom right: background, primary,
background-l, text.  Between them they say whether the palette is dark, what it
accents with, and how loud its text is."
  (list (get-color palette 'background)
        (get-color palette 'primary)
        (get-color palette 'background-l)
        (get-color palette 'text)))

(define (palette-swatch-signature)
  "Return a short fingerprint of the whole swatch table.

The picker caches one PNG per palette, and a palette whose colours change must
not keep showing the old swatch.  Baking a signature into the cache means a
regenerated table - which a palette change always produces - wipes it exactly
once."
  (number->string (modulo (apply +
                                 (map char->integer
                                      (string->list
                                       (string-join (map (lambda (p)
                                                           (string-append
                                                            (symbol->string p)
                                                            (string-join
                                                             (palette-swatch-colors p)
                                                             "")))
                                                         (palette-names))
                                                    ""))))
                          100003)
                  16))

;; ===========================================
;; The swatches
;; ===========================================

(define* (palette-swatch-path name #:key (dir (theme-swatch-dir)))
  "Return the file @var{name}'s swatch is cached in.

@example
(palette-swatch-path \"nord\")
@result{} \"/home/me/.cache/heks-linux/palette-swatches/nord.png\"
@end example"
  (format #f "~a/~a.png" dir name))

(define* (palette-swatch-argv palette #:key
                              (magick "magick")
                              (dir (theme-swatch-dir)))
  "Return the command that draws @var{palette}'s swatch.

The card is 96 pixels square and divided into four: background, primary,
background-l and text, top left to bottom right.  Between them they say whether
the palette is dark, what it accents with, and how loud its text is - which is
what a person choosing a palette is looking at.

@example
(palette-swatch-argv 'nord)
@end example"
  (let ((colours (palette-swatch-colors palette)))
    (list magick
          "-size" "96x96"
          (format #f "xc:~a" (first colours))
          "-fill" (second colours)
          "-draw" "rectangle 48,0 95,47"
          "-fill" (third colours)
          "-draw" "rectangle 0,48 47,95"
          "-fill" (fourth colours)
          "-draw" "rectangle 48,48 95,95"
          (palette-swatch-path (symbol->string palette) #:dir dir))))

(define (theme-imagemagick)
  "Return the ImageMagick this machine has, or @code{#f} when it has none.

The two names are one program: ImageMagick 7 installs @command{magick}, the 6 of
a distribution that has not moved installs @command{convert}.
  "
  (find command-on-path? '("magick" "convert")))

(define* (palette-swatch-build #:key
                               (dir (theme-swatch-dir))
                               (signature (palette-swatch-signature)))
  "Draw the swatch of every palette that has none, and answer the directory.

The cache carries a fingerprint of the whole table, so a palette whose colours
changed - which a regenerated table always produces - wipes the cache exactly
once, and every later open of the menu is a directory read.

shortcut: the swatches are drawn one at a time, where the shell started four at
once; a first open after a palette change is slower by a second or two, and the
fan-out is worth putting back if that ever shows on a clock.
  "
  (let ((magick (theme-imagemagick)))
    ;; A cache that cannot be written is a menu without pictures, not a menu that
    ;; fails: the rows fall back to the theme icon.
    (when magick
      (catch #t
             (lambda ()
               (ensure-directory-tree! dir)
               (let ((stamp (format #f "~a/.signature" dir)))
                 (unless (equal? (and (file-exists? stamp)
                                   (call-with-input-file stamp get-string-all))
                                 signature)
                   (for-each (lambda (file)
                               (when (string-suffix? ".png" file)
                                 (catch #t
                                        (lambda ()
                                          (delete-file (format #f "~a/~a" dir file)))
                                        (lambda arguments #f))))
                             (scandir dir))
                   (call-with-output-file stamp
                                          (lambda (port)
                                            (display signature port)))))
               (for-each (lambda (palette)
                           (let ((path (palette-swatch-path
                                        (symbol->string palette)
                                        #:dir dir)))
                             (unless (file-exists? path)
                               (command-capture (palette-swatch-argv
                                                 palette
                                                 #:magick magick
                                                 #:dir dir)))))
                         (palette-names)))
             (lambda arguments #f))))
  dir)

;; ===========================================
;; The rows
;; ===========================================

(define* (theme-menu-rows #:key
                          (current (heks-linux-palette))
                          (dir (theme-swatch-dir)))
  "Return the menu's rows, one per palette, as @code{(name label icon)}.

The row that is the desktop's own palette says so, because a menu of twenty names
with no answer to \"which one am I wearing\" is a menu a person has to remember
the answer to.  A palette whose swatch could not be drawn gets the theme icon
instead: a row with a broken image in it is worse than one with no image.

@example
(theme-menu-rows #:current 'nord)
@end example"
  (map (lambda (palette)
         (let* ((name (symbol->string palette))
                (swatch (palette-swatch-path name #:dir dir))
                (icon (if (file-exists? swatch)
                        swatch
                        "preferences-desktop-theme")))
           (list name
                 (if (equal? name (if (symbol? current)
                                    (symbol->string current)
                                    current))
                   (format #f "~a  (current)" name)
                   name)
                 icon)))
       (palette-names)))

(define (theme-menu-line row)
  "Return @var{row} as the line a menu reads: its name, label and icon.

The encoding is hittir's and Rofi's, which is why this module spells it - the
name, a NUL, @code{display} and the label, a NUL, @code{icon} and the icon.

@example
(theme-menu-line '(\"nord\" \"nord  (current)\" \"/tmp/nord.png\"))
@end example"
  (format #f "~a~cdisplay~c~a~cicon~c~a"
          (first row)
          (integer->char 0)
          (integer->char 31)
          (second row)
          (integer->char 0)
          (integer->char 31)
          (third row)))

;; ===========================================
;; The settings a switch writes
;; ===========================================

(define (theme-setting-line? line name)
  "Whether @var{line} is the form @var{name} in the override file.

The test is the one the shell's @code{awk} made: the form's name, then the end of
the name - a space, or the closing parenthesis of a form with no value at all.
Anything else is another setting, or a name that merely starts with this one.

@example
(theme-setting-line? \"(heks-linux-palette 'nord)\" \"heks-linux-palette\")
@result{} #t
@end example"
  (let* ((trimmed (string-trim-both line))
         (open (format #f "(~a" name))
         (rest (and (string-prefix? open trimmed)
                 (substring trimmed (string-length open)
                            (string-length trimmed)))))
    (and rest
      (or (string-null? rest)
        (char=? (string-ref rest 0) #\space)
        (char=? (string-ref rest 0) #\))))))

(define (theme-setting-lines lines name value)
  "Return @var{lines} with @var{name} set to @var{value}, and nothing else touched.

Only the forms that name the theme are rewritten: a machine that has, say, its own
fonts or its own clone dir in that file keeps them, which is the whole point of a
file the user owns.  A name that is not there is appended, which is how a machine
that never touched the palette gets one.

@var{name} and @var{value} are written as Scheme, so both are words: a palette and
a theme name, never a string a person typed.

@example
(theme-setting-lines '(\"(heks-linux-font \\\"Inter\\\")\"
                       \"(heks-linux-palette 'nord)\")
                     \"heks-linux-palette\" \"gruvbox\")
@result{} (\"(heks-linux-font \\\"Inter\\\")\" \"(heks-linux-palette (quote gruvbox))\")
@end example"
  (let ((form (format #f "(~a (quote ~a))" name value)))
    (let loop ((rest lines) (done? #f) (written '()))
      (cond
        [(null? rest) (reverse (if done? written (cons form written)))]
        [(and (not done?) (theme-setting-line? (car rest) name))
         (loop (cdr rest) #t (cons form written))]
        [else (loop (cdr rest) done? (cons (car rest) written))]))))

(define* (theme-setting-write! name value #:key (file (theme-local-settings)))
  "Set @var{name} to @var{value} in @var{file} and answer its exit status.

The file is rewritten beside itself and renamed into place, so it is either the
previous file or the new one and never half of one - and the picker itself is not
the only program that reads it.
  "
  (let* ((lines (if (file-exists? file)
                  (string-split
                   (call-with-input-file file get-string-all)
                   #\newline)
                  '()))
         (rewritten (theme-setting-lines lines name value))
         (beside (format #f "~a.new" file)))
    (catch #t
           (lambda ()
             (ensure-directory-tree! (dirname file))
             (call-with-output-file beside
                                    (lambda (port)
                                      (for-each (lambda (line)
                                                  (display line port)
                                                  (newline port))
                                                rewritten)))
             (rename-file beside file)
             0)
           (lambda arguments
             (catch #t
                    (lambda () (delete-file beside))
                    (lambda inner #f))
             1))))

;; ===========================================
;; The switch
;; ===========================================

(define (theme-progress stage start target)
  "Say which stage the switch is in, and answer the status of the write.

The line is the stage, the moment the switch started and the palette: the start
time is kept rather than the time of the stage, so the page can count the whole
wait instead of restarting at every step.  A switch that cannot write its stage
is not a switch that failed - the page simply shows nothing.
  "
  (catch #t
         (lambda ()
           (call-with-output-file (theme-progress-file)
                                  (lambda (port)
                                    (format port "~a ~a ~a~%"
                                            stage start target)))
           0)
         (lambda arguments 1)))

(define* (theme-notify-start-argv name)
  "Return the notification a switch opens when it starts.

@command{fyi} prints the id of the notification it opened when it is asked for it
(@option{-p}), and that id is what every later stage edits, so one switch is one
notification rather than a stack of four.
  "
  (list "fyi" "-p" "-i" "applications-graphics-symbolic" "-t" "0"
        "-a" "Heks Linux"
        (format #f "Applying palette: ~a" name)
        "Reconfiguring the desktop..."))

(define* (theme-notify-done-argv name #:key id)
  "Return the notification that says the switch is done."
  (append (list "fyi")
          (if id (list "-r" id) '())
          (list "-i" "applications-graphics-symbolic" "-t" "4000"
                "-a" "Heks Linux"
                (format #f "Palette applied: ~a" name)
                "The desktop, the bar, the wallpaper and Emacs all switched.")))

(define* (theme-notify-failed-argv title body #:key id)
  "Return the notification that says the switch did not happen."
  (append (list "fyi")
          (if id (list "-r" id) '())
          (list "-u" "critical" "-i" "dialog-error-symbolic"
                "-a" "Heks Linux" title body)))

(define (theme-notification-id output)
  "Return the id @command{fyi} printed, without the @code{id=} it puts in front.

@command{fyi} answers @code{id=33}, not @code{33}, and the prefix handed back to
@option{-r} is an invalid id.
  "
  (let ((text (and output (string-trim-both output))))
    (and text
      (not (string-null? text))
      (if (string-prefix? "id=" text) (substring text 3) text))))

(define* (theme-notify argv)
  "Run @var{argv} as a notification and answer what it printed, or @code{#f}."
  (let ((result (catch #t
                       (lambda () (command-capture argv))
                       (lambda arguments (cons 1 "")))))
    (and (zero? (car result)) (cdr result))))

(define (theme-render)
  "Render every palette-dependent surface, keeping the output in the log.

The render runs in the checkout - @code{maak install-theme} is the task that knows
which surfaces depend on the palette - and both of its streams go to
@code{theme-log-file}, because the failure notification points a person at that
file.  That is @code{command-run-to-file}'s job: one argument vector, one file, and
no shell in between to hold the redirection.
  "
  (let ((clone (theme-clone-dir)))
    (if (file-exists? clone)
      (begin
        (force-output)
        (catch #t
               (lambda ()
                 (dynamic-wind
                   (lambda () (chdir clone))
                   (lambda ()
                     (command-run-to-file (list "maak" "install-theme")
                                          (theme-log-file)))
                   (lambda () (chdir (or (getenv "HOME") "/")))))
               (lambda arguments 1)))
      1)))

(define (theme-wallpaper)
  "Put the new palette's wallpaper on the screen, and say nothing when it fails.

The wallpaper set follows the palette, so the wall follows it too: the engine
picks from the new set rather than leaving yesterday's colours behind today's
chrome.  A machine without the engine keeps the wall it has.
  "
  (when (command-on-path? (theme-wallpaper-command))
    (command-capture (list (theme-wallpaper-command) "random")))
  0)

(define (theme-emacs-reload)
  "Ask the running Emacs to re-read the bridge, and answer whether it did.

Emacs keeps its theme in its own memory.  It is asked to re-read the bridge this
tree just wrote rather than told which theme to load: the theme's name is
heks-emacs's business, and this program has no business knowing it.  A machine
with no daemon running is a machine with no theme to change.
  "
  (if (command-on-path? "emacsclient")
    (car (command-capture
          (list "emacsclient" "--eval"
                (format #f
                        "(progn (load \"~a\" t) ~
(when (boundp 'heks-emacs-theme) (load-theme heks-emacs-theme t)))"
                        (theme-emacs-bridge)))))
    0))

(define* (theme-menu-apply name #:key (port (theme-menu-port))
                           (error-port (theme-menu-error-port)))
  "Switch the desktop to the palette @var{name} and answer the exit status.

Choosing a palette rewrites the override file two settings live in (keeping a
@file{.bak} of the previous one), re-renders every surface that embeds a colour,
puts the new palette's wallpaper on the screen and asks the running Emacs to load
the theme the palette wears.

A name that is not a palette is refused before anything is written: the settings
file is the one thing here whose corruption outlives the run.

@example
(theme-menu-apply \"nord\")
@end example"
  (let ((start (current-time)))
    (if (palette-known? name)
      (let* ((emacs (palette-emacs-theme-name (string->symbol name)))
             (id (theme-notification-id
                  (theme-notify (theme-notify-start-argv name)))))
        (theme-progress "settings" start name)
        (ensure-directory-tree! (dirname (theme-local-settings)))
        (when (file-exists? (theme-local-settings))
          (command-capture (list "cp" "-f" (theme-local-settings)
                                 (format #f "~a.bak" (theme-local-settings)))))
        (theme-setting-write! "heks-linux-palette" name)
        (theme-setting-write! "heks-linux-emacs-theme" emacs)
        (theme-progress "rendering" start name)
        (if (zero? (theme-render))
          (begin
            (theme-progress "wallpaper" start name)
            (theme-wallpaper)
            (theme-progress "emacs" start name)
            (theme-emacs-reload)
            (theme-progress "done" start name)
            (theme-notify (theme-notify-done-argv name #:id id))
            0)
          (begin
            (theme-progress "failed" start name)
            (theme-notify (theme-notify-failed-argv
                           (format #f "Palette failed: ~a" name)
                           (format #f "See ~a for details." (theme-log-file))
                           #:id id))
            1)))
      (begin
        (theme-progress "failed" start name)
        (theme-notify (theme-notify-failed-argv
                       (format #f "Unknown palette: ~a" name)
                       "Nothing was changed."))
        (format error-port "heks-theme-menu: unknown palette ~a~%" name)
        1))))

;; ===========================================
;; The program
;; ===========================================

(define* (theme-menu-list #:key (port (theme-menu-port)))
  "Draw the swatches that are missing, print one row per palette, and answer 0.

This is the menu's first question, and it is asked by both callers: hittir with
@env{WHELK_RETV} at zero, Rofi with @env{ROFI_RETV} at zero.
  "
  (palette-swatch-build)
  (for-each (lambda (row) (format port "~a~%" (theme-menu-line row)))
            (theme-menu-rows))
  0)

(define* (theme-menu-main args #:key (port (theme-menu-port)))
  "Answer the menu's two questions and exit.

@var{args} is @code{(command-line)}.  @env{WHELK_RETV} - hittir's - or
@env{ROFI_RETV} - Rofi's - at @code{1} means a row was taken, and the palette's
name is the first argument; an empty name is a menu somebody closed.  Anything
else is the menu asking for its rows.

@example
(theme-menu-main '(\"heks-theme-menu\" \"nord\"))
@end example"
  (let ((answer (or (getenv "WHELK_RETV") (getenv "ROFI_RETV")))
        (name (and (pair? (cdr args)) (cadr args))))
    (cond
      [(and answer (string=? answer "1"))
       (if (or (not name) (string-null? name))
         (exit 0)
         (exit (theme-menu-apply name)))]
      [else (exit (theme-menu-list #:port port))])))

(define (make-theme-picker-script)
  "Return @file{heks-theme-menu}: the launcher of the palette picker.

The program is @code{theme-menu-main}'s - the swatch cache, the rows, and the
switch - and this is the file the bar's glyph, the compositor's palette key, the
system menu's row and Rofi's @code{theme} mode all run.  One program, four
callers: the rows a person chooses from and the switch they get cannot disagree.

It re-renders itself from inside itself, which is what a palette switch does: the
launcher is written beside itself and renamed into place, so a running
interpreter is never pulled out from under its own file.

The form is named rather than left to the launcher's default: the default calls
@code{main}, this module's entry point is @code{theme-menu-main}, and a launcher
that calls a procedure nobody defines answers @samp{Unbound variable: main} on
every palette the bar's glyph offers.
  "
  (machine-launcher (theme-picker-filename) "heks-linux palette-picker"
                    #:form "(theme-menu-main (command-line))"))

;; The name the bar's palette glyph and the compositor's palette key open.
(define theme-picker-filename
  (make-parameter "heks-theme-menu"))

(define theme-picker-dir
  (make-parameter (format #f "~a/.local/bin"
                          (or (getenv "HOME") "/tmp"))))

(define (palette-picker-argv)
  "Return the command that opens the palette picker, as an argument vector.

The picker is @command{hittir}'s @option{--menu} mode reading the generated
@file{heks-theme-menu}, so the command is the menu file's own path - and it is an
argv because the bar's system menu hands it to @command{setsid} as arguments
rather than to a shell.

@example
(palette-picker-argv)
@result{} (\"hittir\" \"--menu\" \"/home/me/.local/bin/heks-theme-menu\")
@end example"
  (list "hittir" "--menu"
        (format #f "~a/~a" (theme-picker-dir) (theme-picker-filename))))

(define (palette-picker-command)
  "Return the command that opens the palette picker from a keybinding or a bar.

It is @code{palette-picker-argv}, written as the line a person would have typed:
the bar's click and the session's keybinding are strings, and the menu's row is
the vector beside them.

@example
(palette-picker-command)
@result{} \"hittir --menu /home/me/.local/bin/heks-theme-menu\"
@end example"
  (command-line-text (palette-picker-argv)))

(define* (install-palette-picker-config)
  "Write the palette picker script to @code{theme-picker-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/palette-picker-settings.scm} first, so a
machine that keeps its palettes somewhere else - or its Emacs bridge under
another name - can say so without forking the module."
  (log-info s "Installing the palette picker")
  (load-local-overrides '(heks-linux palette-picker)
                        'palette-picker-settings)
  (install-config-file! #:name (theme-picker-filename)
                        #:dir (theme-picker-dir)
                        #:contents (make-theme-picker-script)
                        #:perms 493)
  (log-success s "Installed the palette picker"))
