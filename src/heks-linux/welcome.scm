;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders @file{~/.config/heill/settings.scm}, the welcome screen a session
;; greets its account with.
;;
;; The screen itself is [[https://github.com/jjba23/heill][heill]], a program of
;; the collection: it draws one layer-shell card, every row of it runs a command
;; or opens an address, and its footer's checkbox ends it for good.  What this
;; module decides is *which* rows: the manual, the three chords the desktop is
;; built around, the two pickers, and the two places to go when something is
;; off - each one the tree's own verb rather than a description of it.
;;
;; The file is an S-expression printed with @code{pretty-print}, so the spec
;; reads it back and asserts on the rows.  A palette switch re-renders it
;; because the material is the palette's: the pane, the ink, the accent, the
;; veil and the opacity all come from the one symbol the desktop is wearing.
;;
;; What this module refuses to do: it does not know whether the screen was
;; dismissed.  That is machine state, written by the checkbox under
;; @file{$XDG_STATE_HOME/heill}, and a render that rewrote it would be a
;; reconfigure that un-dismissed a screen somebody asked to be rid of.  A
;; machine that never wants it says @code{#:show-at-login #f} here instead.

;;; Code:

(define-module (heks-linux welcome)
  #:declarative? #t
  #:use-module (ice-9 pretty-print)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux model)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (welcome-config install-welcome-config
                           welcome-config-dir welcome-config-filename
                           welcome-settings welcome-sections welcome-sections-form
                           welcome-section
                           welcome-doc-url welcome-installed-path
                           welcome-card-width welcome-card-height
                           welcome-title welcome-greeting welcome-subtitle
                           welcome-show-at-login? welcome-timeout-seconds
                           welcome-extra-css
                           welcome-command welcome-show-command
                           welcome-check-command))

(define s
  (scriba-auto-logger))

;; The card's largest size, in pixels.  The height is a cap rather than a
;; promise: heill grows the card with its rows up to this and scrolls after it.
(define welcome-card-width
  (make-parameter 780))

(define welcome-card-height
  (make-parameter 760))

;; The words, and the three switches of heill's own screen, as a machine answers
;; them.  They are parameters because that is what an override file can set -
;; `(welcome-show-at-login? #f)' in ~/.config/heks-linux/welcome-settings.scm is
;; a value this render reads, while a redefined procedure in the same file would
;; be a function the declarative module had already compiled away.
;;
;; The three words default to #f and are answered at render time rather than
;; here: a translated string comes from the catalogue `maak home-reconfigure'
;; compiles at the start of its render, which is after this module is loaded, so
;; a default computed in this file would always be the English one.
(define welcome-title
  (make-parameter #f))

(define welcome-greeting
  (make-parameter #f))

(define welcome-subtitle
  (make-parameter #f))

;; #f is the settings file that never wants the screen - heill's own answer for
;; it, so no dismissal marker is involved and `heill --reset' does not undo it.
(define welcome-show-at-login?
  (make-parameter #t))

;; Seconds before the card closes itself; 0 is off, and it is off by default.  A
;; welcome screen may hurry; it may not vanish while somebody is reading it, and
;; a number here is a machine saying it wants the hurry.
(define welcome-timeout-seconds
  (make-parameter 0))

;; Appended after heill's own stylesheet, for the look a palette cannot say.
(define welcome-extra-css
  (make-parameter ""))

(define welcome-config-filename
  (make-parameter "settings.scm"))

(define welcome-config-dir
  (make-parameter (format #f "~a/.config/heill"
                          (or (getenv "HOME") "/tmp"))))

(define (welcome-doc-url page)
  "Return the address of @var{page}, one page of this tree's manual.

The manual is Org in the repository, and the forge renders it: a page is one
address rather than a second copy of the prose in a settings file, so a row
opens the same words the site serves."
  (format #f "https://github.com/jjba23/heks-linux/blob/trunk/docs/~a" page))

(define* (welcome-row label description #:key (hint #f) (icon #f) (command #f)
                      (url #f) (keywords '()) (once? #f))
  "Return one row of the screen, as the alist heill decodes.

Exactly one of @var{command} and @var{url} is named: a row either runs the
tree's own verb or opens a page.  @var{hint} is the chord that does the same
thing from the keyboard, drawn as a keycap - which is how a welcome screen
teaches the bindings it is a shortcut for.

@var{keywords} are the words the card's filter finds this row by, and they are
the reason the filter is worth typing at: a row labelled *Pick a palette* answers
@code{colour} and @code{theme}, words its label never says.  @var{once?} asks
heill to hide the row after it has been run, which is what a day-one page wants -
the installation guide is read on the first login, not the hundredth."
  (append (list (cons 'label label)
                (cons 'description description)
                (cons 'icon icon)
                (cons 'hint hint)
                (cons 'keywords keywords)
                (cons 'once once?)
                (cons 'command command)
                (cons 'url url))))

(define* (welcome-section title description #:key (rows '()))
  "Return one section of the screen, as the alist heill decodes.

The rows are drawn in the order they are listed, so the first one is the first
thing a person can click."
  (list (cons 'title title)
        (cons 'description description)
        (cons 'rows rows)))

(define (welcome-sections)
  "Return the screen's sections, in the order a person reads them.

The first is the reading: the pages that answer what a new machine is.  The
second is the desktop itself, one row per surface with the chord beside it, so
the card is also the cheatsheet.  The third is what to do when something is off,
which is the one question a welcome screen usually forgets."
  (list
   (welcome-section
    (G_ "Start here")
    (G_ "The manual, in the order a new machine needs it.")
    #:rows
    (list
     (welcome-row (G_ "The manual")
                  (G_ "Every page, and where to start.")
                  #:icon "help-browser-symbolic"
                  #:keywords (list (G_ "manual") (G_ "docs") (G_ "help")
                                   (G_ "pages"))
                  #:url (welcome-doc-url "index.org"))
     (welcome-row (G_ "Installation, step by step")
                  (G_ "The requirements, the seven lines and the live medium.")
                  #:icon "system-software-install-symbolic"
                  ;; The one row that is for the first day: what it answers is
                  ;; done once, and a card that keeps offering it is a card
                  ;; nobody reads after the first week.  `heill --reset-used'
                  ;; offers it again.
                  #:once? #t
                  #:keywords (list (G_ "install") (G_ "installation")
                                   (G_ "requirements") (G_ "medium"))
                  #:url (welcome-doc-url "installation.org"))
     (welcome-row (G_ "The command deck")
                  (G_ "Every Maak task, and when to reach for it.")
                  #:icon "utilities-terminal-symbolic"
                  #:keywords (list (G_ "maak") (G_ "tasks") (G_ "commands")
                                   (G_ "terminal"))
                  #:url (welcome-doc-url "commands.org"))
     (welcome-row (G_ "Keybindings")
                  (G_ "Every chord this session binds, one page per application.")
                  #:icon "input-keyboard-symbolic"
                  #:keywords (list (G_ "keys") (G_ "chords") (G_ "shortcuts")
                                   (G_ "keyboard"))
                  #:url (welcome-doc-url "keybindings.org"))))
   (welcome-section
    (G_ "The desktop")
    (G_ "Each row runs the thing it names, and the chord beside it does the same.")
    #:rows
    (append
     (list
      ;; The first row is the one that survives everything else on the card
      ;; failing: a session with no browser, no store and no render still has a
      ;; terminal, and that is where the task, the log and the fix are typed.
      (welcome-row (G_ "A terminal")
                   (G_ "A shell on this machine: the tasks, logs and fixes.")
                   #:hint "Super+Return"
                   #:icon "utilities-terminal-symbolic"
                   #:keywords (list (G_ "terminal") (G_ "shell") (G_ "console")
                                    (G_ "kitty") (G_ "logs") (G_ "command line"))
                   #:command "kitty")
      (welcome-row (G_ "The launcher")
                   (G_ "Applications, windows, files and the clipboard.")
                   #:hint "Super+Space"
                   #:icon "system-search-symbolic"
                   #:keywords (list (G_ "apps") (G_ "applications") (G_ "search")
                                    (G_ "windows") (G_ "files")
                                    (G_ "clipboard"))
                   #:command "hittir --launcher")
      (welcome-row (G_ "Pick a palette")
                   (G_ "Repaints the desktop, the bar and Emacs in a second.")
                   #:hint "Super+Shift+C"
                   #:icon "preferences-desktop-theme-symbolic"
                   ;; The row's label says palette and its filter has to answer
                   ;; the word people actually type.
                   #:keywords (list (G_ "colour") (G_ "color") (G_ "theme")
                                    (G_ "themes") (G_ "look") (G_ "style"))
                   #:command (palette-picker-command))
      (welcome-row (G_ "Pick a wallpaper")
                   (G_ "The whole collection, with a preview of the choice.")
                   #:hint "Super+Shift+W"
                   #:icon "preferences-desktop-wallpaper-symbolic"
                   #:keywords (list (G_ "wallpaper") (G_ "background")
                                    (G_ "picture") (G_ "image") (G_ "skyla"))
                   #:command "skyla pick")
      (welcome-row (G_ "The displays")
                   (G_ "Arrange the monitors, and keep the layout that works.")
                   #:hint "Super+Shift+P"
                   #:icon "video-display-symbolic"
                   #:keywords (list (G_ "monitors") (G_ "screens")
                                    (G_ "display") (G_ "resolution")
                                    (G_ "vindauga"))
                   #:command "vindauga")
      (welcome-row (G_ "The session menu")
                   (G_ "About this system, the ways in and the ways out.")
                   #:icon "system-shutdown-symbolic"
                   #:keywords (list (G_ "logout") (G_ "log out") (G_ "lock")
                                    (G_ "power") (G_ "reboot") (G_ "shutdown")
                                    (G_ "suspend"))
                   #:command (hittir-session-menu-command)))
     ;; The local model's row exists only where the model is installed: a card
     ;; that advertises a model this machine has not got is the failure the
     ;; welcome screen exists to avoid.
     (if (model-installed?)
       (list
        (welcome-row (G_ "Ask the local model")
                     (G_ "A local assistant, with no account and no network.")
                     #:hint "Super+Shift+I"
                     #:icon "utilities-terminal-symbolic"
                     #:keywords (list (G_ "model") (G_ "local") (G_ "llm")
                                      (G_ "ask") (G_ "ai"))
                     #:command "heks-model ask --prompt"))
       '())))
   (welcome-section
    (G_ "If something is off")
    (G_ "Where to look before changing anything.")
    #:rows
    (list
     ;; Every other page on the card is a URL, and a URL needs a browser: the
     ;; one document that is on the machine is the quickstart the medium prints,
     ;; and it is what a machine whose setup did not finish can still read.
     (welcome-row (G_ "The quickstart, offline")
                  (G_ "What the medium prints: install, stores, boot.")
                  #:icon "text-x-generic-symbolic"
                  #:keywords (list (G_ "quickstart") (G_ "offline")
                                   (G_ "first boot") (G_ "stores")
                                   (G_ "setup") (G_ "install"))
                  #:command "kitty -e heks-help")
     (welcome-row (G_ "When it does not work")
                  (G_ "The failures that happen, and the page for each.")
                  #:icon "dialog-warning-symbolic"
                  #:keywords (list (G_ "broken") (G_ "problem")
                                   (G_ "troubleshooting") (G_ "error"))
                  #:url (welcome-doc-url "troubleshooting.org"))
     (welcome-row (G_ "Report a bug")
                  (G_ "A report with the command you ran is worth ten without it.")
                  #:icon "dialog-information-symbolic"
                  #:keywords (list (G_ "bug") (G_ "issue") (G_ "report")
                                   (G_ "feedback"))
                  #:url "https://github.com/jjba23/heks-linux/issues")))))

(define (welcome-row-form row)
  "Render one row alist as a @code{(row ...)} form.

A key the row did not name is left out rather than printed as @code{#f}, so the
file reads like one a person wrote: a row that opens a page has no command in
it, and saying so with nothing is clearer than saying it with @code{#f}.  A key
that carries a form of its own - the keywords are a list, @code{#:once} is a
boolean - is printed as that form rather than as a string."
  (cons 'row
        (apply append
               (map (lambda (key)
                      (let ((value (assoc-ref row key)))
                        (cond
                          [(not value) '()]
                          [(eq? key 'keywords) (list #:keywords (list 'quote value))]
                          [(eq? key 'once) (list #:once value)]
                          [else (list (symbol->keyword key) value)])))
                    '(label description hint icon keywords once command url)))))

(define (welcome-sections-form)
  "Render the screen's sections as the @code{(section ...)} forms heill reads."
  (map (lambda (section)
         `(section #:title ,(assoc-ref section 'title)
                   #:description ,(assoc-ref section 'description)
                   #:rows (list ,@(map welcome-row-form
                                       (assoc-ref section 'rows)))))
       (welcome-sections)))

(define* (welcome-settings #:key (palette (heks-linux-palette))
                           (sans-font (heks-linux-sans-font)))
  "Return the heill settings file as one S-expression.

@var{palette} supplies the card's material - the pane, the ink, the accent, the
veil and the opacity - and @var{sans-font} its face; both default to what the
desktop wears.  The ink is measured against the pane rather than assumed, and
the pane is drawn at the palette's surface opacity raised to a floor of 0.92: a
welcome screen is read once, in a hurry, over whatever is behind it.

The words are the parameters' when a machine has set one, and this tree's
translated ones otherwise - see `welcome-greeting' for why the default is
answered here rather than in its definition."
  `(heill!
    #:title ,(or (welcome-title) "Heill!")
    #:greeting ,(or (welcome-greeting)
                  (G_ "Welcome to the Heks-Linux session"))
    #:subtitle ,(or (welcome-subtitle)
                  (G_ "Heill is Old Norse for hail, and for being whole."))
    #:skin (skin #:background ,(get-color palette 'background)
                 #:foreground ,(readable-ink
                                (get-color palette 'background)
                                (list (get-color palette 'text)
                                      (get-color palette 'primary)))
                 #:accent ,(get-color palette 'primary)
                 #:border-color ,(hex-to-rgba (get-color palette 'text-l)
                                              #:alpha 0.15)
                 #:veil ,(hex-to-rgba (get-color palette 'background-l)
                                      #:alpha 0.55)
                 #:radius 20
                 #:opacity ,(max 0.92 (get-surface-opacity palette))
                 #:font ,sans-font
                 #:font-size "11pt")
    #:sections (list ,@(welcome-sections-form))
    #:dismiss ,(G_ "Never show this again")
    #:close ,(G_ "Let's go")
    #:width ,(welcome-card-width)
    #:height ,(welcome-card-height)
    #:timeout ,(welcome-timeout-seconds)
    #:extra-css ,(welcome-extra-css)
    #:show-at-login ,(welcome-show-at-login?)))

(define* (welcome-config #:key (palette (heks-linux-palette))
                         (sans-font (heks-linux-sans-font)))
  "Render the heill @file{settings.scm} file as text."
  (call-with-output-string
    (lambda (port)
      (format port
              ";;; heill -- generated by heks-linux, do not edit
;;;
;;; Rendered from (heks-linux welcome); edit that module, or set a value in
;;; ~a/heks-linux/welcome-settings.scm and run `maak install-welcome' again.
;;; heill reads this file when it starts, and `maak install-theme' renders it
;;; again on a palette switch, because the card is drawn in the palette.

"
              (or (getenv "XDG_CONFIG_HOME")
                (format #f "~a/.config" (or (getenv "HOME") "/tmp"))))
      (display "(use-modules (heill config))\n\n" port)
      (pretty-print (welcome-settings #:palette palette #:sans-font sans-font)
                    port)
      (newline port))))

(define (welcome-installed-path)
  "Return @file{settings.scm}'s absolute path.

A session runs the command inside single quotes, where a shell expands nothing,
so a leading @file{~/} has to be expanded here rather than there."
  (let ((directory (welcome-config-dir)))
    (format #f "~a/~a"
            (if (string-prefix? "~/" directory)
              (format #f "~a/~a"
                      (or (getenv "HOME") "/tmp")
                      (substring directory 2))
              directory)
            (welcome-config-filename))))

(define (welcome-command)
  "Return the command a session runs to show the screen.

The rendered file is named rather than left to the program's default, because a
machine that keeps its settings somewhere else is still a machine this module
rendered for.  The dismissal marker is not consulted here: heill answers that
itself, and a session that asked first would be a second copy of the answer."
  (format #f "heill --config ~a" (welcome-installed-path)))

(define (welcome-show-command)
  "Return the command that shows the screen now, dismissed or not.

The session's own command leaves the answer to heill; this one overrides it,
which is what the keybinding that reopens the card wants: a machine that ticked
*Never show this again* still has a way back that is not
@command{heill --reset} in a terminal.  The file is named for
`welcome-command`'s reason."
  (format #f "heill --show --config ~a" (welcome-installed-path)))

(define (welcome-check-command)
  "Return the command that reads the rendered file and names what a card cannot draw.

@command{--check-config} decodes the file the way the card does and reports every
row with neither a command nor an address, every address with no scheme, and
every key the language does not have - the findings a renderer cannot see,
because it wrote the file rather than reading it.  It exits non-zero when there
is one, so `maak install-welcome' can run it as a check rather than as a report."
  (format #f "heill --check-config --config ~a" (welcome-installed-path)))

(define* (install-welcome-config)
  "Write the welcome screen's settings file to @code{welcome-config-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/welcome-settings.scm} first, which is how a
machine replaces a row or a word without forking the module."
  (log-info s "Installing the welcome screen's settings")
  (load-local-overrides '(heks-linux welcome)
                        'welcome-settings)
  (install-config-file! #:name (welcome-config-filename)
                        #:dir (welcome-config-dir)
                        #:contents (welcome-config #:palette (heks-linux-palette)
                                                   #:sans-font (heks-linux-sans-font)))
  (log-success s "Installed the welcome screen's settings"))

;;; welcome.scm ends here
