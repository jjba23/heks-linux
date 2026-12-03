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
  #:use-module (heks-linux palette)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (welcome-config install-welcome-config
                           welcome-config-dir welcome-config-filename
                           welcome-settings welcome-sections welcome-sections-form
                           welcome-doc-url welcome-installed-path
                           welcome-card-width welcome-card-height
                           welcome-command))

(define s
  (scriba-auto-logger))

;; The card's largest size, in pixels.  The height is a cap rather than a
;; promise: heill grows the card with its rows up to this and scrolls after it.
(define welcome-card-width
  (make-parameter 780))

(define welcome-card-height
  (make-parameter 760))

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
                      (url #f))
  "Return one row of the screen, as the alist heill decodes.

Exactly one of @var{command} and @var{url} is named: a row either runs the
tree's own verb or opens a page.  @var{hint} is the chord that does the same
thing from the keyboard, drawn as a keycap - which is how a welcome screen
teaches the bindings it is a shortcut for."
  (append (list (cons 'label label)
                (cons 'description description)
                (cons 'icon icon)
                (cons 'hint hint)
                (cons 'command command)
                (cons 'url url))))

(define (welcome-sections)
  "Return the screen's sections, in the order a person reads them.

The first is the reading: three pages that answer what a new machine is.  The
second is the desktop itself, one row per surface with the chord beside it, so
the card is also the cheatsheet.  The third is what to do when something is off,
which is the one question a welcome screen usually forgets."
  (list
   (list (cons 'title (G_ "Start here"))
         (cons 'description
               (G_ "The manual, in the order a new machine needs it."))
         (cons 'rows
               (list (welcome-row (G_ "The manual")
                                  (G_ "Every page, and where to start.")
                                  #:icon "help-browser-symbolic"
                                  #:url (welcome-doc-url "index.org"))
                     (welcome-row (G_ "Installation, step by step")
                                  (G_ "The requirements, the seven lines, and the live medium.")
                                  #:icon "system-software-install-symbolic"
                                  #:url (welcome-doc-url "installation.org"))
                     (welcome-row (G_ "The command deck")
                                  (G_ "Every Maak task, and when to reach for it.")
                                  #:icon "utilities-terminal-symbolic"
                                  #:url (welcome-doc-url "commands.org"))
                     (welcome-row (G_ "Keybindings")
                                  (G_ "Every chord this session binds, one page per application.")
                                  #:icon "input-keyboard-symbolic"
                                  #:url (welcome-doc-url "keybindings.org")))))
   (list (cons 'title (G_ "The desktop"))
         (cons 'description
               (G_ "Each row does what it says, and the chord does the same from the keyboard."))
         (cons 'rows
               (list (welcome-row (G_ "The launcher")
                                  (G_ "Applications, windows, files and the clipboard.")
                                  #:hint "Super+Space"
                                  #:icon "system-search-symbolic"
                                  #:command "hittir --launcher")
                     (welcome-row (G_ "Pick a palette")
                                  (G_ "Repaints the desktop, the bar and Emacs in about a second.")
                                  #:hint "Super+Shift+C"
                                  #:icon "preferences-desktop-theme-symbolic"
                                  #:command (palette-picker-command))
                     (welcome-row (G_ "Pick a wallpaper")
                                  (G_ "The whole collection, as one window with a preview.")
                                  #:hint "Super+Shift+W"
                                  #:icon "preferences-desktop-wallpaper-symbolic"
                                  #:command "skyla pick")
                     (welcome-row (G_ "The session menu")
                                  (G_ "About this system, the ways in, and the ways out.")
                                  #:icon "system-shutdown-symbolic"
                                  #:command "hittir --session-menu"))))
   (list (cons 'title (G_ "If something is off"))
         (cons 'description
               (G_ "Where to look before changing anything."))
         (cons 'rows
               (list (welcome-row (G_ "When it does not work")
                                  (G_ "The failures that actually happen, and the page that explains each.")
                                  #:icon "dialog-warning-symbolic"
                                  #:url (welcome-doc-url "troubleshooting.org"))
                     (welcome-row (G_ "Report a bug")
                                  (G_ "A report with the command you ran is worth ten without it.")
                                  #:icon "dialog-information-symbolic"
                                  #:url "https://github.com/jjba23/heks-linux/issues"))))))

(define (welcome-row-form row)
  "Render one row alist as a @code{(row ...)} form.

A key the row did not name is left out rather than printed as @code{#f}, so the
file reads like one a person wrote: a row that opens a page has no command in
it, and saying so with nothing is clearer than saying it with @code{#f}."
  (cons 'row
        (apply append
               (map (lambda (key)
                      (let ((value (assoc-ref row key)))
                        (if value
                          (list (symbol->keyword key) value)
                          '())))
                    '(label description hint icon command url)))))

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
welcome screen is read once, in a hurry, over whatever is behind it."
  `(heill!
    #:title "Heill!"
    #:greeting ,(G_ "Welcome to the Heks-Linux session")
    #:subtitle ,(G_ "Heill is Old Norse for hail, and for being whole.")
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
    #:show-at-login #t))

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
