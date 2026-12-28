;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The two media, compared against each other.
;;
;; `packages-parity-spec' asks whether the two package lists describe the same
;; desktop; this file asks the same question of the two mediums.  Both are built
;; from one tree and one set of modules, and a fact that holds on one medium and
;; not the other is a person who booted the other one finding out.
;;
;; The comparison is of the rendered payloads, not of the modules: a medium is
;; what mklive and live-build put on the disk.  Void's payload has two halves -
;; `root/' for every disk and `live/' for the medium alone - and mklive copies the
;; second over the first, so a lookup asks `live/' first.  The Debian medium is one
;; tree, `config/includes.chroot'.
;;
;; What this file found when it was written: Void's payload published its commands
;; from `config.sh', which the live medium never runs, so `heks-setup`,
;; `heks-render` and `heks-upgrade` were not on a live Void medium's PATH - and
;; `heks-upgrade` was not on the *installed* one either, where the runit service
;; that runs it names `/usr/local/bin/heks-upgrade`.  The live mediums also said
;; different things about themselves: Debian's `/etc/os-release` named Heks and
;; Void's named the distribution underneath.

;;; Code:

(define-module (veritas unit image-parity-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux image)
  #:use-module (heks-linux image debian)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux upgrade)
  #:use-module (heks-linux user-settings)
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (and text (not (eq? #f (string-contains text fragment)))))

(define (void-render-dir)
  "Return the scratch directory the Void description is rendered into."
  (format #f "/tmp/heks-parity-void-~a" (getpid)))

(define (void-live-dirs)
  "Return the Void medium's payload halves, in the order mklive copies them.

The medium last: a file in @file{live/} is the one that lands, so it is the one
asked for first."
  (let ((dir (void-render-dir)))
    (install-image-config #:dir dir)
    (list (format #f "~a/~a" dir (image-live-payload-dir))
          (format #f "~a/root" dir))))

;; The description's prefix for a file that lands on the Debian medium, which is
;; where `debian-live-issue-path' and its neighbours count from.
(define debian-root-prefix "config/includes.chroot")

(define (debian-render-dir)
  "Return the scratch directory the Debian description is rendered into."
  (format #f "/tmp/heks-parity-debian-~a" (getpid)))

(define (debian-live-dirs)
  "Return the Debian medium's root, which is the whole of what it carries."
  (let ((dir (debian-render-dir)))
    (install-debian-image-config #:dir dir)
    (list (format #f "~a/~a" dir debian-root-prefix))))

(define (on-debian-medium path)
  "Return @var{path} as it is counted from the Debian medium's root."
  (string-drop path (string-length debian-root-prefix)))

(define (medium-path dirs path)
  "Return the first of @var{dirs} that holds @var{path}, or @code{#f}."
  (find (lambda (dir)
          (file-exists? (format #f "~a/~a" dir path)))
        dirs))

(define (medium-file dirs path)
  "Return the contents of @var{path} on the medium @var{dirs}, or @code{#f}."
  (let ((dir (medium-path dirs path)))
    (and dir
      (call-with-input-file (format #f "~a/~a" dir path) get-string-all))))

(define (on-both? dirs path)
  "Return @code{#t} when both media carry @var{path}."
  (and (if (medium-path (car dirs) path) #t #f)
    (if (medium-path (cadr dirs) path) #t #f)))

(define (carried-cases void debian)
  "Return the cases for what both media carry, at the same paths."
  (let ((both (list void debian)))
    (list
     (assert-equal #:expect '()
       #:got (remove (lambda (path) (on-both? both path))
                     '("usr/local/bin/heks-help"
                       "usr/local/bin/heks-session"
                       "usr/local/bin/heks-setup"
                       "usr/local/bin/heks-render"
                       "usr/local/bin/heks-upgrade"
                       "usr/local/lib/heks-linux/heks-setup"
                       "usr/local/lib/heks-linux/heks-render"
                       "usr/local/share/heks-linux/quickstart.txt"
                       "usr/share/wayland-sessions/heks-niri.desktop"
                       "usr/share/wayland-sessions/heks-labwc.desktop"
                       "etc/greetd/config.toml"
                       "etc/tuigreet/config.toml"
                       "etc/os-release"
                       "etc/nftables.conf"))
       #:name "The commands, the prompt's files and the ruleset are on both media")
     ;; A command a medium documents and does not carry is the quickstart naming a
     ;; program that is not on the PATH.  Both list the same five, and Void's were
     ;; published by a configuration phase its live medium never runs.
     (assert-equal #:expect '()
       #:got (remove (lambda (name)
                       (and (medium-path void (format #f "usr/local/bin/~a" name))
                         (medium-path debian (format #f "usr/local/bin/~a" name))))
                     '("heks-help" "heks-session" "heks-setup" "heks-render"
                       "heks-upgrade"))
       #:name "And every one of them is where a shell looks for a program"))))

(define (identity-cases void debian)
  "Return the cases for what the two media say about the systems they run."
  (list
   (assert-true (contains? (medium-file void "etc/os-release") "NAME=\"Heks GNU/Linux\"")
     #:name "The Void medium says Heks GNU/Linux, not the distribution underneath")
   (assert-true (contains? (medium-file debian "etc/os-release") "NAME=\"Heks GNU/Linux\"")
     #:name "And so does the Debian medium")
   (assert-true (contains? (medium-file void "etc/os-release") "ID=heks")
     #:name "With the same identifier on both")
   ;; The live banner is what a person at a console reads: it names the account the
   ;; medium logs in as, and that account is each distribution's to choose.
   (assert-true (contains? (medium-file void "etc/issue") (image-live-user))
     #:name "The Void medium's consoles name the account they log in as")
   (assert-true (contains? (medium-file debian (on-debian-medium (debian-live-issue-path)))
                           (debian-live-user))
     #:name "And the Debian medium's name theirs")))

(define (prompt-cases void debian)
  "Return the cases for the login prompt, which both media carry."
  (let ((wrapper greeter-session-wrapper))
    (list
     (assert-true (contains? (medium-file void "etc/greetd/config.toml")
                             "tuigreet --cmd")
       #:name "The Void medium's prompt is tuigreet")
     (assert-true (contains? (medium-file debian "etc/greetd/config.toml")
                             "tuigreet --cmd")
       #:name "As is the Debian medium's")
     (assert-true (contains? (medium-file void "etc/greetd/config.toml") wrapper)
       #:name "And the session behind the Void prompt is the tree's wrapper")
     (assert-true (contains? (medium-file debian "etc/greetd/config.toml") wrapper)
       #:name "As it is behind the Debian one")
     (assert-true (contains? (medium-file void "etc/greetd/config.toml")
                             (greeter-session))
       #:name "And both default to the tree's own session")
     (assert-true (contains? (medium-file debian "etc/greetd/config.toml")
                             (greeter-session))
       #:name "Whose compositor the Debian medium now builds too")
     (assert-equal #:expect (greeter-config)
       #:got (medium-file debian "etc/tuigreet/config.toml")
       #:name "The Debian prompt's look is the module's text")
     (assert-equal #:expect (greeter-config)
       #:got (medium-file void "etc/tuigreet/config.toml")
       #:name "And the Void prompt's look is the same file"))))

(define (schedule-cases void debian)
  "Return the cases for the unattended upgrade both media schedule."
  (let ((program (format #f "/usr/local/bin/~a" (upgrade-filename))))
    (list
     (assert-true (contains? (medium-file void (format #f "etc/sv/~a/run"
                                                       (upgrade-filename)))
                             (format #f "~a --system" program))
       #:name "Void's schedule runs the program by the path it is on")
     (assert-true (contains? (medium-file debian "etc/systemd/system/heks-upgrade.service")
                             (format #f "ExecStart=~a --system" program))
       #:name "And Debian's timer asks for the same path")
     (assert-true (if (and (medium-path void (string-drop program 1))
                        (medium-path debian (string-drop program 1)))
                    #t
                    #f)
       #:name "A path both of them actually carry"))))

(define (console-cases void debian)
  "Return the cases for the console greetd takes, which one owner has."
  (list
   (assert-true (if (medium-path void "etc/sv/agetty-tty1/down") #t #f)
     #:name "The Void medium parks its getty on the console the prompt takes")
   (assert-true (equal? "/dev/null"
                        (false-if-exception
                         (readlink (format #f "~a/etc/systemd/system/~a"
                                           (car debian)
                                           (debian-greetd-getty)))))
     #:name "The Debian medium masks its own, which is how systemd says it")))

(define (read-file path)
  "Return the whole of @var{path}, or the empty string when it is not there."
  (if (file-exists? path)
    (call-with-input-file path get-string-all)
    ""))

(define (matched text pattern)
  "Return the first capture group of @var{pattern} in @var{text}, or @code{#f}."
  (let ((m (string-match pattern text)))
    (and m (match:substring m 1))))

(define (dconf-setting text key)
  "Return the value the dconf writer launcher gives @var{key} in @var{text}.

The launcher's expression is one single-quoted shell word, so the value's own
quotes travel as @samp{'\\''}; undo that before reading the pair."
  (matched (string-replace-substring text "'\\''" "'")
           (format #f "\"/heks-linux/~a\" \\. \"'([^']*)'\"" key)))

(define (setting-pairs void debian)
  "Return every setting the two media share, as @code{(NAME VOID DEBIAN)} rows.

The values are read out of the two renders - the description scripts and the
homes they carry - and not out of the modules that wrote them: what a medium
carries is a file, and a file is what a person boots."
  (let* ((home (format #f "usr/local/lib/heks-linux/~a" (image-home-dir)))
         (home-file (lambda (dirs name)
                      (or (medium-file dirs (format #f "~a/~a" home name)) "")))
         (dconf-of (lambda (dirs)
                     (home-file dirs
                                ".local/bin/write-heks-linux-dconf-settings")))
         (void-config (read-file (format #f "~a/config.sh" (void-render-dir))))
         (debian-config (or (medium-file debian "etc/live/config.conf") "")))
    (list
     (list 'hostname
           (matched void-config "echo ([^ ]+) > /etc/hostname")
           (matched debian-config "LIVE_HOSTNAME=\"([^\"]*)\""))
     (list 'language
           (dconf-setting (dconf-of void) "lang")
           (dconf-setting (dconf-of debian) "lang"))
     (list 'timezone
           (dconf-setting (dconf-of void) "timezone")
           (dconf-setting (dconf-of debian) "timezone"))
     (list 'palette
           (dconf-setting (dconf-of void) "palette")
           (dconf-setting (dconf-of debian) "palette"))
     (list 'keyboard-layout
           (matched (home-file void ".config/niri/config.kdl")
                    "layout \"([^\"]*)\"")
           (matched (home-file debian ".config/niri/config.kdl")
                    "layout \"([^\"]*)\""))
     (list 'session
           (matched (or (medium-file void "etc/greetd/config.toml") "")
                    "command = ([^\n]*)")
           (matched (or (medium-file debian "etc/greetd/config.toml") "")
                    "command = ([^\n]*)"))
     (list 'palette-background
           (matched (home-file void ".config/kitty/kitty.conf")
                    "\nbackground (#[0-9a-fA-F]+)")
           (matched (home-file debian ".config/kitty/kitty.conf")
                    "\nbackground (#[0-9a-fA-F]+)"))
     (list 'palette-foreground
           (matched (home-file void ".config/kitty/kitty.conf")
                    "\nforeground (#[0-9a-fA-F]+)")
           (matched (home-file debian ".config/kitty/kitty.conf")
                    "\nforeground (#[0-9a-fA-F]+)"))
     (list 'icon-theme
           (matched (home-file void ".config/gtk-3.0/settings.ini")
                    "gtk-icon-theme-name=([^\n]*)")
           (matched (home-file debian ".config/gtk-3.0/settings.ini")
                    "gtk-icon-theme-name=([^\n]*)"))
     (list 'font
           (matched (home-file void ".config/gtk-3.0/settings.ini")
                    "gtk-font-name=([^\n]*)")
           (matched (home-file debian ".config/gtk-3.0/settings.ini")
                    "gtk-font-name=([^\n]*)")))))

(define (settings-cases void debian)
  "Return the cases for the settings both media carry, compared as values.

Two descriptions rendered from one tree can drift on a value the text around it
does not mention: a hostname written in one script and in the other's live
config, a keyboard layout in a home both carry, a palette colour in a terminal
file.  Each shared setting is named here, read from both renders, and compared.
"
  (let* ((pairs (setting-pairs void debian))
         (absent (filter (lambda (row)
                           (or (not (second row)) (not (third row))))
                         pairs))
         (different (filter (lambda (row)
                              (not (equal? (second row) (third row))))
                            pairs)))
    (list
     (assert-equal #:expect '()
       #:got (map car absent)
       #:name "Every shared setting is present in both renders")
     (assert-equal #:expect '()
       #:got (map (lambda (row)
                    (list (car row) (second row) (third row)))
                  different)
       #:name "And both renders agree on its value")
     (assert-equal #:expect (heks-linux-hostname)
       #:got (second (assq 'hostname pairs))
       #:name "The hostname both mediums live under is the tree's")
     (assert-equal #:expect (heks-linux-language)
       #:got (second (assq 'language pairs))
       #:name "The language both carry is the tree's")
     (assert-equal #:expect (heks-linux-timezone)
       #:got (second (assq 'timezone pairs))
       #:name "And the timezone")
     (assert-equal #:expect (symbol->string (heks-linux-palette))
       #:got (second (assq 'palette pairs))
       #:name "Both paint the palette this tree names")
     (assert-equal #:expect (heks-linux-keyboard-layout)
       #:got (second (assq 'keyboard-layout pairs))
       #:name "The keyboard layout in both homes is the tree's")
     (assert-true (contains? (or (second (assq 'session pairs)) "")
                             (greeter-session))
       #:name "And the prompt on both starts the session the tree names"))))

(define (spec)
  (let* ((void (void-live-dirs))
         (debian (debian-live-dirs)))
    (veritas-run
      (suite "What Both Media Carry, And What Both Say"
        (test "The Commands, The Prompt And The Ruleset" (carried-cases void debian))
        (test "What The Media Say They Are" (identity-cases void debian))
        (test "The Prompt Both Media Carry" (prompt-cases void debian))
        (test "The Settings Both Media Carry" (settings-cases void debian))
        (test "The Schedule Both Media Ship" (schedule-cases void debian))
        (test "The Console One Owner Has" (console-cases void debian))))))
