;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux grub).
;;
;; The boot menu is three files and each is checked here for the thing that
;; makes it worth having: the theme names the picture it draws and the keys under
;; it, the defaults are the timeout and the command line the install worked out,
;; and the entries are a *shell script* - grub-mkconfig runs it and takes what it
;; prints - so it is checked with the shell that runs it and then read for the
;; entries it promises.
;;
;; IMPORTANT contributor note:
;;
;; `assert-true' and friends are *pure constructors*: they return a closure the
;; veritas runner later applies to a context.  When such a call sits in a
;; non-final position of a body (inside a `let', say), Guile's optimizer deletes
;; the call and the assertion silently never runs.  Always pass assertions as
;; direct arguments to `test', as this file does.

;;; Code:

(define-module (veritas unit grub-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux grub)
  #:use-module (heks-linux identity)
  #:use-module (heks-linux palette)
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (write-temp name contents)
  "Write @var{contents} to a file in /tmp called @var{name}, and return its path."
  (let ((path (format #f "/tmp/heks-grub-spec-~a-~a" (getpid) name)))
    (call-with-output-file path (lambda (port) (display contents port)))
    path))

(define (shell-parses? contents)
  "Return @code{#t} when @var{contents} parses as the shell that will run it."
  (let ((path (write-temp "script" contents)))
    (zero? (status:exit-val (system* "sh" "-n" path)))))

(define (unquoted value)
  "Return @var{value} without the quotes GRUB's parser wants around it."
  (if (and (string? value)
        (>= (string-length value) 2)
        (char=? #\" (string-ref value 0)))
    (substring value 1 (- (string-length value) 1))
    value))

(define (component-property theme component name)
  "Return what @var{name} is set to inside @code{+ @var{component} { ... }}.

A component's values are bare where the view's are quoted, so what comes back is
the value itself: @code{#3fb83f} is the colour a menu entry is drawn in, and
@code{\"#3fb83f\"} is a string that looks like one."
  (let* ((open (format #f "+ ~a {" component))
         (start (string-contains theme open)))
    (and start
      (let* ((body (substring theme start))
             (end (string-contains body "\n}"))
             (block (if end (substring body 0 end) body)))
        (let loop ((lines (string-split block #\newline)))
          (cond [(null? lines) #f]
                [else
                  (let* ((line (string-trim-both (car lines)))
                         (at (string-index line #\=)))
                    (if (and at
                          (not (string-prefix? "#" line))
                          (string=? (string-trim-both (substring line 0 at))
                                    name))
                      (unquoted
                       (string-trim-both (substring line (+ at 1))))
                      (loop (cdr lines))))]))))))

(define (theme-cases)
  "Return the cases for the theme.

A theme is a file GRUB reads before it can draw anything, and every key in it is
one gfxmenu understands: the picture, the title, the menu, and the two labels
that name the keys a person does not know are there."
  (let ((theme (grub-theme)))
    (list (assert-equal #:expect "/boot/grub/themes/heks/theme.txt"
            #:got (grub-theme-path)
            #:name "The theme is on /boot, outside the encryption, where GRUB can read it")
          (assert-true (contains? theme "desktop-image: \"matrix.png\"")
            #:name "It draws the picture the payload carries")
          (assert-true (contains? theme (format #f "title-text: \"~a\""
                                                (string-upcase heks-name)))
            #:name "The title is the system's name")
          (assert-true (contains? theme "item_color = \"#3fb83f\"")
            #:name "The entries are the palette's green, on black")
          ;; The menu has no pixmap, so GRUB draws the selected entry's ink and
          ;; nothing behind it: a dark selected colour on a dark screen is an
          ;; entry a person cannot read, and one that only says so when a machine
          ;; is already in trouble.  AA's floor for body text is 4.5.
          (assert-true (>= (contrast-ratio (component-property theme "boot_menu"
                                                               "selected_item_color")
                                           (unquoted
                                            (assoc-ref (theme-top-level-properties theme)
                                                       "desktop-color")))
                           4.5)
            #:name "And the selected entry reads against the screen it is drawn on")
          ;; Reading is not enough: with no bar to mark it, the entry under the
          ;; cursor has to be the brighter one by a margin the eye catches, or a
          ;; menu of six equal rows says nothing about where a press of Enter
          ;; goes.
          (assert-true (>= (/ (relative-luminance
                               (component-property theme "boot_menu"
                                                   "selected_item_color"))
                              (relative-luminance
                               (component-property theme "boot_menu" "item_color")))
                           2)
            #:name "And is at least twice as bright as the entries it stands among")
          (assert-true (contains? theme "e edits an entry")
            #:name "The keys a boot menu never says are written under the menu")
          (assert-true (contains? theme "f firmware")
            #:name "Including the one that reaches the firmware")
          (assert-true (contains? theme "terminal-font")
            #:name "The command line and the pager use the same font as the menu"))))

;;; What @file{grub-core/gfxmenu/theme_loader.c} accepts above the first
;;; component: the view's own properties, and nothing else.  `left', `top',
;;; `width' and `height' are not among them - they are a *component's* box, and
;;; `+ boot_menu' and `+ label' set their own.
(define theme-view-properties
  '("title-text" "title-font" "title-color"
    "message-font" "message-color" "message-bg-color"
    "desktop-image" "desktop-image-scale-method"
    "desktop-image-h-align" "desktop-image-v-align" "desktop-color"
    "terminal-box" "terminal-border" "terminal-font"
    "terminal-left" "terminal-top" "terminal-width" "terminal-height"))

(define (theme-top-level-properties theme)
  "Return the property assignments outside a component, as pairs.

A theme file is one sequence read twice over: `name: value' lines go through the
view's property table, and a `+ component { ... }' block goes through that
component's own.  A property may follow a block, so it is the *depth* that says
which parser reads a line and not its position in the file - `terminal-left' is
the view's even when four components were defined above it."
  (let loop ((lines (string-split theme #\newline)) (depth 0) (found '()))
    (if (null? lines)
      (reverse found)
      (let ((line (string-trim-both (car lines))))
        (cond
          [(or (string-null? line) (string-prefix? "#" line))
           (loop (cdr lines) depth found)]
          [(string-prefix? "+" line) (loop (cdr lines) (+ depth 1) found)]
          [(string-prefix? "}" line)
           (loop (cdr lines) (max 0 (- depth 1)) found)]
          [(> depth 0) (loop (cdr lines) depth found)]
          [else
            (let ((at (string-index line #\:)))
              (loop (cdr lines) depth
                    (if at
                      (cons (cons (string-trim-both (substring line 0 at))
                                  (string-trim-both (substring line (+ at 1))))
                            found)
                      found)))])))))

(define (theme-faults theme)
  "Return what GRUB would refuse in @var{theme}, as @code{(NAME . WHY)} pairs.

What it refuses is not a menu that looks wrong: GRUB stops on that line before it
draws anything, prints the error on the screen and waits for a keypress - which
is a machine that boots only after somebody presses one, with no menu offered.
The two rules are the parser's own: a top-level property is one of the view's,
and every top-level value is quoted."
  (filter-map
   (lambda (property)
     (let ((name (car property))
           (value (cdr property)))
       (cond
         [(not (member name theme-view-properties))
          (cons name "GRUB has no such property above a component")]
         [(not (and (string-prefix? "\"" value) (string-suffix? "\"" value)))
          (cons name "a top-level value must be quoted")]
         [else #f])))
   (theme-top-level-properties theme)))

(define (theme-format-cases)
  "Return the cases for what GRUB's parser accepts in the theme.

The theme is read before the menu can be drawn, so an error in it is a boot that
waits on the error screen.  This is the one thing in the menu no other case could
catch: the properties look right and read right, and GRUB stops at the first one
it does not know."
  (list (assert-equal #:expect '()
          #:got (theme-faults (grub-theme))
          #:name "Every line above the components is a property GRUB knows, quoted")))

(define (defaults-cases)
  "Return the cases for /etc/default/grub.

This is the file a machine's boot arguments live in, and the one grub-mkconfig
reads before it writes a single entry."
  (let ((defaults (grub-defaults #:cmdline "rd.luks.uuid=aaaa root=UUID=bbbb rw")))
    (list (assert-true (contains? defaults
                                  (string-append "GRUB_CMDLINE_LINUX_DEFAULT="
                                                 "\"rd.luks.uuid=aaaa root=UUID=bbbb rw\""))
            #:name "The command line the install worked out is the one it boots")
          (assert-true (contains? defaults "GRUB_TIMEOUT=5")
            #:name "Five seconds: enough to read the menu, short enough to boot")
          (assert-true (contains? defaults "GRUB_TIMEOUT_STYLE=menu")
            #:name "The menu is always shown, not hidden behind a keypress")
          (assert-true (contains? defaults "GRUB_DISABLE_SUBMENU=y")
            #:name "And it is flat: no second question between a person and the kernel")
          (assert-true (contains? defaults (format #f "GRUB_THEME=\"~a\""
                                                   (grub-theme-path)))
            #:name "The theme is named by the path it is installed at")
          (assert-true (contains? defaults "GRUB_COLOR_NORMAL=\"light-green/black\"")
            #:name "The text menu GRUB falls back to is the same palette")
          (assert-true (contains? defaults "GRUB_DISABLE_OS_PROBER=true")
            #:name "Nothing else on the disk is offered: this is not a dual-boot installer")
          (assert-true (contains? defaults "GRUB_DISABLE_RECOVERY=true")
            #:name "And GRUB's own recovery entry is off: `single' means nothing to runit"))))

(define (entry-cases)
  "Return the cases for 40_custom, the entries grub-mkconfig does not generate.

The script is shell whose *output* is GRUB script, so it is checked twice: that
the shell parses it, and that the entries it promises are the entries it writes."
  (let ((entries (grub-entries)))
    (list (assert-true (shell-parses? entries)
            #:name "The script grub-mkconfig runs parses as the shell that runs it")
          (assert-true (contains? entries "set -eu")
            #:name "And refuses to half-print a menu: a failure is not an empty one")
          (assert-true (contains? entries "findmnt -no SOURCE /boot")
            #:name "Where /boot is is asked at grub-mkconfig time, not guessed")
          (assert-true (contains? entries "search --no-floppy --fs-uuid")
            #:name "GRUB's root may be the ESP, so every entry searches for the kernel's")
          (assert-true (contains? entries "(verbose)")
            #:name "A verbose boot is one entry away")
          (assert-true (contains? entries "loglevel=7")
            #:name "Which is what the kernel's messages look like on the console")
          (assert-true (contains? entries "(with the splash)")
            #:name "And so is the splash the installer turns off by default")
          (assert-true (contains? entries "quiet splash")
            #:name "Which adds exactly the two words plymouth reads")
          (assert-true (contains? entries "s/[[:space:]]*plymouth\\.enable=0//g")
            #:name "Both take the daemon's switch off the line they inherit")
          (assert-true (contains? entries "(rescue shell)")
            #:name "A shell is the third")
          (assert-true (contains? entries "init=/bin/sh")
            #:name "Which asks the kernel for one instead of an init system")
          (assert-true (contains? entries "fwsetup")
            #:name
            (string-append "The firmware's own settings are a menu entry, guarded by "
                           "whether there is firmware to ask"))
          (assert-true (contains? entries "reboot")
            #:name "So is a restart")
          (assert-true (contains? entries "halt")
            #:name "And a power off")
          (assert-true (contains? entries "--hotkey m")
            #:name "The screen that says what this is has a key")
          (assert-true (contains? entries "01001 1101 0110 1011")
            #:name "It is the rain, in the same ink as the theme")
          (assert-true (contains? entries "e   edit this entry")
            #:name "And it says what the keys do, which is what a boot menu never does")
          (assert-true (contains? entries "heks-help")
            #:name "It points at the quickstart, which is on the machine offline")
          (assert-true (not (contains? entries "GRUB_CMDLINE_LINUX_DEFAULT=\"\""))
            #:name "The command line is read from the file, never copied into the script"))))

(define (spec)
  (veritas-run (suite "The boot menu"
                 (test "The Theme Is The Palette, And The Keys Under It"
                   (theme-cases))
                 (test "GRUB Reads The Theme It Is Given"
                   (theme-format-cases))
                 (test "The Defaults Are The Timeout And The Command Line"
                   (defaults-cases))
                 (test "The Entries A Person Reaches For Are Generated"
                   (entry-cases)))))
