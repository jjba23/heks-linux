;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-system-menu}: the menu under the bar's logo, and the program Rofi's
;; script mode calls to run one of its rows.
;;
;; It was a rendered Bash script of about 150 lines - rows and rules as
;; @code{printf} lines, actions as a @code{case}, and a @code{run} that detached
;; every action with @command{setsid} so nothing kept writing into the pipe Rofi
;; reads.  The rows existed in that text and nowhere a case could read them, so
;; the only test that could ask what the menu offers printed the script and parsed
;; the output back.
;;
;; A row is data now, of the same shape as the power menu's: @code{(@var{label}
;; @var{icon} @var{argv})}, where a rule between two groups of rows is a plain
;; string.  The ways out are @code{(power-menu-rows)} itself, not a copy of it -
;; so the menu under the logo and the power menu on a right click are one table
;; read twice, and a machine cannot be offered a Suspend row by one and not the
;; other.
;;
;; What the module cannot read is the four rows into the desktop: the About
;; window's file, the search launcher, the palette picker and the wallpaper
;; engine are settings of the module that renders the bar.  So they arrive as
;; @code{desktop} - rendered where they are defined, carried by the launcher - the
;; way the keyboard label is told which XKB codes it was configured with.

;;; Code:

(define-module (heks-linux system-menu)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (heks-linux power-menu)
  #:use-module (srfi srfi-1)
  #:export (system-menu-rule
            system-menu-rows
            system-menu-row
            system-menu-rule-line
            system-menu-lines
            system-menu-list
            system-menu-rofi-argv
            system-menu-detach-argv
            system-menu-run
            system-menu-main))

;; The rule Rofi draws between two groups of rows.  It is a row of its own, which
;; is why it is a string and not a (label icon argv) list: a rule that could be
;; picked and run is not a rule.  It is kept short on purpose - Rofi ellipsizes a
;; row wider than its window, and a rule that ends in three dots is a row that
;; looks like it was cut off.
(define system-menu-rule "────────────────")

;; The name of the Rofi mode the menu opens.  It has to be the same word in
;; `-modi' and in `-show', or Rofi opens the mode it is showing and asks this
;; program for rows it is not handed.
(define system-menu-mode "Heks")

;; ===========================================
;; The rows
;; ===========================================

(define (system-menu-rows desktop)
  "Return the menu's rows, in the order a person reads them.

@var{desktop} is the four rows into the desktop - what this machine is, and the
three ways to change it - each @code{(@var{label} @var{icon} @var{argv})}.  They
are rendered by the module that owns the settings they name, because a program
running from the payload cannot read a renderer's parameters.

The shape is the one a system menu has: what this machine is, a rule, the ways
into it, a rule, and then the ways out of the session.  The ways out are
@code{(power-menu-rows)} - Rofi's own power mode offers the same six commands from
the same table, so the two menus cannot drift apart.

@example
(system-menu-rows (list (list \"About This Heks\" \"help-about\" (list \"heks-about\"))
                        (list \"Wallpaper\" \"preferences-desktop-wallpaper\"
                              '(\"skyla\" \"pick\"))))
@end example"
  (append (list (first desktop)
                system-menu-rule)
          (drop desktop 1)
          (list system-menu-rule)
          (power-menu-rows)))

(define (system-menu-row rows label)
  "Return the row of @var{rows} labelled @var{label}, or @code{#f} when no row is.

A rule is not a row: it has no label a person can choose and no command to run,
which is what makes the dispatch answer @code{#f} for one.

@example
(system-menu-row (system-menu-rows desktop) \"Suspend\")
@end example"
  (find (lambda (row)
          (and (list? row) (string=? label (first row))))
        rows))

;; ===========================================
;; Rofi's encoding
;; ===========================================

(define (system-menu-rule-line rule)
  "Return @var{rule} as the line Rofi reads for a separator.

A selectable rule is a menu whose keyboard can land on a divider, and Rofi's list
view moves onto a row that only refuses to run it - so the pointer is kept from
moving the selection at all (@option{-no-hover-select}) and the rule is marked
@code{nonselectable} so a stray Return cannot run it either.  The two keys are
separated from the row and from each other by a NUL and by 0x1f, the same
encoding a row's icon uses.

@example
(system-menu-rule-line system-menu-rule)
@end example"
  (format #f "~a~cnonselectable~ctrue"
          rule
          (integer->char 0)
          (integer->char 31)))

(define (system-menu-lines rows)
  "Return @var{rows} as the lines Rofi reads, one per row and one per rule.

A row is @code{power-menu-row-line}'s - the label, a NUL and its icon - because
the power menu already spells that encoding and a second copy of it is a second
place to get the separator wrong.

@example
(system-menu-lines (system-menu-rows desktop))
@end example"
  (map (lambda (row)
         (if (string? row)
           (system-menu-rule-line row)
           (power-menu-row-line row)))
       rows))

;; ===========================================
;; The window
;; ===========================================

(define* (system-menu-rofi-argv self rows #:key (offset 0))
  "Return the @command{rofi} argv that opens the menu, on @var{rows}.

@var{self} is this program - the file Rofi is handed as its own script-mode
module, which is how one generated file is both the rows and the way to reach
them.  @var{offset} is how far down the screen the window is pinned: the bar's
height plus the gap a menu's shadow needs, which is the bar's arithmetic and not
this module's.

The window is pinned under the logo at the top left and is exactly as tall as its
rows - a menu that drops from a menu bar is read, not browsed, and the launcher's
40px rows would make a fourteen-row menu taller than most screens.  The pointer
does not move the selection: Rofi's own navigation never skips a
@code{nonselectable} row, so a rule would be highlighted under the cursor and
swallow the click, and a click still accepts the row it lands on.

@example
(system-menu-rofi-argv \"/home/me/.local/bin/heks-system-menu\" rows #:offset 36)
@end example"
  (list "rofi" "-replace" "-show" system-menu-mode
        "-modi" (format #f "~a:~a" system-menu-mode self)
        "-no-hover-select"
        "-theme-str"
        (format #f
                "window { location: north west; anchor: north west; \
xoffset: 12px; yoffset: ~apx; width: 26%; } \
entry { enabled: false; } mode-switcher { enabled: false; } \
inputbar { enabled: false; }"
                offset)
        "-theme-str"
        (format #f "listview { lines: ~a; dynamic: false; }" (length rows))
        "-theme-str" "element { padding: 4px 10px; }"
        "-theme-str" "element-icon { size: 22px; }"))

;; ===========================================
;; Rofi's second question
;; ===========================================

(define (system-menu-detach-argv argv)
  "Return the command that starts @var{argv} in a session of its own.

The detachment is not tidiness: Rofi reads this program's standard output as its
list of rows, so a program still writing into that pipe when the menu closes dies
of SIGPIPE instead of opening.  @command{setsid} takes it out of the menu's
session and the redirection takes it off the pipe, so what a row starts outlives
the menu and nothing it prints lands in it.

The shell line is one constant with @var{argv} after it as separate arguments -
the shape @code{command-capture} uses - so no word of a row is ever read by a
shell.

@example
(system-menu-detach-argv '(\"skyla\" \"pick\"))
@end example"
  (cons* "sh" "-c" "exec setsid \"$@\" >/dev/null 2>&1 &" "heks" argv))

(define (system-menu-run rows label)
  "Start the row of @var{rows} labelled @var{label}, detached, and return 0.

A label no row carries starts nothing: Rofi hands back whatever was selected, and
a rule - or a row this program never offered - is not a failure to report to
somebody whose menu already closed.

@example
(system-menu-run (system-menu-rows desktop) \"Search\")
@end example"
  (let ((row (system-menu-row rows (or label ""))))
    (if row
      (command-run (system-menu-detach-argv (third row)))
      0)))

(define system-menu-port
  (make-parameter (current-output-port)))

(define (system-menu-list rows)
  "Print @var{rows} as the lines Rofi reads, one per row and one per rule, and
return the number printed.

This is Rofi's first question.  It is not the same question as the bar's click:
the bar runs this program with no @env{ROFI_RETV} at all and expects a window,
while Rofi runs it as a mode with @env{ROFI_RETV} set to @code{0} and reads its
standard output as the list it shows.  Answering the second question by opening a
second Rofi is a window that opens onto another window and a menu with no rows in
it.

@example
(system-menu-list (system-menu-rows desktop))
@end example"
  (let ((port (system-menu-port)))
    (for-each (lambda (line) (format port "~a~%" line))
              (system-menu-lines rows))
    (length rows)))

(define* (system-menu-main args #:key (self "heks-system-menu") (offset 0) desktop)
  "Answer Rofi's three questions: open the menu, list the rows, or run a row.

@var{args} is @code{(command-line)}: Rofi passes the chosen row's label as the
first argument.

@env{ROFI_RETV} says which question it is:

- unset, or the empty string: the bar's click, so open Rofi with this program as
  the mode it shows;
- @code{0}: Rofi asking that mode for its rows, which are printed;
- @code{1}: a row was taken, and its label is the first argument.

@var{self} is this program's path, @var{offset} is where under the bar the window
is pinned and @var{desktop} is the four rows into the desktop - all three rendered
into the launcher by @code{(heks-linux waybar)}, because none of them is something
a program running from the payload can read for itself.

@example
(system-menu-main '(\"heks-system-menu\") #:desktop desktop)
@end example"
  (let ((retv (getenv "ROFI_RETV"))
        (label (and (pair? (cdr args)) (cadr args))))
    (cond
      [(or (not retv) (string-null? retv))
       ;; Rofi's own diagnostics are inherited rather than silenced: a menu that
       ;; cannot open its theme should say why on the bar's log, which is where
       ;; the old script's `exec' left them.
       (command-capture (system-menu-rofi-argv
                         self
                         (system-menu-rows desktop)
                         #:offset offset)
                        #:stderr #f)
       (exit 0)]
      [(string=? retv "0")
       (system-menu-list (system-menu-rows desktop))
       (exit 0)]
      [(string=? retv "1")
       (system-menu-run (system-menu-rows desktop) label)
       (exit 0)]
      [else (exit 0)])))

;;; system-menu.scm ends here
