;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The bar's keyboard-layout pair: the two letters it shows and the menu behind
;; them.
;;
;; A menu bar names a layout in two letters - "US", "NL" - and Waybar's own
;; language module only knows the name the compositor reports ("English (US)"),
;; which is a sentence where a bar has room for a word.  So the label is a program
;; of this tree's: it reads @command{niri msg keyboard-layouts}, finds the layout
;; in use, and prints the code the desktop was configured with for that position.
;;
;; The menu is the harder half, and it is why this module exists.  Niri can only
;; step a layout at a time - @command{switch-layout next} or @code{prev} - so
;; picking the last layout of four has to walk *backwards*: three steps forward and
;; one step back read the same in a file and feel nothing alike on a keyboard.  That
;; arithmetic was two lines of shell (`delta=$(( ... ))`, `if [ "$delta" -gt $(( count
;; / 2 )) ]`) and no test could reach it; here it is @code{layout-steps}, which is a
;; pure function of three integers.
;;
;; Everything else is parsing: @command{niri msg keyboard-layouts} prints a header
;; and one row per layout, the one in use marked with a star.

;;; Code:

(define-module (heks-linux layout-menu)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (keyboard-layouts
            layout-row
            layout-current?
            layout-label
            layout-steps
            layout-menu-lines
            layout-menu-argv
            layout-chosen-name
            layout-row-index
            layout-switch-commands
            layout-notify-command
            layout-label-main
            layout-menu-main))

;; ===========================================
;; Reading what niri says
;; ===========================================

;; " * 1 Dutch" and "  0 English (US)" both become `(index . name)`: leading
;; spaces, any number of stars, spaces, the index, spaces, then the name.
(define layout-row-pattern
  (make-regexp "^[ \t]*\\**[ \t]*([0-9]+)[ \t]*(.*)$"))

(define layout-star-pattern
  (make-regexp "^[ \t]*\\*"))

(define (layout-row line)
  "Return @code{(@var{index} . @var{name})} for one line of niri's listing.

@code{#f} is a line that is not a row - the header @command{niri} prints above
them - which is what makes the parse tolerant of a listing with more or fewer
lines than this module expects.

@example
(layout-row \" * 1 Dutch\")
@result{} (1 . \"Dutch\")
@end example"
  (let ((match (regexp-exec layout-row-pattern line)))
    (and match
      (cons (string->number (match:substring match 1))
            (match:substring match 2)))))

(define (layout-current? line)
  "Return @code{#t} when @var{line} is the layout in use.

Niri marks it with a star in the column before the index.

@example
(layout-current? \" * 1 Dutch\")
@result{} #t
@end example"
  (not (eq? #f (regexp-exec layout-star-pattern line))))

(define (keyboard-layouts listing)
  "Return the index in use and every layout, parsed from @var{listing}.

@var{listing} is what @command{niri msg keyboard-layouts} printed.  The two values
are the current index - @code{#f} when no row is marked - and a list of
@code{(@var{index} . @var{name})} rows in the compositor's order.

@example
(call-with-values (lambda () (keyboard-layouts \"Keyboard layouts\\n * 1 Dutch\"))
                  list)
@result{} (1 ((1 . \"Dutch\")))
@end example"
  (let loop ((lines (string-split (or listing "") #\newline))
             (current #f)
             (rows '()))
    (if (null? lines)
      (values current (reverse rows))
      (let* ((line (car lines))
             (row (layout-row line)))
        (cond
          [(not row) (loop (cdr lines) current rows)]
          [(and (not current) (layout-current? line))
           (loop (cdr lines) (car row) (cons row rows))]
          [else (loop (cdr lines) current (cons row rows))])))))

;; ===========================================
;; The two letters
;; ===========================================

(define (layout-label codes listing)
  "Return the two letters the bar shows for the layout in use, or @code{#f}.

@var{codes} is the XKB codes this desktop was configured with, in the compositor's
order; @var{listing} is what niri printed.  A layout in use that the code list does
not know - somebody edited niri by hand - is named rather than numbered, because
the compositor's own name beats nothing at all.

@example
(layout-label '(\"us\" \"nl\")
              \"Keyboard layouts\\n  0 English (US)\\n * 1 Dutch\")
@result{} \"NL\"
@end example"
  (call-with-values
    (lambda () (keyboard-layouts listing))
    (lambda (current rows)
      (and current
        (let ((code (and (< current (length codes)) (list-ref codes current)))
              (row (assoc current rows)))
          (cond
            [(and code (not (string-null? code))) (string-upcase code)]
            [row (cdr row)]
            [else #f]))))))

;; ===========================================
;; The shorter way round
;; ===========================================

(define (layout-steps current target count)
  "Return how to get from @var{current} to @var{target}, as @code{(steps . direction)}.

The compositor steps one layout at a time, so the question is which way round is
shorter: forwards from the first layout to the last is three steps on a four-layout
machine and one step backwards, and picking the layout before the first one should
feel as short as picking the one after it.  A tie goes forwards, which is the way a
person who pressed a \"next\" key expects.

More than half is the turning point, and the comparison is integer division, which
is the shell's arithmetic and the only one a count of layouts needs.

@example
(layout-steps 0 3 4)
@result{} (1 . prev)
@end example"
  (if (or (zero? count) (= current target))
    (cons 0 'next)
    (let ((forward (modulo (- target current) count)))
      (if (> forward (quotient count 2))
        (cons (- count forward) 'prev)
        (cons forward 'next)))))

;; ===========================================
;; The menu
;; ===========================================

(define (layout-menu-lines rows current)
  "Return the rows @var{rows} as the menu shows them, @var{current} marked.

The mark is a check, and the rows that are not it carry two spaces in its place so
the names line up under each other.

@example
(layout-menu-lines '((0 . \"English (US)\") (1 . \"Dutch\")) 1)
@result{} (\"  English (US)\" \"✓ Dutch\")
@end example"
  (map (lambda (row)
         (if (= (car row) current)
           (format #f "✓ ~a" (cdr row))
           (format #f "  ~a" (cdr row))))
       rows))

(define* (layout-menu-argv lines #:key (offset 0))
  "Return the @command{rofi} argv for a menu of @var{lines} rows.

@var{lines} is the height the list is allowed to take - a desktop usually has two
layouts, and four rows of theme around one of them is a dialog with three empty
rows in it.  @var{offset} is how far down the screen the window is pinned, which is
the bar's height plus its gap; the module is told it rather than guessing, because
the bar's height is a setting of the machine that renders this.

The window's other decisions are here as they were: no entry line (a layout is
chosen, not typed), the input bar's close button only, and the sentence under the
list that says what the right mouse button does.

@example
(layout-menu-argv 2 #:offset 38)
@end example"
  (list "rofi" "-dmenu" "-i" "-no-custom"
        "-theme-str"
        (string-append "entry { enabled: false; } mode-switcher { enabled: false; }"
                       " inputbar { enabled: false; }")
        "-p" "Keyboard layout"
        "-mesg" "Right-clicking the bar's language item steps back one layout."
        "-theme-str"
        (format #f "window { width: 22%; location: north; yoffset: ~apx; }" offset)
        "-theme-str"
        (format #f "listview { lines: ~a; dynamic: false; }" lines)
        "-theme-str"
        "inputbar { children: [ button-light-close, prompt, entry ]; }"))

(define (layout-chosen-name choice)
  "Return the layout's name from the row @var{choice} that came back.

The menu's rows are prefixed - a check for the layout in use, two spaces for the
rest - and what is left when the prefix goes is the name, which is how the row is
found again after Rofi has handed back a string and not an index.

@example
(layout-chosen-name \"✓ Dutch\")
@result{} \"Dutch\"
@end example"
  (cond
    [(string-prefix? "✓ " choice) (substring choice (string-length "✓ "))]
    [(string-prefix? "  " choice) (substring choice 2)]
    [else choice]))

(define (layout-row-index rows name)
  "Return the index of the row called @var{name}, or @code{#f} when no row is.

@example
(layout-row-index '((0 . \"English (US)\") (1 . \"Dutch\")) \"Dutch\")
@result{} 1
@end example"
  (let ((row (find (lambda (row) (string=? name (cdr row))) rows)))
    (and row (car row))))

(define (layout-switch-commands steps direction)
  "Return the compositor commands that walk @var{steps} in @var{direction}.

One command per step, because that is all the compositor takes: the list is what
lets a case count them.

@example
(layout-switch-commands 2 'prev)
@result{} ((\"niri\" \"msg\" \"action\" \"switch-layout\" \"prev\") ...)
@end example"
  (let ((way (symbol->string direction)))
    (map (lambda (ignored)
           (list "niri" "msg" "action" "switch-layout" way))
         (iota steps))))

(define (layout-notify-command)
  "Return the command that makes the bar repaint its label.

The label is not a poll - it runs on the bar's signal - so the menu pokes it, and
a bar that is not running is not an error to report to somebody whose layout just
changed.

@example
(layout-notify-command)
@result{} (\"pkill\" \"-RTMIN+8\" \"waybar\")
@end example"
  (list "pkill" "-RTMIN+8" "waybar"))

;; ===========================================
;; The two programs
;; ===========================================

(define layout-message-port
  (make-parameter (current-output-port)))

(define* (layout-label-main args #:key codes)
  "Print the two letters of the layout in use, and exit.

@var{args} is @code{(command-line)} and is not read.  @var{codes} is the XKB codes
the desktop was configured with, in the compositor's order - the launcher carries
them, because the settings module that owns them needs libraries a machine's own
@command{guile} may not have.

A machine with no compositor to ask prints nothing and exits 0: a bar item with no
reading is a bar item that is empty, not a bar that fails to draw.

@example
(layout-label-main '(\"heks-language-label\") #:codes '(\"us\" \"nl\"))
@end example"
  (let ((label (layout-label (or codes '())
                             (command-output '("niri" "msg" "keyboard-layouts")))))
    (when label
      (format (layout-message-port) "~a" label))
    (exit 0)))

(define* (layout-menu-main args #:key (offset 0))
  "Ask which layout the person wants and switch the desktop to it, then exit.

@var{offset} is how far down the screen the menu is pinned, which the launcher
renders from the bar's height and gap.

The steps are the point: see @code{layout-steps}.  A menu that closed with nothing
chosen - Escape, or a click outside - switches nothing and is not an error.

@example
(layout-menu-main '(\"heks-language-menu\"))
@end example"
  (let ((listing (command-output '("niri" "msg" "keyboard-layouts"))))
    (call-with-values
      (lambda () (keyboard-layouts listing))
      (lambda (current rows)
        (if (or (not listing) (null? rows))
          (exit 0)
          ;; A listing with no star is a compositor answering something this module
          ;; does not understand; the menu still opens, from the first layout, which
          ;; is what it did when this was shell - and what a person sees is a menu
          ;; with the wrong check on it rather than no menu at all.
          (let* ((current (or current 0))
                 (count (length rows))
                 (height (min count 4))
                 (answer (command-capture
                          (layout-menu-argv height #:offset offset)
                          #:input (string-append
                                   (string-join (layout-menu-lines rows current) "\n")
                                   "\n")))
                 (choice (string-trim-right (cdr answer) #\newline)))
            (if (string-null? choice)
              (exit 0)
              (let ((target (layout-row-index rows (layout-chosen-name choice))))
                (if target
                  (let ((steps (layout-steps current target count)))
                    (for-each (lambda (command) (command-capture command))
                              (layout-switch-commands (car steps) (cdr steps)))
                    (command-capture (layout-notify-command))
                    (exit 0))
                  (exit 0))))))))))

;;; layout-menu.scm ends here
