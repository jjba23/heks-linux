;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The screens: one question, drawn by @command{dialog} or typed on a console.
;;
;; Every surface in this tree that asks a person something - the installer, the
;; medium's own window - used to spell @command{dialog}'s command line itself, and
;; each of them did it in shell: `ui_menu "$title" "$prompt" tag label ...` in one
;; place, a literal `dialog --menu' in another.  A label is a sentence, so the list
;; had to reach @command{dialog} as separate words or the shell split it at every
;; space; the exit status had to be read as "Escape was pressed"; and a medium
;; without @command{dialog} needed a second copy of every screen that read lines
;; from the terminal instead.
;;
;; This module is that, once.  A screen is a procedure that takes its rows as data
;; - @code{(\"install\" . \"Erase a disk\")} - and answers the tag that was chosen,
;; or @code{#f} when the person left.  Whether it draws a box or asks on the
;; console is a property of the handle, so a caller writes one screen and the
;; medium picks how to draw it.
;;
;; Three details are the same here as they were in the shell:
;;
;; - The height of a list is computed from the rows, not passed by the caller.
;;   Left to itself @command{dialog} gives a two-disk machine one visible row and
;;   a scroll bar, and a person picking a disk should not have to scroll through
;;   two of them.
;; - A plain console writes the question to the standard error and leaves only the
;;   answer on the standard output.  A screen is read inside an expression that
;;   wants the answer, and a menu printed there would be the answer.
;; - The theme is the child's environment, not the process's: it is set for
;;   exactly as long as the box is drawn.

;;; Code:

(define-module (heks-linux dialog)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (heks-linux command)
  #:export (<dialog>
            make-dialog
            dialog?
            dialog-backtitle
            set-dialog-backtitle!
            dialog-hline
            set-dialog-hline!
            dialog-theme
            set-dialog-theme!
            dialog-plain?
            set-dialog-plain!
            dialog-program
            dialog-msg
            dialog-info
            dialog-yes?
            dialog-menu
            dialog-checklist
            dialog-input
            dialog-secret
            dialog-tail-argv
            dialog-tail
            dialog-untail))

;; The handle.  It is mutable because a wizard changes its own screens as it goes:
;; the language answer re-renders the shelf at the top of every box, and the
;; accessibility answer turns the boxes off for the rest of the run.
(define-record-type <dialog>
  (%make-dialog backtitle hline theme plain? program)
  dialog?
  (backtitle dialog-backtitle set-dialog-backtitle!)
  (hline dialog-hline set-dialog-hline!)
  (theme dialog-theme set-dialog-theme!)
  (plain? dialog-plain? set-dialog-plain!)
  (program dialog-program))

(define* (make-dialog #:key (backtitle "Heks GNU/Linux")
                      (hline "Tab = move   Enter = take it   Esc = leave")
                      (theme #f)
                      (plain? 'auto)
                      (program "dialog"))
  "Return a screen handle that draws with @var{program} or on a plain console.

@var{backtitle} is the shelf every box carries and @var{hline} the line at its
foot that says what the keys do.  @var{theme} is the file @env{DIALOGRC} points at,
or @code{#f} for @command{dialog}'s own colours.  @var{plain?} is @code{#t} to ask
on the console, @code{#f} to draw a box, and @code{auto} - the default - to use
@command{dialog} when it is on @env{PATH} and the console when it is not.

@example
(make-dialog #:theme \"/usr/local/share/heks-linux/dialog.rc\")
@end example"
  (%make-dialog backtitle hline theme
                (if (eq? plain? 'auto)
                  (not (command-on-path? program))
                  plain?)
                program))

;; ===========================================
;; Drawing one
;; ===========================================

(define (dialog-command dialog options)
  "Return @var{options} as the argument vector that runs the handle's program.

The theme reaches the child through @command{env} rather than through this
process's own environment: a wizard running beside anything else is not a
process to rewrite globally, and a setting that lasts as long as one child is
what was meant.  Every child that draws takes that road - the box in a pipe and
the log window forked beside it - or one of them draws in @command{dialog}'s own
cyan on blue.

@example
(dialog-command dialog '(\"--msgbox\" \"hi\" \"0\" \"0\"))
@end example"
  (let ((argv (cons (dialog-program dialog) options))
        (theme (dialog-theme dialog)))
    (if theme
      (cons "env" (cons (format #f "DIALOGRC=~a" theme) argv))
      argv)))

(define (draw dialog options)
  "Draw one box with @var{options} and answer @code{(@var{status} . @var{output})}.

@var{options} is everything @command{dialog} reads after the widget's name - the
title, the prompt, the sizes and the rows - and the shelf at the top is added here
so no screen can forget it.

@option{--stdout} is what puts the box on the standard error and the answer on the
standard output, which is where the capture reads it: without it @command{dialog}
draws the box into the captured pipe and the screen keeps the box before it, so a
question that prints no answer of its own - yes/no, a message, an infobox - is
asked blind and only the exit status is left.

A screen that could not start is a screen that was left, which is why a status
other than zero is never an error here.
  "
  (let* ((argv (dialog-command
                dialog
                (append (list "--stdout"
                              "--backtitle" (dialog-backtitle dialog))
                        options)))
         (result (command-capture argv #:stderr #f)))
    ;; The box ends its answer with a newline, which is a line break of the
    ;; terminal and not part of the answer: a tag with a newline on it matches
    ;; no row a caller offers.
    (cons (car result) (string-trim-right (cdr result) #\newline))))

(define (took-it? status)
  "Return @code{#t} when @var{status} is @command{dialog}'s \"the button was taken\".

@command{dialog} answers 0 for the button, 1 for Cancel and 255 for Escape, and
every one of those but the first means the screen was left.
  "
  (= status 0))

(define (sized options)
  "Return @var{options} with the two zeros @command{dialog} reads as \"size it to the text\".

A message box and an input box are as large as their words, so their height and
width are always zero here; keeping them in this helper is what stops a screen
from having to remember that the zeros come after the prompt.
  "
  (append options (list "0" "0")))

(define (dialog-G msg)
  "Translate @var{msg} with the process's catalogue, or answer it unchanged.

The fixed words of a plain screen are this module's, not the caller's: the
installer binds the catalogue before it draws, and a program that does not bind
one reads the English msgid."
  (catch #t
         (lambda () (gettext msg))
         (lambda (key . args) msg)))

(define (read-answer prompt port)
  "Write @var{prompt} to the standard error and read one line from @var{port}.

@code{#f} is the end of the input, which is a person who left the screen.  The
carriage return a raw terminal sends is dropped with the newline.

@example
(read-answer \"choice: \" (current-input-port))
@end example"
  (format (current-error-port) "~a" prompt)
  (force-output (current-error-port))
  (let ((line (read-line port)))
    (and (not (eof-object? line)) (string-trim-right line #\return))))

;; ===========================================
;; The screens
;; ===========================================

(define (dialog-msg dialog title text)
  "Show @var{text} in a box titled @var{title} and wait for a key.

The box is as large as the text: the two zeros are what ask @command{dialog} for
that, and a width without a height sizes it to nothing.  A plain console prints
the text and waits for a line, so the person who was reading it decides when to
go on.

@example
(dialog-msg dialog \"The plan\" \"Install with this plan?\")
@end example"
  (if (dialog-plain? dialog)
    (begin
      (format (current-error-port) "~%~a~%~%" text)
      (format (current-error-port) "~a" (dialog-G "press enter to continue "))
      (read-line))
    (draw dialog (sized (list "--title" title
                              "--hline" (dialog-hline dialog)
                              "--msgbox" text))))
  (values))

(define (dialog-info dialog title text)
  "Show @var{text} in a box titled @var{title} and return at once.

The box says what is being waited for while the caller runs the command that
takes the time; it stays on the screen until the next box draws over it.  A
plain console prints the line, for the same reason.

@example
(dialog-info dialog \"The internet\" \"Bringing eth0 up.\")
@end example"
  (if (dialog-plain? dialog)
    (format (current-error-port) "~%~a~%" text)
    (draw dialog (sized (list "--title" title
                              "--infobox" text)))))

(define* (dialog-yes? dialog title text #:key (yes "Yes") (no "No"))
  "Ask @var{text} in a box titled @var{title} and answer whether it was taken.

The exit status is the answer, and the number @command{dialog} exits with is not
one: zero is yes and everything else - Cancel, Escape - is no.  A plain console
reads a line and takes @code{y} or @code{Y} as yes; an empty line is no, as the
prompt says, so a machine that asks a yes/no question without somebody at the
keyboard answers the careful way.

@example
(dialog-yes? dialog \"Power off\" \"Power the machine off now?\")
@end example"
  (if (dialog-plain? dialog)
    (let ((answer (read-answer (format #f "~a [y/N] " text)
                               (current-input-port))))
      (and answer
        (not (string-null? answer))
        (and (memv (string-ref answer 0) '(#\y #\Y)) #t)))
    (took-it? (car (draw dialog (sized (list "--title" title
                                             "--hline" (dialog-hline dialog)
                                             "--yes-label" yes
                                             "--no-label" no
                                             "--defaultno"
                                             "--yesno" text)))))))

(define* (dialog-menu dialog title prompt rows #:key default)
  "Ask which of @var{rows} is the answer, in a box titled @var{title}.

@var{rows} is a list of @code{(@var{tag} . @var{label})} pairs and the answer is
the tag of the one that was taken, or @code{#f} when the screen was left.
@var{default} is offered first, so a question asked a second time starts where the
first answer was.

The list is as tall as @var{rows}: @command{dialog} left to itself draws two rows
and a scroll bar, and the disks a machine has are worth seeing all at once.

@example
(dialog-menu dialog \"The layout\" \"What should it look like?\"
             '((\"luks-btrfs\" . \"One disk, encrypted\")
               (\"existing\" . \"Partitions I made\")))
@end example"
  (let ((ordered (if default
                   (append (filter (lambda (row) (equal? (car row) default)) rows)
                           (remove (lambda (row) (equal? (car row) default)) rows))
                   rows)))
    (if (dialog-plain? dialog)
      (begin
        (format (current-error-port) "~%~a~%~a~%~%" title prompt)
        (for-each (lambda (row)
                    (format (current-error-port) "  ~a) ~a~%" (car row) (cdr row)))
                  ordered)
        (let ((answer (read-answer (dialog-G "choice: ")
                                   (current-input-port))))
          (and answer (not (string-null? answer)) answer)))
      (let ((result (draw dialog
                          (append (list "--title" title
                                        "--hline" (dialog-hline dialog)
                                        "--menu" prompt "0" "0"
                                        (number->string (length ordered)))
                                  (append-map (lambda (row)
                                                (list (car row) (cdr row)))
                                              ordered)))))
        (if (took-it? (car result)) (cdr result) #f)))))

(define (dialog-checklist dialog title prompt rows)
  "Ask which of @var{rows} to keep, in a box titled @var{title}.

A row is @code{(@var{tag} @var{label} @var{on?})} and the answer is the list of
tags left on - possibly empty, which is a person saying \"none of this\" rather
than leaving the screen.  @code{#f} is the screen that was left.  The state is
@code{#t} or @code{#f}, or the word @command{dialog} itself takes, @code{on} or
@code{off}.

The box and its list are sized to the prompt and the rows, the way
@code{dialog-menu}'s are: both zeros, or @command{dialog} sizes the box to a
fixed width without the rows and leaves a two-row screen with one row and a
scroll bar.

@example
(dialog-checklist dialog \"Extras\" \"What else?\"
                  '((\"apps\" \"The browser\" #t)))
@end example"
  (define (on? row)
    (and (>= (length row) 3)
      (let ((state (third row)))
        (if (string? state) (string=? state "on") (and state #t)))))
  (if (dialog-plain? dialog)
    (begin
      (format (current-error-port) "~%~a~%~a~%~%" title prompt)
      (for-each (lambda (row)
                  (format (current-error-port) "  ~a) [~a] ~a~%"
                          (first row) (if (on? row) "on" "off") (second row)))
                rows)
      (let* ((defaults (map first (filter on? rows)))
             (answer (read-answer
                      (dialog-G
                       "keep which? (tags separated by spaces, empty for the defaults) ")
                      (current-input-port))))
        (and answer
          (if (string-null? (string-trim answer))
            defaults
            (filter (lambda (word)
                      (any (lambda (row) (string=? word (first row))) rows))
                    (string-split (string-trim answer) #\space))))))
    (let ((result (draw dialog
                        (append (list "--title" title
                                      "--hline" (dialog-hline dialog)
                                      "--checklist" prompt "0" "0"
                                      (number->string (length rows)))
                                (append-map (lambda (row)
                                              (list (first row) (second row)
                                                    (if (on? row) "on" "off")))
                                            rows)))))
      (if (took-it? (car result))
        (if (string-null? (string-trim (cdr result)))
          '()
          (string-split (string-trim (cdr result)) #\space))
        #f))))

(define* (dialog-input dialog title prompt #:key (default ""))
  "Ask for a line of text in a box titled @var{title}, starting at @var{default}.

An empty line is the default on a plain console, and the screen says so, because a
console has no button to read that from.  @code{#f} is the screen that was left.

@example
(dialog-input dialog \"Hostname\" \"The name this machine answers to\"
              #:default \"box\")
@end example"
  (if (dialog-plain? dialog)
    (begin
      (format (current-error-port) "~%~a~%~a~%~%" title prompt)
      (unless (string-null? default)
        (format (current-error-port) "(empty line keeps it: ~a)~%" default))
      (let ((answer (read-answer (dialog-G "> ") (current-input-port))))
        (and answer
          (if (string-null? answer) default answer))))
    (let ((result (draw dialog
                        (list "--title" title
                              "--hline" (dialog-hline dialog)
                              "--inputbox" prompt "0" "0" default))))
      (if (took-it? (car result)) (cdr result) #f))))

(define (echo-off)
  "Stop the terminal from echoing, for as long as a secret is being typed."
  (command-capture '("stty" "-echo")))

(define (echo-on)
  "Let the terminal echo again."
  (command-capture '("stty" "echo")))

(define (dialog-secret dialog title prompt)
  "Ask for text that is not echoed, in a box titled @var{title}.

A plain console turns the echo off for the answer and back on afterwards, in a
@code{dynamic-wind} so an interrupt puts the terminal back too: a password typed
on a console that echoes it is a password on the screen the person next to them is
looking at.

@example
(dialog-secret dialog \"Encryption\" \"Passphrase for the disk.\")
@end example"
  (if (dialog-plain? dialog)
    (dynamic-wind
      echo-off
      (lambda ()
        (read-answer (format #f "~a " prompt) (current-input-port)))
      (lambda ()
        (echo-on)
        (format (current-error-port) "~%")))
    (let ((result (draw dialog
                        (list "--insecure"
                              "--title" title
                              "--hline" (dialog-hline dialog)
                              "--passwordbox" prompt "0" "0"))))
      (if (took-it? (car result)) (cdr result) #f))))

;; ===========================================
;; The window that follows the record
;; ===========================================

(define* (dialog-tail-argv dialog title file #:key (begin-row 3) (begin-column 1))
  "Return the argument vector @code{dialog-tail} runs for @var{file}.

The box is maximised and drawn with the handle's palette: a box sized to the
file is a one-line stripe when the record starts empty, which is exactly when
the install opens its window, and a box without the palette is the whole screen
in @command{dialog}'s own cyan on blue.

@example
(dialog-tail-argv dialog \"Installing\" \"/var/log/heks-install.log\")
@end example"
  (dialog-command dialog
                  (list "--begin" (number->string begin-row)
                        (number->string begin-column)
                        "--title" title
                        "--tailboxbg" file "-1" "-1")))

(define* (dialog-tail dialog title file #:key (begin-row 3) (begin-column 1))
  "Draw @var{file} in a box that follows it, and answer the child's pid.

The box runs beside the install and shows the record as the phases write it,
which is the difference between a wizard that looks stuck and one that says where
it is.  @code{#f} is a plain console, or a box that could not start: the record is
still written, and a person can read it with @command{less} afterwards.

The child is this process's own - @code{primitive-fork} and a box - rather than a
second @command{dialog} behind a pipe, because the caller has to be able to end it
and collect it, and only a pid it knows how to wait for can be ended.

@example
(dialog-tail dialog \"Installing\" \"/var/log/heks-install.log\")
@end example"
  (if (dialog-plain? dialog)
    #f
    (begin
      (force-output)
      (let ((pid (primitive-fork)))
        (if (zero? pid)
          (let ((argv (dialog-tail-argv dialog title file
                                        #:begin-row begin-row
                                        #:begin-column begin-column)))
            (catch #t
                   (lambda () (apply execlp (car argv) argv))
                   (lambda (key . args) (primitive-exit 1)))
            (primitive-exit 1))
          pid)))))

(define (dialog-untail pid)
  "End the box @code{dialog-tail} started as @var{pid}, and collect it.

A pid that is already gone is not an error: the box ends when the file it follows
is taken away, and a caller that stopped the window and a window that stopped
itself are the same thing to the record.

@example
(dialog-untail pid)
@end example"
  (when pid
    (catch #t (lambda () (kill pid SIGTERM)) (lambda (key . args) #f))
    (catch #t
           (lambda () (waitpid pid WNOHANG))
           (lambda (key . args) #f))))

;;; dialog.scm ends here
