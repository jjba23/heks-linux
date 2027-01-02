;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; A command is an argument list, not a line of shell.
;;
;; This tree spent its first years rendering shell: the installer, the session
;; wrapper, the bar's modules and a dozen others were strings a shell read, and a
;; string is where quoting bugs live.  A name with a space in it becomes two
;; arguments, a directory with a quote in its name closes the quote, and nothing
;; in the tree can type-check any of it.  So the commands this project runs are
;; named as argv - @code{(\"parted\" \"-s\" \"/dev/vda\" \"mklabel\" \"gpt\")} - and
;; @code{system*} is handed the list, which never involves a shell.
;;
;; The module is deliberately small and dependency-free - @code{(ice-9)} and
;; @code{(srfi)} only - because one of its callers is the installer, which runs on
;; a live medium where this project's libraries may not be installed.  A module
;; that needed @code{(heks-linux prelude)} would drag @code{(scriba scriba)} onto
;; every medium that carries this tree.
;;
;; What the module does not do is build a shell command out of data.  The one
;; string it produces is @code{command-line-text}, which is for the record: it quotes
;; the words so a person reading the log sees the command that ran, and nothing
;; ever hands that string back to a shell.

;;; Code:

(define-module (heks-linux command)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (command-on-path?
            command-word
            command-line-text
            command-run
            command-run-in
            command-run-to-file
            command-capture
            command-spawn-argv
            command-output
            command-lines))

;; ===========================================
;; Finding a program
;; ===========================================

(define (command-on-path? program)
  "Return @code{#t} when @var{program} is an executable on @env{PATH}.

The question is asked by the wizard before it draws with @command{dialog} and by
every renderer that has an optional helper, so it answers about the environment
the program will run in rather than about a directory a build machine happened to
have.

@example
(command-on-path? \"dialog\")
@end example"
  (let ((path (getenv "PATH")))
    (and path
      (any (lambda (directory)
             (let ((candidate (format #f "~a/~a" directory program)))
               (and (file-exists? candidate) (access? candidate X_OK))))
           (string-split path #\:)))))

;; ===========================================
;; Saying what ran
;; ===========================================

(define (command-word word)
  "Return @var{word} as one POSIX shell word, for a reader rather than a shell.

A word made only of the characters a shell leaves alone is returned as it is, so
the record reads @code{mkfs.btrfs -L heks /dev/vda3}; anything else is
single-quoted, which is how a person would have had to type it.

@example
(command-word \"a b\")
@result{} \"'a b'\"
@end example"
  (if (string-null? word)
    "''"
    (if (string-every (lambda (character)
                        (or (char-alphabetic? character)
                          (char-numeric? character)
                          (memv character (string->list "-_./:=+,@%^"))))
                      word)
      word
      (string-append "'" (string-replace-substring word "'" "'\\''") "'"))))

(define (command-line-text argv)
  "Return @var{argv} as one line a person can read, and copy into a shell.

It is the record's rendering of a command, never something to execute: the words
are quoted for the eye, and a caller that wants to run them hands @var{argv} to
@code{command-run}.

@example
(command-line-text '(\"mount\" \"/dev/vda2\" \"/mnt/boot\"))
@result{} \"mount /dev/vda2 /mnt/boot\"
@end example"
  (string-join (map command-word argv) " "))

;; ===========================================
;; Running one
;; ===========================================

;; system* answers the wait status the kernel reported, not the exit code a shell
;; calls $? - 768 is a program that exited 3 - and a program killed by a signal is
;; not a number at all.  Both become the exit status here, because every caller in
;; this tree asks one question: did it work?
(define* (command-run argv #:key input)
  "Run @var{argv} and return its exit status as an integer.

Output is not captured: a command that prints prints on the terminal, which is
what the record and the log window are for.  A program killed by a signal answers
1 - it did not work, and that is the question the callers ask.

@var{input} is a string the program reads on its standard input, and it is
exactly that much: what a program takes a secret on, because a secret is neither
on a command line where @command{ps} reads it nor in a file where the next person
at the machine does.  It goes in through a redirection of a fixed shell line, as
@code{command-capture}'s input does, so no word of it is ever read as shell.

@example
(command-run '(\"true\"))
@result{} 0

(command-run '(\"sh\" \"-c\" \"read x; test \\\"$x\\\" = hi\") #:input \"hi\\n\")
@result{} 0
@end example"
  (force-output)
  (if input
    (call-with-input-file-contents
     input
     (lambda (path)
       (or (status:exit-val
            (apply system* "sh" "-c"
                   "f=$1; shift; exec \"$@\" < \"$f\""
                   "heks"
                   path
                   argv))
         1)))
    (or (status:exit-val (apply system* (car argv) (cdr argv))) 1)))

(define (command-run-in directory argv)
  "Run @var{argv} with @var{directory} as its working directory, and answer the
status @code{command-run} would.

A build step is the caller: @command{configure} writes its @file{Makefile} where
it is run, so where it is run is part of the recipe.  The change is a temporary
effect - it is undone when the command returns or throws - which is what keeps
the step after the build from running in the build tree as well.

A @var{directory} that is not there answers 1 rather than throwing: the caller
asks one question of a command, and a missing tree is that command not working.

@example
(command-run-in \"build\" '(\"./configure\" \"--prefix=/usr/local\"))
@end example"
  (if (and (file-exists? directory)
        (eq? 'directory (stat:type (stat directory))))
    (let ((previous (getcwd)))
      (dynamic-wind
        (lambda () (chdir directory))
        (lambda () (command-run argv))
        (lambda () (chdir previous))))
    1))

(define (capture-through script argv)
  "Run @var{argv} behind the fixed @var{script} and answer @code{(status . output)}.

@var{script} is one of two constants, and @var{argv} is handed to it as separate
arguments - @code{exec \"$@@\"} and nothing else - so the shell never reads a word
that came from data.  That is the same shape @code{(veritas support)} runs a
script in: a fixed line, and the argument list after it.
  "
  (force-output)
  (let ((port (apply open-pipe* OPEN_READ
                     (append (list "sh" "-c" script "heks") argv))))
    (let ((output (get-string-all port)))
      (cons (or (status:exit-val (close-pipe port)) 1) output))))

;; A counter rather than a random number: the suites run their cases in fibers
;; within one process, and two cases that drew the same random number would write
;; into one file.
(define temporary-input-counter 0)

(define (temporary-input-path)
  "Return a path in the temporary directory that no other call is using.

The name carries the process id and a counter, so two programs of this tree - and
two cases of one program - cannot write into one file.
  "
  (set! temporary-input-counter (+ temporary-input-counter 1))
  (format #f "~a/heks-input-~a-~a"
          (or (getenv "TMPDIR") "/tmp")
          (getpid)
          temporary-input-counter))

(define (call-with-input-file-contents contents thunk)
  "Call @var{thunk} with a temporary file holding @var{contents}, then remove it.

The file is removed on the way out even if @var{thunk} threw: a wizard that fails
in the middle of a question must not leave the last thing a person typed lying in
@file{/tmp}.
  "
  (let ((path (temporary-input-path)))
    (dynamic-wind
      (lambda ()
        (call-with-output-file path
                               (lambda (port)
                                 (set-port-encoding! port "UTF-8")
                                 (display contents port))))
      (lambda () (thunk path))
      (lambda ()
        (catch #t
               (lambda () (delete-file path))
               (lambda (key . args) #f))))))

(define (stderr-redirection stderr)
  "Return the shell words that send a child's standard error to @var{stderr}.

@code{#f} inherits it, and a path is one word quoted for the shell.  The default
is @file{/dev/null}, which is the same redirection and skips the quoting."
  (cond
    [(not stderr) ""]
    [(string=? stderr "/dev/null") " 2>/dev/null"]
    [else (format #f " 2>~a" (command-word stderr))]))

(define* (command-capture argv #:key (stderr "/dev/null") input input-file)
  "Run @var{argv} with its standard output captured.

Returns @code{(@var{status} . @var{output})}, where @var{output} is everything the
program wrote to its standard output.  Its standard error goes to @var{stderr}, by
default @file{/dev/null}, or is inherited when @var{stderr} is @code{#f}: a probe
that fails - @command{lsblk} on a disk somebody unplugged, @command{findmnt} on a
filesystem that is not there - must not print into the middle of a screen the
wizard is drawing.

@var{input} is a string the program reads on its standard input, and it is exactly
that much: the program sees the end of it and does not wait for a keyboard.  That
is what a program that takes its list from stdin needs - Rofi's @option{-dmenu}
among them - and it is why the input cannot simply be inherited: a menu reading a
terminal would wait for a person nobody asked.  @var{input-file} is the same
question asked of a path: a picture copied to the clipboard is megabytes the
caller has no reason to hold, so the file is handed over rather than read.

@example
(command-capture '(\"printf\" \"hi\"))
@result{} (0 . \"hi\")

(command-capture '(\"sh\" \"-c\" \"read x; echo \\\"$x\\\"\") #:input \"hello\\n\")
@result{} (0 . \"hello\\n\")
@end example"
  ;; The redirection is a constant `sh -c' line with the command after it as
  ;; arguments, which is how a captured stream can be redirected at all -
  ;; `open-pipe*' reads one stream - without ever putting data in a shell word.
  ;; The input takes the same road: it is a file whose path is one more argument,
  ;; so the shell reads a `<', a variable and never the input itself.
  (cond
    [input-file
      (capture-through (format #f "f=$1; shift; exec \"$@\" < \"$f\"~a"
                               (stderr-redirection stderr))
                       (cons input-file argv))]
    [input
      (call-with-input-file-contents
       input
       (lambda (path)
         (capture-through (format #f "f=$1; shift; exec \"$@\" < \"$f\"~a"
                                  (stderr-redirection stderr))
                          (cons path argv))))]
    [else
      (capture-through (format #f "exec \"$@\"~a"
                               (stderr-redirection stderr))
                       argv)]))

(define* (command-spawn-argv argv #:key (log "/dev/null"))
  "Return the command that starts @var{argv} in a session of its own, and returns.

It is for a program a menu or a hook starts and does not wait for: @command{setsid}
takes it out of the caller's session, and @var{log} takes its output off the pipe
the caller may be writing to.  A menu is the case that needs both - Rofi reads the
menu's standard output as its list of rows, so a program still writing into that
pipe when the menu closes dies of SIGPIPE - and a media hook is the case that wants
the output kept.

The shell line is one constant with @var{argv} after it as separate arguments, and
@var{log} is quoted for the shell rather than pasted into it, so no word of a
command is ever read as shell.

@example
(command-spawn-argv '(\"mpv\" \"--no-video\" \"https://example/radio.opus\")
                    #:log \"/tmp/heks-mpv.log\")
@end example"
  (cons* "sh" "-c"
         (format #f "exec setsid \"$@\" >~a 2>&1 &" (command-word log))
         "heks"
         argv))

(define (command-output argv)
  "Return what @var{argv} wrote to its standard output, or @code{#f} if it failed.

The answer is trimmed of the newline a line-oriented program ends with, so a
caller can compare it and write it into a file without a stray blank line.  A
program that exits non-zero is not an answer - a probe that could not read the
disk is not a disk without a model - which is why a failure is @code{#f} rather
than an empty string.

@example
(command-output '(\"printf\" \"hi\\n\"))
@result{} \"hi\"
@end example"
  (let ((result (command-capture argv)))
    (and (zero? (car result)) (string-trim-right (cdr result) #\newline))))

(define* (command-run-to-file argv path)
  "Run @var{argv} with its standard output and its standard error in @var{path}.

The status is @code{command-run}'s, so a caller asks the same question it asks of
a command that printed on the terminal.  Both streams go to the one file, because
the reason to name a file at all is a failure that a person will read afterwards:
a render whose notification says \"see the log\" must have the reason in it, and
the program that failed usually said it on standard error.

The redirection is a constant shell line with @var{path} after it as an argument,
not a parameterized output port: a process has one standard output, so moving it
for the length of this call would move it for every fiber beside this one - a
capture that ran at that moment inherited a closed descriptor and answered a
failure it never had.  The shell reads the path as @code{\"$f\"}, one word, so a
log path with a space in it is still one path.

The file is opened and closed by the shell rather than by the caller, so a
half-written log is still there after a failure and no descriptor is left behind
here.

@example
(command-run-to-file '(\"sh\" \"-c\" \"echo hi\") \"/tmp/heks.log\")
@result{} 0
@end example"
  (force-output)
  (let ((port (apply open-pipe*
                     OPEN_READ
                     (append (list "sh" "-c"
                                   "f=$1; shift; exec \"$@\" > \"$f\" 2>&1"
                                   "heks")
                             (cons path argv)))))
    ;; The command wrote into the file, so the pipe this process reads is empty:
    ;; it is drained anyway, because a child that closed its standard output and
    ;; wrote here instead would otherwise fill the pipe and wait.
    (get-string-all port)
    (or (status:exit-val (close-pipe port)) 1)))

(define (command-lines argv)
  "Return the non-empty lines @var{argv} wrote to its standard output.

@code{command-output} is for a value and this is for a list - the candidates a
screen offers, the devices a machine has - where a blank line is not a row.

@example
(command-lines '(\"printf\" \"a\\n\\nb\\n\"))
@result{} (\"a\" \"b\")
@end example"
  (let ((output (command-output argv)))
    (if output
      (remove string-null? (string-split output #\newline))
      '())))

;;; command.scm ends here
