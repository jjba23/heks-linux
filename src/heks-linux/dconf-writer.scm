;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The two dconf writers: one for the settings this tree keeps under
;; @code{/heks-linux}, one for the GTK keys, because @code{maak install-theme}
;; runs them between its passes.
;;
;; Both were generated shell: a list of
;; @code{echo "path --> value" && dconf write "path" "value"} lines, with the
;; path and the value quoted into the line.  That quoting was the whole risk -
;; @code{~/.cache/heks}' is one argument only as long as nobody re-splits it -
;; and the only test that could reach it read the generated lines as text.
;;
;; Here a setting is a pair, a write is @code{("dconf" "write" path value)}, and
;; the settings the program writes arrive in its launcher as data: they are
;; rendered by a module that needs this tree's libraries, and the program that
;; runs on the machine has none of them.
;;
;; The program also says what it is setting, one line per key, because running it
;; by hand is how a person sees what a machine is set to.

;;; Code:

(define-module (heks-linux dconf-writer)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (dconf-write-argv
            dconf-writer-plan
            dconf-writer-port
            dconf-writer-main))

(define dconf-writer-port
  (make-parameter (current-output-port)))

(define (dconf-write-argv setting)
  "Return the command that writes @var{setting}, a @code{(path . value)} pair.

The value is written already quoted where dconf wants its own type -
@code{'en'} is a string and @code{true} a boolean - and it is one argument
whatever it holds.

@example
(dconf-write-argv '(\"/heks-linux/lang\" . \"'en'\"))
@result{} (\"dconf\" \"write\" \"/heks-linux/lang\" \"'en'\")
@end example"
  (list "dconf" "write" (car setting) (cdr setting)))

(define (dconf-writer-plan settings)
  "Return every write the program does for @var{settings}, in the order declared.

@example
(dconf-writer-plan '((\"/heks-linux/lang\" . \"'en'\")))
@result{} ((\"dconf\" \"write\" \"/heks-linux/lang\" \"'en'\"))
@end example"
  (map dconf-write-argv settings))

(define* (dconf-writer-main args #:key settings)
  "Write @var{settings} with @command{dconf}, and exit with a status a caller reads.

@var{args} is @code{(command-line)} and is not read: the settings are what the
launcher was rendered with, and a person running the program by hand is asking it
to write them again.

Every write is attempted, and the exit status says whether they all worked: a
machine where one key refused is a machine whose theme is half applied, which is a
thing to report rather than to leave in a log nobody reads.

@example
(dconf-writer-main '(\"write-heks-linux-dconf-settings\")
                   #:settings '((\"/heks-linux/lang\" . \"'en'\")))
@end example"
  (let loop ((rest settings) (failed 0))
    (if (null? rest)
      (exit (if (zero? failed) 0 1))
      (let ((setting (car rest)))
        (format (dconf-writer-port) "~a --> ~a~%" (car setting) (cdr setting))
        (loop (cdr rest)
              (+ failed
                 (if (zero? (command-run (dconf-write-argv setting))) 0 1)))))))

;;; dconf-writer.scm ends here
