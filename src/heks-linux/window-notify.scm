;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-window-notify}: the window that opened behind the one you are in.
;;
;; Niri's focus policy is its own heuristic: a window that maps takes the
;; keyboard.  A machine that would rather not be interrupted turns that off, and
;; then nothing says that the window arrived - which is what this program is for.
;; It reads @command{niri msg --json event-stream} and announces the windows that
;; map without the focus.
;;
;; It was a rendered Bash script, and the event it reads is JSON: the fields were
;; picked out with the shell's own @code{=~} patterns, which is a regular
;; expression over a document nobody validated.  @code{(json)} reads the event
;; now, so a field is the field and not a shape the text happened to have, and a
;; line the reader cannot make sense of is skipped instead of announced wrongly.
;;
;; What the module does not do: it does not decide the focus policy.  It is
;; started only on a machine whose config turned the heuristic off, and it says
;; nothing more than "this window arrived".

;;; Code:

(define-module (heks-linux window-notify)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:export (window-notify-command
            window-notify-argv
            window-notify-read
            window-notify-main))

;; The event stream is one JSON object per line, and this is the program that
;; writes it.  It is a constant rather than a setting: the compositor is the only
;; program that has it.
(define (window-notify-command)
  "Return the command whose standard output is the compositor's event stream.

@example
(window-notify-command)
@result{} (\"niri\" \"msg\" \"--json\" \"event-stream\")
@end example"
  '("niri" "msg" "--json" "event-stream"))

(define (window-notify-argv title application)
  "Return the notification that names a window, as an argument vector.

@var{application} is the window's application id, which is what a notification
puts in its header, and @var{title} is the window's own name; a window that has
neither yet is still announced, because a window that appeared and said nothing
is the one a person wants to know about.

@example
(window-notify-argv \"Updater\" \"org.gnome.Software\")
@result{} (\"fyi\" \"-i\" \"applications-other-symbolic\" \"-a\" \"org.gnome.Software\"
             \"Updater\")
@end example"
  (list "fyi"
        "-i" "applications-other-symbolic"
        "-a" (if (and application (not (eq? application 'null)))
               application
               "window")
        (if (and title (not (eq? title 'null)) (not (string-null? title)))
          title
          "A window opened")))

(define (window-notify-window event)
  "Return the window object of @var{event}, or @code{#f} when it carries none.

@code{WindowOpenedOrChanged} is a window opening or being renamed - the same
event - and the window object in it is what both halves of the question are read
from.  Any other event is not about a window and answers @code{#f}.

@example
(window-notify-window (json->scm (open-input-string
  \"{\\\"WindowOpenedOrChanged\\\":{\\\"window\\\":{\\\"id\\\":1}}}\")))
@end example"
  (and (list? event)
    (let ((change (assoc-ref event "WindowOpenedOrChanged")))
      (and change (assoc-ref change "window")))))

(define* (window-notify-read line announced)
  "Read one line of the event stream and answer @code{(@var{argv} . @var{announced})}.

@var{announced} is the list of ids already announced.  @var{argv} is the
notification to post, or @code{#f} when this line announces nothing.

A window is announced when it is the first time its id is seen and it did not
take the focus: ids are not reused within a session, so an id is announced once,
and a rename - which fires the same event again - is not a second window
arriving.  A line the reader cannot parse announces nothing: a stream this
program does not recognise is not a reason to say something wrong.

@example
(window-notify-read \"{\\\"WindowOpenedOrChanged\\\":{\\\"window\\\":\
{\\\"id\\\":1,\\\"title\\\":\\\"Updater\\\",\\\"app_id\\\":\\\"x\\\",\
\\\"is_focused\\\":false}}}\" '())
@end example"
  (catch #t
         (lambda ()
           (let* ((event (json->scm (open-input-string line)))
                  (window (window-notify-window event))
                  (id (and window (assoc-ref window "id"))))
             (cond
               [(not id) (cons #f announced)]
               [(memv id announced) (cons #f announced)]
               [(eq? #t (assoc-ref window "is_focused")) (cons #f (cons id announced))]
               [else
                 (cons (window-notify-argv (assoc-ref window "title")
                                           (assoc-ref window "app_id"))
                       (cons id announced))])))
         (lambda arguments (cons #f announced))))

(define* (window-notify-main args #:key
                             (command (window-notify-command))
                             (run command-run))
  "Read the compositor's event stream, announce what arrives behind you, and exit.

@var{args} is @code{(command-line)} and is not read.  @var{command} is the
program that writes the stream and @var{run} is how a notification is posted -
both are settings so a case can name its own instead of the session's.

The stream ends when the compositor does, and that is the program's end: the
session starts it once, under a lock, and starts it again on a reconfigure only
if the compositor it was reading went away.

@example
(window-notify-main '(\"heks-window-notify\"))
@end example"
  (let ((port (apply open-pipe* OPEN_READ command)))
    (let loop ((announced '()))
      (let ((line (read-line port)))
        (if (eof-object? line)
          (begin
            (close-pipe port)
            (exit 0))
          (let ((answer (window-notify-read line announced)))
            (when (car answer)
              (run (car answer)))
            (loop (cdr answer))))))))

;;; window-notify.scm ends here
