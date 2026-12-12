;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux window-notify), the program that names the window
;; that opened behind the one you are in.
;;
;; It was a rendered Bash script that picked its fields out of the event with the
;; shell's own regular expressions.  The event is JSON, so the module reads it
;; with @code{(json)} now, and the cases ask the two questions separately: what a
;; line means - a window that was asked for, one that turned up, one announced
;; twice, a line that is not JSON - and what the program does with the stream,
;; which is one `fyi' per window and nothing else.
;;
;; The run is what a text assertion cannot see: the watcher reads a stub
;; compositor's stream and the stub notifier records what it was told, so a case
;; fails when the event it reads, the field it tests or the window it skips
;; changes.

;;; Code:

(define-module (veritas unit window-notify-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux window-notify)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (opened-event id title application focused?)
  "Return one line of niri's stream: window @var{id} opening with @var{title}.

The window object is the one @command{niri msg --json event-stream} carries,
trimmed to the fields the watcher reads - including @code{is_focused}, which is
the whole question: a window that maps focused was asked for, one that maps
unfocused turned up.
  "
  (format #f
          "{\"WindowOpenedOrChanged\":{\"window\":{\"id\":~a,\"title\":~a,\
\"app_id\":\"~a\",\"pid\":7,\"workspace_id\":1,\"is_focused\":~a,\
\"is_floating\":false,\"is_urgent\":false}}}"
          id
          (if title (format #f "\"~a\"" title) "null")
          application
          focused?))

(define (read-events events)
  "Return the answers of @code{window-notify-read} for @var{events}, in order."
  (let loop ((lines events) (announced '()) (answers '()))
    (if (null? lines)
      (reverse answers)
      (let ((answer (window-notify-read (car lines) announced)))
        (loop (cdr lines) (cdr answer) (cons (car answer) answers))))))

(define (announced answers)
  "Return the notifications @var{answers} carry, dropping the quiet lines."
  (remove (lambda (argv) (not argv)) answers))

(define (watcher-driver machine)
  "Return the program that runs the watcher on @var{machine}.

The program is rendered with the machine's own tree on its load path, so it is
the module the suite is testing that runs - not a launcher's guess at where the
payload and the checkout are.
  "
  (render-script! machine "heks-window-notify"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/window-notify")
                          (format #f
                                  "(use-modules (heks-linux window-notify)) ~
((@ (heks-linux window-notify) window-notify-main) (command-line))"))))

(define* (run-watcher machine events #:key (stubs '()))
  "Run the watcher on @var{machine} over @var{events}, and answer its status.

The compositor is a stub that replays the recording and ends, which is what a
stream does when the compositor goes away; the notifier records its own argv in
the machine's log.
  "
  (let ((stream (machine-path machine "events.jsonl")))
    (call-with-output-file stream
                           (lambda (port)
                             (for-each (lambda (event)
                                         (display event port)
                                         (newline port))
                                       events)))
    (machine-run machine
                 (watcher-driver machine)
                 '()
                 #:stubs (append (list (list "fyi" "exit 0")
                                       (list "niri"
                                             (format #f "case \"$*\" in ~a) cat ~a ;; esac"
                                                     "*event-stream*" stream)))
                                 stubs))))

(define (calls-to machine program)
  "Return every call @var{machine} recorded to @var{program}."
  (filter (lambda (call) (equal? (car call) program))
          (machine-calls machine)))

(define (read-suite)
  (suite "What A Line Means"
    (test "A Window That Arrived Behind You Is Announced, And Only Once"
      (let* ((line (opened-event 42 "Updater" "org.gnome.Software" "false"))
             (first (window-notify-read line '()))
             (again (window-notify-read line (cdr first))))
        (assert-equal #:expect
          '("fyi" "-i" "applications-other-symbolic" "-a" "org.gnome.Software"
            "Updater")
          #:got (car first)
          #:name "The application is the header and the title is the body")
        (assert-equal #:expect #f
          #:got (car again)
          #:name "The same window is not announced twice")
        (assert-equal #:expect '(42)
          #:got (cdr again)
          #:name "And its id is remembered, so a rename is not a new window")))

    (test "A Window That Took The Focus Is Not Announced"
      (let ((answer (window-notify-read
                     (opened-event 43 "term" "kitty" "true")
                     '())))
        (assert-equal #:expect #f
          #:got (car answer)
          #:name "It was asked for, so it says nothing")
        (assert-equal #:expect '(43)
          #:got (cdr answer)
          #:name "And its id is remembered all the same")))

    (test "A Window With No Name Yet Is Still Announced"
      ;; A toolkit maps its window before it names it, so the first event of a
      ;; file manager carries a null title: the window is worth a sentence even
      ;; without one.
      (assert-equal #:expect
        '("fyi" "-i" "applications-other-symbolic" "-a" "org.gnome.Nautilus"
          "A window opened")
        #:got (car (window-notify-read
                    (opened-event 44 #f "org.gnome.Nautilus" "false")
                    '()))
        #:name "The title falls back to a sentence and the id stays the header")
      (assert-equal #:expect
        '("fyi" "-i" "applications-other-symbolic" "-a" "window" "Untitled")
        #:got (window-notify-argv "Untitled" #f)
        #:name "And a window with no application id is announced as a window"))

    (test "A Line That Is Not About A Window Announces Nothing"
      (assert-equal #:expect '()
        #:got (announced
               (read-events (list "{\"WindowClosed\":{\"id\":43}}"
                                  "{\"WorkspacesChanged\":{\"workspaces\":[]}}"
                                  "this is not JSON"
                                  "")))
        #:name "Another event, a broken line and an empty one say nothing"))))

(define (run-suite)
  (suite "The Program, Executed"
    (test "The Stream Announces What Arrived Behind The Focus"
      (let* ((machine (test-machine "window-notify"))
             (run (run-watcher machine
                               (list (opened-event 42 "Updater"
                                                   "org.gnome.Software" "false")
                                     (opened-event 43 "term" "kitty" "true")
                                     (opened-event 42 "Updater - installing"
                                                   "org.gnome.Software" "false")
                                     (opened-event 44 #f "org.gnome.Nautilus"
                                                   "false")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The watcher answers when the stream ends")
        (assert-equal #:expect
          (list (list "fyi" "-i" "applications-other-symbolic" "-a"
                      "org.gnome.Software" "Updater")
                (list "fyi" "-i" "applications-other-symbolic" "-a"
                      "org.gnome.Nautilus" "A window opened"))
          #:got (calls-to machine "fyi")
          #:name "Two windows arrived behind the focus, so two announcements")))

    (test "A Stream The Reader Cannot Parse Is Not An Announcement"
      ;; The break: a watcher that dies on the first line it does not recognise,
      ;; leaving the session's lock held by nothing and every later window
      ;; silent.
      (let* ((machine (test-machine "window-notify-garbage"))
             (run (run-watcher machine (list "{not json at all"
                                             "[]"
                                             "{}"))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The watcher reads to the end of the stream and answers")
        (assert-equal #:expect '()
          #:got (calls-to machine "fyi")
          #:name "And nothing is announced")))))

(define (spec)
  (veritas-run (read-suite) (run-suite)))
