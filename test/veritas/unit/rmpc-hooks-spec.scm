;;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; Unit tests for (heks-linux rmpc-hooks), the two programs the music player
;;; runs at every track boundary.
;;;
;;; Both were rendered shell.  The announcement was four variables and an `if',
;;; and the track boundary was a `bash' call to the other hook and a one-line
;;; `pgrep' guard around a backgrounded `mpv'.  The cases here read the argv, and
;;; run the two programs with the player, the notifier and `pgrep' stubbed.
;;;
;;; The break the runs pin is the radio: an MPV that is already playing must not
;;; be restarted at every track boundary - the stream is continuous, and a
;;; restart costs a reconnect, a fresh buffer and the silence while both happen -
;;; and a machine with no stream must not start one at all.

;;; Code:

(define-module (veritas unit rmpc-hooks-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux rmpc-hooks)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (notify-driver machine)
  "Return a program that runs the announcement hook on @var{machine}."
  (render-script! machine "notify"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/rmpc-hooks")
                          (format #f
                                  "(use-modules (heks-linux rmpc-hooks)) ~
((@ (heks-linux rmpc-hooks) rmpc-notify-main) (command-line) #:dir ~s)"
                                  (machine-path machine "tmp-dir")))))

(define (song-change-driver machine stream)
  "Return a program that runs the track-boundary hook on @var{machine}."
  (render-script! machine "on-song-change"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/rmpc-hooks")
                          (format #f
                                  "(use-modules (heks-linux rmpc-hooks)) ~
((@ (heks-linux rmpc-hooks) rmpc-song-change-main) (command-line) ~
#:notify ~s #:stream ~s #:dir ~s)"
                                  (format #f "~a/notify" (machine-bin machine))
                                  stream
                                  (machine-path machine "tmp-dir")))))

(define (artwork-machine name)
  "Return a machine with a temporary directory of its own for @var{name}."
  (let ((machine (test-machine name)))
    (mkdir (machine-path machine "tmp-dir") #o755)
    machine))

(define (calls-to machine program)
  "Return every call @var{machine} recorded to @var{program}."
  (filter (lambda (call) (equal? (car call) program))
          (machine-calls machine)))

(define rmpc-hooks-test-suite
  (suite "rmpc hooks test suite"
    (test "The Announcement Is One Argument Vector"
      (assert-equal #:expect '("fyi" "-i" "/tmp/rmpc/notification_cover"
                               "Now Playing" "Band - Song")
        #:got (rmpc-notify-argv "Band" "Song")
        #:name "The art, the phrase and the two words rmpc handed over")
      (assert-equal #:expect "/tmp/rmpc/notification_cover"
        #:got (rmpc-notify-artwork)
        #:name "The art goes in the hooks' own directory"))

    (test "The Track Boundary Starts The Radio Only When It Is Not Playing"
      (assert-equal #:expect
        '("sh" "-c" "exec setsid \"$@\" >/tmp/rmpc/heks-mpv.log 2>&1 &"
          "heks" "mpv" "-v" "--no-video" "https://example/radio.opus")
        #:got (rmpc-player-argv "https://example/radio.opus")
        #:name "The stream is started detached, with its output kept in a log")
      (assert-equal #:expect '("pgrep" "-f" "--" "mpv .*radio[.]opus")
        #:got (rmpc-poller-argv)
        #:name "And the question is whether that player is running"))

    (test "A Track With Art Is Announced With It"
      (let* ((machine (artwork-machine "rmpc-art"))
             (script (notify-driver machine))
             (run (machine-run machine script '()
                               #:env '("ARTIST=Band" "TITLE=Song")
                               #:stubs '(("rmpc" "exit 0")
                                         ("fyi" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The hook answers")
        (assert-equal #:expect
          (list (list "fyi" "-i"
                      (format #f "~a/notification_cover"
                              (machine-path machine "tmp-dir"))
                      "Now Playing" "Band - Song"))
          #:got (calls-to machine "fyi")
          #:name "The notifier is handed the art, the phrase and the track")))

    (test "A Track With No Art Is Announced With The Machine's Own Picture"
      ;; The break: a notification with a broken image in it.  The fallback is
      ;; the file a machine puts beside the saved art, and it is used when rmpc
      ;; could not write one.
      (let* ((machine (artwork-machine "rmpc-fallback"))
             (fallback (format #f "~a/default_album_art.jpg"
                               (machine-path machine "tmp-dir")))
             (script (notify-driver machine)))
        (call-with-output-file fallback (lambda (port) (display "picture" port)))
        (machine-run machine script '()
                     #:env '("ARTIST=Band" "TITLE=Song")
                     #:stubs '(("rmpc" "exit 1")
                               ("fyi" "exit 0")))
        (assert-equal #:expect (list (list "fyi" "-i" fallback
                                           "Now Playing" "Band - Song"))
          #:got (calls-to machine "fyi")
          #:name "The machine's own picture is the one announced")))

    (test "The Boundary Announces The Track And Keeps A Playing Radio Alone"
      ;; The break: a restart at every track boundary, which reads the same in a
      ;; file and sounds like a reconnect every three minutes.
      (let* ((machine (artwork-machine "rmpc-playing"))
             (script (song-change-driver machine "https://example/radio.opus"))
             (run (machine-run machine script '()
                               #:stubs '(("notify" "exit 0")
                                         ("pgrep" "exit 0")
                                         ("setsid" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The hook answers")
        (assert-equal #:expect '(("notify"))
          #:got (calls-to machine "notify")
          #:name "The announcement is run")
        (assert-equal #:expect '()
          #:got (calls-to machine "setsid")
          #:name "And a radio that is already playing is left alone")))

    (test "The Boundary Starts The Radio When It Is Not Playing"
      (let* ((machine (artwork-machine "rmpc-stopped"))
             (script (song-change-driver machine "https://example/radio.opus"))
             (run (machine-run machine script '()
                               #:stubs '(("notify" "exit 0")
                                         ("pgrep" "exit 1")
                                         ("setsid" "exit 0"))))
             (started (begin
                        (machine-calls-until
                         machine
                         (lambda (calls)
                           (pair? (filter (lambda (call)
                                            (equal? (car call) "setsid"))
                                          calls))))
                        (calls-to machine "setsid"))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The hook answers")
        (assert-equal #:expect '(("setsid" "mpv" "-v" "--no-video"
                                  "https://example/radio.opus"))
          #:got started
          #:name "The stream is started, in a session of its own")))

    (test "A Machine With No Stream Starts No Player"
      (let* ((machine (artwork-machine "rmpc-no-stream"))
             (script (song-change-driver machine ""))
             (run (machine-run machine script '()
                               #:stubs '(("notify" "exit 0")
                                         ("pgrep" "exit 0")
                                         ("setsid" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The hook answers")
        (assert-equal #:expect '()
          #:got (append (calls-to machine "pgrep") (calls-to machine "setsid"))
          #:name "Nothing asks about a radio, and nothing starts one")))))

(define (spec)
  (veritas-run rmpc-hooks-test-suite))
