;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux record-demo), the program that records the demo GIF.
;;
;; The shell script this replaces had one proof - `bash -n` - over 659 lines that
;; polled a progress file, parsed the picker's rows out of a pipe and piped a
;; Scheme form through `nc` to another Guile program.  None of that can be
;; asserted by reading; the pieces are procedures now, so a case asks them
;; directly, and the runs are kept for what a function cannot answer:
;;
;;   is the tour the same list of beats every time?
;;   does an encode use the capture program's own preset and write a digest?
;;   is niri's answer read as JSON rather than matched in text?
;;   does the dock answer over its own socket, and does the unwind speak to it?
;;   does `--dry-run` print the tour and touch nothing at all?
;;
;; The dock a case talks to is a real Guile REPL server on a unix socket, with a
;; fake (lambdock core) loaded into it: the request forms the tour sends are the
;; ones the fake evaluates, so the protocol is tested and not a copy of it.

;;; Code:

(define-module (veritas unit record-demo-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux record-demo)
  #:use-module (heks-linux command)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (contains? text needle)
  "Return @code{#t} when @var{needle} is in @var{text}."
  (and (string-contains text needle) #t))

(define (write-file! path contents)
  "Write @var{contents} into @var{path} and answer the path."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path
                         (lambda (port) (display contents port)))
  path)

(define (read-file path)
  "Return the whole of @var{path}."
  (call-with-input-file path get-string-all))

(define (refusal thunk)
  "Return the sentence @var{thunk} refuses with, or @code{#f} when it does not."
  (catch 'demo-refusal
         thunk
         (lambda (key message) message)))

(define (beats-of options)
  "Return the kinds and subjects of the beats @var{options} plays, as pairs."
  (map (lambda (beat)
         (cons (demo-beat-kind beat) (demo-beat-subject beat)))
       (demo-beats options)))

;; --- the tour ---------------------------------------------------------------

(define (tour-suite)
  (suite "The tour is data"
    (test "The default tour is the same beats in the same order"
      ;; The break: a tour that lives in calls and sleeps is a tour nobody can
      ;; print or assert, and `--dry-run' would be a second description of it.
      (let ((beats (demo-beats (demo-arguments '()))))
        (assert-equal #:expect
          '((pause . "start") (terminal . "fastfetch")
            (palette . "catppuccin-latte") (launchpad . "dock launchpad")
            (pause . "desktop") (launcher . "hittir launcher"))
          #:got (beats-of (demo-arguments '()))
          #:name "Every beat, in the order the run plays it")
        (assert-equal #:expect '(1.2 1.8 1.2 1.2 1.2 1.2)
          #:got (map demo-beat-seconds beats)
          #:name "And the hold each beat is given")
        (assert-equal #:expect "pause start (hold 1.2s)"
          #:got (demo-beat-line (first beats))
          #:name "A beat prints as one line")))

    (test "Every scene can be left out, and the picker added with its hold"
      (let* ((options (demo-arguments
                       '("--no-terminal" "--no-launcher" "--no-launchpad"
                         "--picker" "2.5" "--palette" "nord" "--palette" "dracula"
                         "--hold" "0.5")))
             (beats (demo-beats options)))
        (assert-equal #:expect
          '((pause . "start") (palette . "nord") (palette . "dracula")
            (pause . "desktop") (picker . "swatch picker"))
          #:got (beats-of options)
          #:name "The beats that are left are the ones the flags keep")
        (assert-equal #:expect '(0.5 0.5 0.5 0.5 2.5)
          #:got (map demo-beat-seconds beats)
          #:name "--hold moves the palette beats and the pauses")
        (assert-equal #:expect '("nord" "dracula")
          #:got (demo-tour-palettes options)
          #:name "The palettes walk in the order they were named")))

    (test "The recipe names the tour, the scenes and the encode"
      (let ((lines (demo-recipe-lines (demo-arguments '("--palette" "nord"))
                                      "modus-vivendi")))
        (assert-equal #:expect "tour: modus-vivendi -> nord -> modus-vivendi (restored)"
          #:got (first lines)
          #:name "The tour starts and ends on the palette the session wore")
        (assert-true
          (and (member "scenes: terminal=yes, launcher=yes, picker=no, launchpad=yes"
                       lines)
            #t)
          #:name "The scenes that are in the tour are named")
        (assert-true
          (and (member "encode: small preset, 640 px, hold 1.2s, scene 1.8s, overlay 1.2s"
                       lines)
            #t)
          #:name "And the encode the run will make")))

    (test "A preset is the capture program's own, with the width this demo names"
      ;; The break: a second copy of the GIF pipeline, which is how the shell
      ;; script's pre-scaling pass and the capture program's own filter came to
      ;; scale every clip twice.
      (let ((small (demo-encode-settings (demo-arguments '())))
            (full (demo-encode-settings (demo-arguments '("--full"))))
            (narrow (demo-encode-settings (demo-arguments '("--width" "480"))))
            (kept (demo-encode-settings (demo-arguments '("--width" "0")))))
        (assert-equal #:expect "fps=12,scale=640:-1:flags=lanczos"
          #:got (assoc-ref small 'filter)
          #:name "The small preset is twelve frames a second, 640 wide")
        (assert-equal #:expect 70
          #:got (assoc-ref small 'quality)
          #:name "And the capture program's own quality")
        (assert-equal #:expect "fps=20,scale=1280:-1:flags=lanczos"
          #:got (assoc-ref full 'filter)
          #:name "The full preset is twenty frames a second, 1280 wide")
        (assert-equal #:expect 90
          #:got (assoc-ref full 'quality)
          #:name "At the high quality")
        (assert-equal #:expect "fps=12,scale=480:-1:flags=lanczos"
          #:got (assoc-ref narrow 'filter)
          #:name "--width overrides the preset's width")
        (assert-equal #:expect "fps=12"
          #:got (assoc-ref kept 'filter)
          #:name "And --width 0 keeps the recorded width")))

    (test "A palette the registry does not carry is named, not switched to"
      (assert-equal #:expect '("nope")
        #:got (demo-unknown-palettes
               (demo-arguments '("--palette" "nord" "--palette" "nope")))
        #:name "The names that are not palettes are the ones reported")
      (assert-equal #:expect '()
        #:got (demo-unknown-palettes (demo-arguments '("--palette" "nord")))
        #:name "A palette the registry has is left alone"))

    (test "A flag with no value, and a value of the wrong shape, are refused"
      (assert-equal #:expect "FAILED: --palette needs a value"
        #:got (refusal (lambda () (demo-arguments '("--palette"))))
        #:name "A flag that needs a value says so")
      (assert-equal #:expect "FAILED: --width needs a whole number, not 'wide'"
        #:got (refusal (lambda () (demo-arguments '("--width" "wide"))))
        #:name "A width that is not a number is refused")
      (assert-equal #:expect "FAILED: --hold needs a number of seconds, not '-1'"
        #:got (refusal (lambda () (demo-arguments '("--hold" "-1"))))
        #:name "A negative hold is refused")
      (assert-equal #:expect "FAILED: unknown option --nope (try --help)"
        #:got (refusal (lambda () (demo-arguments '("--nope"))))
        #:name "And a flag this tour does not have is refused"))

    (test "The terminal types its command under the prompt a shell would show"
      ;; The break: the shell script printed the command from Bash, and the
      ;; terminal scene was the half of this tree that could not be a program.
      (let ((script (demo-terminal-script "fastfetch" "joe@host ~ $ ")))
        (assert-true (contains? script "\"fastfetch\"")
          #:name "The command is the one the desktop runs")
        (assert-true (contains? script "(system* \"fastfetch\")")
          #:name "And it is run in the same terminal after being typed")
        (assert-true (contains? script "joe@host ~ $ ")
          #:name "Under the prompt the shell would have shown")
        (assert-true (pair? (catch #t
                                   (lambda ()
                                     (call-with-input-string script read))
                                   (lambda arguments #f)))
          #:name "And the program the terminal runs is Scheme that reads")))

    (test "The recorder is capture's own, with no cursor in the picture"
      (let ((wl (demo-recorder-argv 'wl-screenrec "/tmp/clip.mp4"))
            (wf (demo-recorder-argv 'wf-recorder "/tmp/clip.mp4")))
        (assert-true (and (member "--no-cursor" wl) #t)
          #:name "wl-screenrec is told to leave the pointer out")
        (assert-equal #:expect #f
          #:got (member "--no-cursor" wf)
          #:name "and wf-recorder has no such flag to give")
        (assert-true (and (member "30" wl) #t)
          #:name "The recording is thirty frames a second")
        (assert-true (and (member "30" wf) #t)
          #:name "On either recorder")))))

;; --- the encode -------------------------------------------------------------

(define (encode-stubs machine)
  "Install the stubs an encode runs against on @var{machine}."
  (list (list "ffmpeg"
              (string-join
               (list "last=\"\""
                     "for a in \"$@\"; do last=\"$a\"; done"
                     "if [ \"$last\" = \"-\" ]; then"
                     "    printf 'YUV4MPEG2\\n'"
                     "else"
                     "    printf bytes > \"$last\""
                     "fi")
               "\n"))
        (list "ffprobe" "printf '1.000000\\n'")
        (list "gifski"
              (string-join
               (list "out=\"\"; prev=\"\""
                     "for a in \"$@\"; do"
                     "    if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi"
                     "    prev=\"$a\""
                     "done"
                     "cat > /dev/null"
                     "[ -n \"$out\" ] && printf gifbytes > \"$out\"")
               "\n"))
        (list "gifsicle"
              (string-join
               (list "out=\"\"; prev=\"\""
                     "for a in \"$@\"; do"
                     "    if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi"
                     "    prev=\"$a\""
                     "done"
                     "[ -n \"$out\" ] && printf optbytes > \"$out\"")
               "\n"))))

(define (demo-driver machine)
  "Return the demo program as a program that runs on @var{machine}."
  (render-script! machine "heks-record-demo"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/record-demo")
                          (string-append
                           "(use-modules (heks-linux record-demo)) "
                           "((@ (heks-linux record-demo) main) (command-line))"))))

(define (called-with? calls program . words)
  "Return whether @var{calls} holds a call to @var{program} carrying every word."
  (let ((call (find (lambda (call)
                      (and (string=? (car call) program)
                        (every (lambda (word) (member word call)) words)))
                    calls)))
    (and call #t)))

(define (encode-friendly-suite)
  (suite "The encode is the capture program's"
    #:concurrent? #f
    (test "A Clip Is Encoded At The Preset's Width, With A Digest Beside It"
      ;; The break this pins: a demo that kept its own copy of the encode would
      ;; scale with one filter and encode with another, and nothing would say the
      ;; GIF that came out was the one the preset describes.
      (let* ((machine (test-machine "demo-encode"))
             (source (write-file! (machine-path machine "clip.mp4") "recording"))
             (target (format #f "~a/out/demo.gif" (machine-home machine)))
             (run (machine-run machine (demo-driver machine)
                               (list "--from" source "--output" target
                                     "--width" "320")
                               #:stubs (encode-stubs machine)))
             (calls (machine-calls machine)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The encode reports success")
        (assert-true (file-exists? target)
          #:name "The GIF lands where --output said")
        (assert-true
          (called-with? calls "ffmpeg" "fps=12,scale=320:-1:flags=lanczos")
          #:name "The small preset scales the clip once, to the width --width named")
        (assert-true (called-with? calls "gifski" "--fps" "12" "--quality" "70")
          #:name "And the frames go to gifski at the capture program's settings")
        (assert-true (file-exists? (format #f "~a.sha256" target))
          #:name "A digest is written beside the GIF")
        (let ((lines (string-split (string-trim-both
                                    (read-file (format #f "~a.sha256" target)))
                                   #\newline)))
          (assert-equal #:expect 1
            #:got (length lines)
            #:name "One line, as sha256sum writes it")
          (assert-equal #:expect "demo.gif"
            #:got (last (string-split (first lines) #\space))
            #:name "The digest names the file's own name"))
        (let ((check (render-script!
                      machine "check-digest"
                      (format #f "#!~a\ncd '~a' && sha256sum -c '~a.sha256'"
                              (find-bash) (dirname target) target))))
          (assert-equal #:expect 0
            #:got (car (machine-run machine check '()))
            #:name "And sha256sum -c reads it back green"))))

    (test "A Kept Recording Lands Beside The GIF"
      ;; The break: --keep is how somebody re-encodes the same tour at another
      ;; width, and a recording that was deleted with the scratch directory is a
      ;; tour that still cannot be retaken without the screen.
      (let* ((machine (test-machine "demo-keep"))
             (source (write-file! (machine-path machine "clip.mp4") "recording"))
             (target (format #f "~a/demo.gif" (machine-home machine)))
             (program (render-script!
                       machine "encode-keep"
                       (format #f "exec guile --no-auto-compile -L ~a -c ~s"
                               (source-tree "heks-linux/record-demo")
                               (format #f
                                       (string-append
                                        "(use-modules (heks-linux record-demo)) "
                                        "(demo-encode ~s (demo-arguments "
                                        "(list \"--output\" ~s \"--keep\")) #:clip ~s)")
                                       source target source))))
             (run (machine-run machine program '()
                               #:stubs (encode-stubs machine))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The encode reports success")
        (assert-true (file-exists? (format #f "~a-raw.mp4"
                                           (string-drop-right
                                            target (string-length ".gif"))))
          #:name "The recording is kept beside the GIF")))

    (test "A Recording With Nothing In It Is Refused Before Any Encoder Starts"
      (let* ((machine (test-machine "demo-empty"))
             (source (write-file! (machine-path machine "empty.mp4") ""))
             (run (machine-run machine (demo-driver machine)
                               (list "--from" source
                                     "--output" (format #f "~a/demo.gif"
                                                        (machine-home machine)))
                               #:stubs (encode-stubs machine))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "An empty recording fails")
        (assert-true (contains? (cdr run) "the recording is empty")
          #:name "And says which recording was empty")
        (assert-equal #:expect '()
          #:got (filter (lambda (call) (string=? (car call) "gifski"))
                        (machine-calls machine))
          #:name "And no encoder was started")))

    (test "A Dry Run Prints The Tour And Touches Nothing"
      ;; The break: a `--dry-run' that walked the tour would open a terminal on
      ;; somebody's desktop to tell them what it was about to do.
      (let* ((machine (test-machine "demo-dry-run"))
             (run (machine-run machine (demo-driver machine)
                               '("--dry-run" "--palette" "nord")
                               #:stubs (encode-stubs machine))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "A dry run succeeds")
        (assert-true (contains? (cdr run) "palette nord (hold 1.2s)")
          #:name "It prints the beats the tour would play")
        (assert-true (contains? (cdr run) "dry run: nothing recorded")
          #:name "And says that nothing was recorded")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "Not one program was started")))

    (test "A Palette Nobody Has Is Refused By The Program, Not Switched To"
      (let* ((machine (test-machine "demo-unknown-palette"))
             (run (machine-run machine (demo-driver machine)
                               '("--palette" "not-a-palette"))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "The run refuses")
        (assert-true (contains? (cdr run) "unknown palette: not-a-palette")
          #:name "And names the palette it does not know")))))

;; --- niri's answer ----------------------------------------------------------

(define sample-workspaces
  "[{\"id\":1,\"idx\":1,\"name\":null,\"output\":\"eDP-1\",\"is_urgent\":false,\
\"is_active\":true,\"is_focused\":true,\"active_window_id\":7},\
{\"id\":2,\"idx\":2,\"name\":null,\"output\":\"eDP-1\",\"is_urgent\":false,\
\"is_active\":false,\"is_focused\":false,\"active_window_id\":null},\
{\"id\":3,\"idx\":3,\"name\":null,\"output\":\"eDP-1\",\"is_urgent\":false,\
\"is_active\":false,\"is_focused\":false,\"active_window_id\":null}]")

(define (workspace-suite)
  (suite "Niri's answer is read as JSON"
    (test "The Workspace In Use And The Empty One Are Two Different Answers"
      ;; The break: the shell script grepped `"is_focused":true' and
      ;; `"active_window_id":null' out of the text, which a workspace with the
      ;; wrong name would have matched just as well.
      (let ((workspaces (demo-workspaces-from-json sample-workspaces)))
        (assert-equal #:expect 3
          #:got (length workspaces)
          #:name "Every workspace niri answered with is read")
        (assert-equal #:expect 1
          #:got (demo-focused-workspace workspaces)
          #:name "The workspace in use is the focused one")
        (assert-equal #:expect 2
          #:got (demo-empty-workspace workspaces)
          #:name "The empty one is the first with no windows, past the one in use")
        (assert-equal #:expect 3
          #:got (demo-last-workspace workspaces)
          #:name "And the last one is the highest number niri reported")))

    (test "A Session With No Empty Workspace Falls Back To The Last One"
      (let* ((full (string-append
                    "[{\"idx\":1,\"is_focused\":true,\"active_window_id\":7},"
                    "{\"idx\":2,\"is_focused\":false,\"active_window_id\":9}]\n"))
             (workspaces (demo-workspaces-from-json full)))
        (assert-equal #:expect #f
          #:got (demo-empty-workspace workspaces)
          #:name "A workspace with a window in it is not an empty one")
        (assert-equal #:expect 2
          #:got (demo-last-workspace workspaces)
          #:name "So the tour takes the last one")))

    (test "The Workspace A Tour Takes Is Asked For Or Picked, Never Opened"
      ;; The break: a `--workspace N' the session does not have used to be a
      ;; switch that quietly did nothing, and a tour that opened one would leave
      ;; an empty workspace behind on somebody's desktop.
      (let ((workspaces (demo-workspaces-from-json sample-workspaces)))
        (assert-equal #:expect 2
          #:got (demo-workspace-target workspaces #f)
          #:name "With no --workspace the empty one is taken")
        (assert-equal #:expect 3
          #:got (demo-workspace-target workspaces 3)
          #:name "A workspace the session has is taken as asked")
        (assert-equal #:expect
          "FAILED: workspace 9 does not exist: open it once, or leave --workspace out"
          #:got (refusal (lambda () (demo-workspace-target workspaces 9)))
          #:name "And one the session does not have is refused")
        (assert-equal #:expect 3
          #:got (demo-workspace-target
                 (demo-workspaces-from-json
                  "[{\"idx\":3,\"is_focused\":true,\"active_window_id\":4}]")
                 #f)
          #:name "A session with no empty workspace falls back to the last one")))

    (test "An Answer That Is Not Niri's Is Not A Failure"
      (assert-equal #:expect '()
        #:got (demo-workspaces-from-json "niri: no compositor is running\n")
        #:name "Text that is not JSON is no workspaces at all")
      (assert-equal #:expect '()
        #:got (demo-workspaces-from-json "")
        #:name "And an empty answer is the same"))))

;; --- the dock ---------------------------------------------------------------

(define (dock-server-script socket log)
  "Return a program that serves a fake (lambdock core) REPL on @var{socket}.

It is a real Guile REPL server on a unix socket, the way lambdock's own is, with
the module the tour's request forms resolve loaded into the process: the forms a
case sends are the ones the dock is really asked, not a copy of them.
"
  (format #f "(define-module (lambdock core)
  #:export (get-dock-auto-hide? set-dock-auto-hide! show-launchpad! hide-launchpad!))
(use-modules (system repl server) (ice-9 format))
(define dock-auto-hide #t)
(define (get-dock-auto-hide?) dock-auto-hide)
(define (note line)
  (let ((port (open-file ~s \"a\")))
    (display line port)
    (newline port)
    (close-port port)))
(define (set-dock-auto-hide! value)
  (set! dock-auto-hide value)
  (note (format #f \"set-dock-auto-hide! ~~s\" value)))
(define (show-launchpad!) (note \"show-launchpad!\"))
(define (hide-launchpad!) (note \"hide-launchpad!\"))
(let ((server (make-unix-domain-server-socket #:path ~s)))
  (spawn-server server))
(sleep 30)
(exit 0)
"
          log socket))

(define (start-dock machine)
  "Start a fake dock on @var{machine}, and answer the socket and the dock's log."
  (let* ((socket (machine-path machine "dock.sock"))
         (log (machine-path machine "dock.log"))
         (program (write-file! (machine-path machine "dock.scm")
                               (dock-server-script socket log))))
    (command-run (command-spawn-argv
                  (list "guile" "--no-auto-compile" "-s" program)
                  #:log (machine-path machine "dock.stderr")))
    (let loop ((remaining 200))
      (cond
        [(and (file-exists? socket) (> remaining 0)) #t]
        [(zero? remaining)
         (error "the fake dock never opened its socket" socket)]
        [else (usleep 50000) (loop (- remaining 1))]))
    (cons socket log)))

(define (wait-for-log log needle)
  "Wait for @var{needle} to be written into @var{log}, and answer whether it was."
  (let loop ((remaining 100))
    (let ((text (and (file-exists? log) (read-file log))))
      (cond
        [(and text (contains? text needle)) #t]
        [(zero? remaining) #f]
        [else (usleep 50000) (loop (- remaining 1))]))))

(define (dock-suite)
  (suite "The Dock Is Asked Over Its Own Socket"
    #:concurrent? #f
    (test "The Request Is The Form The Dock's REPL Evaluates"
      (assert-equal #:expect
        "(let ((m (resolve-module (quote (lambdock core))))) \
((module-ref m 'show-launchpad!)))"
        #:got (demo-dock-request 'show-launchpad! 'none)
        #:name "A call with no argument is one call")
      (assert-equal #:expect
        "(let ((m (resolve-module (quote (lambdock core))))) \
((module-ref m 'set-dock-auto-hide!) #f))"
        #:got (demo-dock-request 'set-dock-auto-hide! #f)
        #:name "And an argument is written as Scheme, not as a shell word")
      (assert-equal #:expect "#t"
        #:got (demo-dock-autohide-answer "scheme@(guile-user)> $1 = #t")
        #:name "The answer is the last boolean the dock printed")
      (assert-equal #:expect "#f"
        #:got (demo-dock-autohide-answer "#f\n")
        #:name "Whichever one it was")
      (assert-equal #:expect #f
        #:got (demo-dock-autohide-answer "no dock here")
        #:name "And an answer with no boolean in it is no answer"))

    (test "The Dock Is Asked, And Its Answer Is Read Back"
      (let* ((machine (test-machine "demo-dock"))
             (dock (start-dock machine))
             (socket (car dock))
             (log (cdr dock)))
        (assert-equal #:expect "#t"
          #:got (demo-dock-autohide #:socket-path socket)
          #:name "The auto-hide setting is what the dock says it is")
        (demo-dock-do 'set-dock-auto-hide! #:argument #f #:socket-path socket)
        (assert-true (wait-for-log log "set-dock-auto-hide! #f")
          #:name "And a call reaches the dock as a call")
        (assert-equal #:expect "#f"
          #:got (demo-dock-autohide #:socket-path socket)
          #:name "The state the call changed is the state the next question reads")))

    (test "A Session With No Dock Is A Recording Without A Launchpad"
      (assert-equal #:expect #f
        #:got (demo-dock-call "(+ 1 2)" #:socket-path "/nonexistent/lambdock-repl.sock")
        #:name "A socket nobody listens on answers nothing")
      (assert-equal #:expect #f
        #:got (demo-dock-autohide #:socket-path "/nonexistent/lambdock-repl.sock")
        #:name "And the auto-hide setting is not made up"))))

;; --- the unwind -------------------------------------------------------------

(define (unwind-suite)
  (suite "The Session Is Put Back"
    #:concurrent? #f
    (test "An Unwind Removes The Scratch Directory, And Is Safe Twice"
      (let* ((machine (test-machine "demo-unwind"))
             (state (machine-path machine "state"))
             (session (demo-session state '() "modus-vivendi")))
        (write-file! (format #f "~a/clip.mp4" state) "recording")
        (write-file! (format #f "~a/nested/log" state) "log")
        (demo-unwind! session)
        (assert-equal #:expect #f
          #:got (file-exists? state)
          #:name "The recording's scratch directory is gone")
        (demo-unwind! session)
        (assert-equal #:expect #f
          #:got (file-exists? state)
          #:name "And a second unwind, which a signal after a clean exit takes, is quiet")
        ;; The accessors of the session record are what `demo-stop-recorder!'
        ;; reads, and a procedure defined before its record type resolves the
        ;; accessor to the syntax it was not yet: this is the call that found it.
        (assert-equal #:expect #t
          #:got (begin (demo-stop-recorder! session) #t)
          #:name "Stopping a recorder that was never started is a no-op")))

    (test "A Launchpad The Run Left Showing Is Hidden By The Unwind"
      ;; The break: a tour that died between showing the launchpad and hiding it
      ;; would leave a full-screen overlay over somebody's desktop.
      (let* ((machine (test-machine "demo-unwind-launchpad"))
             (dock (start-dock machine))
             (socket (car dock))
             (log (cdr dock))
             (state (machine-path machine "state"))
             (session (demo-session state '() "modus-vivendi")))
        (ensure-directory-tree! state)
        (set-demo-session-launchpad-up! session #t)
        (parameterize ((demo-dock-socket socket))
          (demo-unwind! session))
        (assert-true (wait-for-log log "hide-launchpad!")
          #:name "The dock is asked to put the launchpad away")
        (assert-equal #:expect #f
          #:got (file-exists? state)
          #:name "And the scratch directory is gone with it")))))

(define (spec)
  (veritas-run (tour-suite) (encode-friendly-suite) (workspace-suite)
    (dock-suite) (unwind-suite)))
