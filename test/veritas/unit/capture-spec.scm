;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux capture): the one program this desktop takes the
;; screen's pixels with.
;;
;; The program was about a thousand lines of rendered shell, and these cases ran
;; the generated text against stubs.  It is a module now, so half of what was
;; asserted by running a script is a function asked directly - the geometry
;; H.264 can take, the flags each recorder is given, the filter a preset encodes
;; with, the frame rate a duration means - and the other half runs the program
;; for the part a function cannot answer: which program is started with which
;; arguments, what lands on disk, and whether a toggle stops what it began.
;;
;; A stub per tool writes its own argv down, and an assertion reads the argument
;; vector it was handed rather than the text of a script: a flag that moves is a
;; red case instead of a passing substring.  Nothing here touches the real
;; desktop - the directories are a scratch tree, the compositor and the encoders
;; are stubs, and the clipboard is a file.

;;; Code:

(define-module (veritas unit capture-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux capture)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-11)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; --- the scratch machine ------------------------------------------------

;; Every machine a case rendered onto.  A recording a case left running would
;; outlive the suite, so the spec stops them all however the run ends - and
;; `veritas-run' exits on the first erroring case, so a sweep written after it
;; would never run on exactly the runs that left the most behind.
(define visited-machines '())

(define (scratch name)
  "Return a machine called NAME with the three picture directories ready."
  (let ((machine (test-machine name)))
    (for-each (lambda (directory)
                (ensure-directory-tree! (machine-path machine directory)))
              '("shots" "gifs" "videos"))
    (set! visited-machines (cons machine visited-machines))
    machine))

(define (shots machine)
  (machine-path machine "shots"))

(define (gifs machine)
  (machine-path machine "gifs"))

(define (videos machine)
  (machine-path machine "videos"))

(define (state-file machine mode suffix)
  "Return the path MODE is tracked at in MACHINE's runtime directory."
  (format #f "~a/heks-capture/~a~a" (machine-path machine "run") mode suffix))

(define (read-file path)
  "Return PATH's text, or the empty string when it is not there."
  (if (file-exists? path)
    (call-with-input-file path get-string-all)
    ""))

(define (write-file! path text)
  "Write TEXT into PATH, making its directory when it is not there."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path
                         (lambda (port)
                           (display text port)))
  path)

(define (holds? text fragment)
  "Whether FRAGMENT appears in TEXT, as a boolean."
  (if (string-contains text fragment) #t #f))

(define (files machine directory suffix)
  "Return the files MACHINE has in DIRECTORY whose names end in SUFFIX."
  (let ((path (machine-path machine directory)))
    (if (file-exists? path)
      (filter (lambda (name) (string-suffix? suffix name))
              (scandir path (lambda (name) (not (member name '("." ".."))))))
      '())))

(define (called-with? calls . words)
  "Return the first call in CALLS that begins with WORDS, or @code{#f}.

A call is the argument vector a stub recorded, so a prefix is the whole of what a
case usually means: `grim -g 0,0 200x100' says nothing about where grim wrote the
picture."
  (if (find (lambda (call)
              (and (>= (length call) (length words))
                (equal? (take call (length words)) words)))
            calls)
    #t
    #f))

(define (member-of? word list)
  "Whether WORD is one of LIST's elements, as a boolean."
  (if (member word list) #t #f))

(define (called? calls name)
  "Whether CALLS holds a call to NAME at all."
  (if (any (lambda (call) (and (pair? call) (string=? (car call) name))) calls)
    #t
    #f))

(define (argument? calls word)
  "Whether any recorded call was handed WORD as one of its arguments."
  (if (any (lambda (call) (member word call)) calls) #t #f))

(define (printed output)
  "Return the lines OUTPUT holds that a person typed nothing for.

The runner merges a program's standard error into its output, and a module logs
while it loads, so a case about what the program answered drops the log lines and
the interpreter's own warning."
  (remove (lambda (line)
            (or (string-null? line)
              (string-prefix? "guile:" line)
              (string-prefix? "[" line)))
          (string-split output #\newline)))

;; --- the program the cases run ------------------------------------------

(define (stub name . lines)
  "Return a @code{(NAME BODY)} stub for @code{machine-run}."
  (list name (string-join lines "\n")))

(define (program machine)
  "Render heks-capture onto MACHINE, carrying the machine's own settings.

The settings travel the way an installation carries them - the module's own list,
rendered into the launcher expression - so a case runs the program a machine runs
and not a copy of its arguments."
  (let ((settings (parameterize ((capture-screenshots-dir (shots machine))
                                 (capture-gifs-dir (gifs machine))
                                 (capture-videos-dir (videos machine)))
                    (capture-settings))))
    (render-script! machine "heks-capture"
                    (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                            (source-tree "heks-linux/capture")
                            (format #f
                                    "(use-modules (heks-linux capture)) ~
((@ (heks-linux capture) capture-main) (command-line) #:settings ~a)"
                                    (capture-settings-expression settings))))))

;; --- the tools it drives ------------------------------------------------

;; A recorder has to stay alive until a signal reaches it and then leave a
;; non-empty file behind, because that is the contract every caller depends on:
;; the toggle's second press finds a process to signal, and the encoder finds
;; something to read.  It is a child of the program rather than a shell's
;; background job, so the SIGINT the program sends is the one a real recorder
;; gets - the stub traps it and leaves, which is what a real one does too.
(define (recorder-body)
  (string-join
   '("echo $$ >> \"$HEKS_SPEC_LOG.pids\""
     "trap 'exit 0' INT TERM"
     "file=\"\"; prev=\"\""
     "for a in \"$@\"; do"
     "    if [ \"$prev\" = \"-f\" ]; then file=\"$a\"; fi"
     "    prev=\"$a\""
     "done"
     "[ -n \"$file\" ] && [ -z \"${EMPTY_RECORDING:-}\" ] && printf bytes > \"$file\""
     ;; A deadline, so a run killed outright cannot leave one behind.
     "deadline=$(( $(date +%s%N) / 1000000 + ${HEKS_RECORDER_LIFETIME:-60} * 1000 ))"
     "while [ $(( $(date +%s%N) / 1000000 )) -lt \"$deadline\" ]; do sleep 0.05; done")
   "\n"))

;; grim writes a PNG to the file it was given, or down its standard output when
;; the file it was given is `-'.  The options that take a value are stepped over:
;; `-o eDP-1' is the name of an output, not a place to write a picture.
(define (grim-body)
  (string-join
   '("file=\"\"; stdout=0; prev=\"\""
     "for a in \"$@\"; do"
     "    case \"$prev\" in"
     "        -o|-g) ;;"
     "        *) case \"$a\" in -) stdout=1 ;; -*) ;; *) file=\"$a\" ;; esac ;;"
     "    esac"
     "    prev=\"$a\""
     "done"
     "if [ \"$stdout\" = 1 ]; then"
     "    printf PNG"
     "elif [ -n \"$file\" ]; then"
     "    printf PNG > \"$file\""
     "fi")
   "\n"))

(define* (capture-stubs machine #:key (gifski? #t) (gifsicle? #t)
                        (gpu-recorder? #t) (satty? #t) (niri? #t)
                        (slurp "0,0 200x100"))
  "Return the stubs a case runs heks-capture against on MACHINE."
  (append
   (list
    (stub "fyi")
    (stub "wl-copy" "cat > /dev/null")
    (stub "slurp" (format #f "printf '%s\\n' '~a'" slurp))
    (stub "grim" (grim-body))
    (stub "niri"
          (if niri?
            (string-join
             (list "case \"$*\" in"
                   "    *focused-output*) printf '%s\\n' '{\"name\":\"eDP-1\"}' ;;"
                   (format #f "    *screenshot-window*) printf PNG > '~a/screen-niri.png' ;;"
                           (shots machine))
                   "esac"
                   "exit 0")
             "\n")
            "exit 1"))
    (stub "ffmpeg"
          "last=\"\""
          "for a in \"$@\"; do last=\"$a\"; done"
          "if [ \"$last\" = \"-\" ]; then"
          "    printf 'YUV4MPEG2\\n'"
          "else"
          "    printf bytes > \"$last\""
          "fi")
    (stub "ffprobe" "printf '1.000000\\n'")
    (stub "swappy"
          "out=\"\"; prev=\"\""
          "for a in \"$@\"; do"
          "    if [ \"$prev\" = \"--output\" ]; then out=\"$a\"; fi"
          "    prev=\"$a\""
          "done"
          "[ -n \"$out\" ] && printf edited > \"$out\"")
    (stub "gimp")
    (stub "magick"
          "last=\"\""
          "for a in \"$@\"; do last=\"$a\"; done"
          "printf scaled > \"$last\"")
    (stub "zenity"
          "if [ -n \"${DIALOG_ANSWERS:-}\" ] && [ -s \"$DIALOG_ANSWERS\" ]; then"
          "    head -n 1 \"$DIALOG_ANSWERS\""
          "    sed -i '1d' \"$DIALOG_ANSWERS\""
          "    exit 0"
          "fi"
          "exit 1"))
   (if satty?
     (list (stub "satty"
                 "out=\"\"; prev=\"\""
                 "for a in \"$@\"; do"
                 "    if [ \"$prev\" = \"--output-filename\" ]; then out=\"$a\"; fi"
                 "    prev=\"$a\""
                 "done"
                 "[ -n \"$out\" ] && printf annotated > \"$out\""))
     '())
   (if gifski?
     (list (stub "gifski"
                 "out=\"\"; prev=\"\""
                 "for a in \"$@\"; do"
                 "    if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi"
                 "    prev=\"$a\""
                 "done"
                 "cat > /dev/null"
                 "[ -n \"$out\" ] && printf gifbytes > \"$out\""))
     '())
   (if gifsicle?
     (list (stub "gifsicle"
                 "out=\"\"; prev=\"\""
                 "for a in \"$@\"; do"
                 "    if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi"
                 "    prev=\"$a\""
                 "done"
                 "[ -n \"$out\" ] && printf optbytes > \"$out\""))
     '())
   (if gpu-recorder?
     (list (stub "wl-screenrec" (recorder-body)))
     '())
   (list (stub "wf-recorder" (recorder-body)))))

(define* (run machine arguments #:key (gifski? #t) (gifsicle? #t)
              (gpu-recorder? #t) (satty? #t) (niri? #t)
              (slurp "0,0 200x100") (env '()) (without '()))
  "Run heks-capture on MACHINE with ARGUMENTS.

Answers @code{(@var{status} @var{calls} @var{output})}: the exit status, the calls
the stubs recorded, and everything the program printed."
  (let ((result (machine-run machine (program machine) arguments
                             #:stubs (capture-stubs machine
                                                    #:gifski? gifski?
                                                    #:gifsicle? gifsicle?
                                                    #:gpu-recorder? gpu-recorder?
                                                    #:satty? satty?
                                                    #:niri? niri?
                                                    #:slurp slurp)
                             #:env env
                             #:without without)))
    (values (car result) (machine-calls machine) (cdr result))))

;; --- the geometry a recorder can encode ---------------------------------

(define (geometry-suite)
  (suite "The geometry a recorder can encode"
    #:concurrent? #f
    (test "An Odd Region Is Rounded Down To What H.264 Takes"
      ;; A 101-pixel-wide region makes the encoder fail with a message about
      ;; alignment rather than about the region somebody selected.
      (assert-equal #:expect "10,10 100x98"
        #:got (capture-even-geometry "10,10 101x99")
        #:name "the position is kept and the size is made even")
      (assert-equal #:expect "100x98"
        #:got (capture-even-geometry "101x99")
        #:name "a size with no position is still a region")
      (assert-equal #:expect "0,0 2x2"
        #:got (capture-even-geometry "0,0 2x2")
        #:name "an even region is left alone"))
    (test "A Region Too Small To Encode Is Refused"
      (assert-equal #:expect #f #:got (capture-even-geometry "0,0 1x1")
        #:name "one pixel is not a picture")
      (assert-equal #:expect #f #:got (capture-even-geometry "garbage")
        #:name "and neither is nothing at all")
      (assert-equal #:expect #f #:got (capture-even-geometry "")
        #:name "an empty selection is not a region"))))

;; --- the filters --------------------------------------------------------

(define (filter-suite)
  (suite "The filters"
    #:concurrent? #f
    (test "A Crop Is Rewritten For The Encoder That Takes It"
      ;; gifsicle writes a crop as X,Y+WxH and ffmpeg wants crop=W:H:X:Y: an edit
      ;; that can be done either way is one word's difference in the two command
      ;; lines, and a crop that is not four numbers is refused.
      (assert-equal #:expect "crop=100:50:10:20"
        #:got (capture-crop-filter "10,20+100x50")
        #:name "the four numbers change places")
      (assert-equal #:expect #f #:got (capture-crop-filter "10,20")
        #:name "a crop ffmpeg could not parse is refused"))
    (test "A GIF Edit Is A Chain Of Filters"
      (assert-equal #:expect "fps=20"
        #:got (capture-gif-edit-chain '())
        #:name "an edit with nothing to do still sets the frame rate")
      (assert-equal #:expect "fps=20,crop=100:50:10:20,setpts=PTS/2"
        #:got (capture-gif-edit-chain '(("--speed" . "2")
                                        ("--crop" . "10,20+100x50")))
        #:name "a crop comes before a speed change")
      (assert-equal
        #:expect "fps=20,hue=h=90:s=1.4,eq=brightness=0.1:contrast=1.1,reverse"
        #:got (capture-gif-edit-chain '(("--hue" . "90")
                                        ("--saturation" . "1.4")
                                        ("--brightness" . "0.1")
                                        ("--contrast" . "1.1")
                                        ("--reverse" . #t)))
        #:name "hue, brightness and reverse all reach the chain")
      (assert-equal #:expect "fps=12,scale=640:-1:flags=lanczos"
        #:got (capture-gif-edit-chain '(("--fps" . "12") ("--width" . "640")))
        #:name "a width scales with the scaler text needs"))))

(define (duration-suite)
  (suite "What a recording is"
    #:concurrent? #f
    (test "A Duration Under A Tenth Of A Second Is A Header"
      ;; A SIGTERM during the trailer flush leaves a 48-byte header that passes a
      ;; size test; ffprobe reports it as a duration under a tenth of a second.
      (assert-true (capture-duration-playable? "1.000000")
        #:name "a second of video is a recording")
      (assert-true (capture-duration-playable? "0.500000")
        #:name "and so is half of one")
      (assert-true (not (capture-duration-playable? "0.083333"))
        #:name "a trailer on its own is not")
      (assert-true (not (capture-duration-playable? "N/A"))
        #:name "and neither is a duration ffprobe could not read"))))

;; --- the recorders ------------------------------------------------------

(define (recorder-suite)
  (suite "The recorders"
    #:concurrent? #f
    (test "The GPU Recorder Is Taken When It Is There"
      (assert-equal #:expect 'wl-screenrec #:got (capture-recorder "auto" #t)
        #:name "auto takes the GPU path")
      (assert-equal #:expect 'wf-recorder #:got (capture-recorder "auto" #f)
        #:name "and falls back when it is not installed")
      (assert-equal #:expect 'wf-recorder #:got (capture-recorder "wf-recorder" #t)
        #:name "the fallback can be asked for by name")
      (assert-equal #:expect #f #:got (capture-recorder "nonsense" #t)
        #:name "a name nobody knows is refused rather than guessed at"))
    (test "Each Recorder Is Told What It Needs"
      (assert-equal #:expect '("--codec" "avc" "--framerate" "60")
        #:got (capture-video-flags #:recorder 'wl-screenrec)
        #:name "wl-screenrec takes the codec and the frame rate")
      (let ((flags (capture-video-flags #:recorder 'wf-recorder)))
        (assert-true (member-of? "-c" flags)
          #:name "wf-recorder is told the encoder")
        (assert-true (member-of? "libx264" flags)
          #:name "by the name ffmpeg knows it by")
        (assert-true (member-of? "profile=main" flags)
          #:name "and the profile the system's decoder needs"))
      (assert-true
        (not (member-of? "profile=main"
                         (capture-video-flags #:recorder 'wf-recorder
                                              #:codec 'hevc)))
        #:name "HEVC gets no H.264 profile it would reject"))
    (test "A Recording Says Where It Records"
      (let ((region (capture-recorder-argv #:file "/tmp/a.mp4"
                                           #:geometry "0,0 10x10"))
            (output (capture-recorder-argv #:file "/tmp/a.mp4"
                                           #:output "eDP-1"))
            (whole (capture-recorder-argv #:file "/tmp/a.mp4")))
        (assert-equal #:expect '("-g" "0,0 10x10") #:got (take-right region 2)
          #:name "a region is a geometry")
        (assert-equal #:expect '("-o" "eDP-1") #:got (take-right output 2)
          #:name "a screen is an output")
        (assert-true (not (argument? (list whole) "-g"))
          #:name "and no screen at all is every screen")))))

;; --- the encoders -------------------------------------------------------

(define (encoder-suite)
  (suite "The encoders"
    #:concurrent? #f
    (test "The Two Presets Are Two Settings"
      (assert-equal #:expect 12 #:got (assoc-ref (capture-gif-preset 'low) 'fps)
        #:name "the small preset cuts the frame rate")
      (assert-equal #:expect "fps=12,scale=640:-1:flags=lanczos"
        #:got (assoc-ref (capture-gif-preset 'low) 'filter)
        #:name "and the width")
      (assert-equal #:expect 0 #:got (assoc-ref (capture-gif-preset 'high) 'lossy)
        #:name "the full preset loses nothing")
      (assert-equal #:expect 80 #:got (assoc-ref (capture-gif-preset 'low) 'lossy)
        #:name "the small one lets gifsicle throw detail away"))
    (test "gifski Is Told Not To Shrink The Frames"
      ;; gifski halves anything wider than about 800x600 unless it is told a
      ;; ceiling, which is how a full-size GIF of a 2256-pixel desktop arrived
      ;; 640 pixels wide.
      (let ((argv (capture-gifski-argv "/tmp/a.gif")))
        (assert-true (member-of? "--width" argv)
          #:name "the ceiling is named")
        (assert-true (member-of? "16384" argv)
          #:name "and it is above every desktop")
        (assert-equal #:expect '("-o" "/tmp/a.gif" "-") #:got (take-right argv 3)
          #:name "gifski reads y4m on its stdin and writes the file")))))

;; --- the program itself -------------------------------------------------

;; The launcher's own selection variables, for a case that does not want a slurp
;; on the screen: FILE is where the answer would land and PID the process that
;; writes it.  A pid of 0 is one /proc never has, which is a slurp that has gone.
(define (with-selection-file file pid thunk)
  "Call THUNK with the launcher's selection variables pointed at FILE and PID."
  (let ((before-file (getenv "CAPTURE_SELECTION_FILE"))
        (before-pid (getenv "CAPTURE_SELECTION_PID"))
        (before-geometry (getenv "CAPTURE_GEOMETRY")))
    (dynamic-wind
      (lambda ()
        (setenv "CAPTURE_SELECTION_FILE" (or file ""))
        (setenv "CAPTURE_SELECTION_PID" (or pid ""))
        (setenv "CAPTURE_GEOMETRY" ""))
      thunk
      (lambda ()
        (setenv "CAPTURE_SELECTION_FILE" (or before-file ""))
        (setenv "CAPTURE_SELECTION_PID" (or before-pid ""))
        (setenv "CAPTURE_GEOMETRY" (or before-geometry ""))))))

(define (program-suite)
  (suite "The program"
    #:concurrent? #f
    (test "The Overlay Starts Before The Interpreter Does"
      (let* ((text (capture-script))
             (slurp (string-contains text "slurp >\"$selection\""))
             (guile (string-contains text "guile --no-auto-compile")))
        (assert-true (holds? text "CAPTURE_SELECTION_FILE")
          #:name "the launcher tells the program where the answer will land")
        (assert-true (and slurp guile (< slurp guile))
          #:name "and it starts slurp before the interpreter, so the crosshair
is not waiting on the module graph")))
    (test "A Selection The Launcher Asked For Is Not Asked Again"
      (let ((file (format #f "/tmp/heks-selection-spec-~a" (getpid))))
        (dynamic-wind
          (lambda ()
            (when (file-exists? file) (delete-file file)))
          (lambda ()
            (call-with-output-file file
                                   (lambda (port) (display "10x10+5+5\n" port)))
            (with-selection-file file "0"
                                 (lambda ()
                                   (assert-equal #:expect "10x10+5+5"
                                     #:got (capture-select-geometry)
                                     #:name "the answer slurp wrote is the region"))))
          (lambda ()
            (when (file-exists? file) (delete-file file))))))
    (test "A Cancelled Selection Is Not Asked Again Either"
      (let ((file (format #f "/tmp/heks-selection-cancel-~a" (getpid))))
        (dynamic-wind
          (lambda ()
            (when (file-exists? file) (delete-file file)))
          (lambda ()
            (call-with-output-file file (lambda (port) (display "" port)))
            (let ((answer (with-selection-file file "0"
                                               (lambda () (capture-select-geometry)))))
              (assert-equal #:expect #f #:got answer
                #:name "an empty file and a gone slurp is nothing selected")))
          (lambda ()
            (when (file-exists? file) (delete-file file))))))
    (test "The Launcher Finds An Interpreter And Carries The Settings"
      (let ((text (parameterize ((capture-screenshots-dir "/tmp/shots"))
                    (capture-script))))
        (assert-true (string-prefix? "#!/usr/bin/env bash" text)
          #:name "it is the launcher every other program of this tree wears")
        (assert-true (holds? text "heks-linux capture")
          #:name "it names the module it runs")
        (assert-true
          (holds? text "screenshots-dir . \"/tmp/shots\"")
          #:name "and carries the settings this machine was rendered with")))
    (test "A Setting The Launcher Does Not Carry Keeps Its Default"
      ;; A launcher written by an older renderer has fewer keys than this module
      ;; reads, and a machine that runs it should not fail on the difference.
      (assert-equal #:expect 60 #:got (capture-setting '() 'video-fps 60)
        #:name "a missing key is the default")
      (assert-equal #:expect 30 #:got (capture-setting '((video-fps . 30))
                                                       'video-fps 60)
        #:name "and a key that travelled is what travelled"))
    (test "An Unknown Verb Is A Usage Error"
      (let ((machine (scratch "program-unknown")))
        (let-values (((status _ output) (run machine '("nonsense"))))
          (assert-equal #:expect 2 #:got status
            #:name "an unknown verb exits 2")
          (assert-true (holds? output "heks-capture shot")
            #:name "and is told what the verbs are"))))
    (test "A Command Line Is Read As Options And Words"
      (assert-equal #:expect '(("region") ("--geometry" . "0,0 10x10"))
        #:got (capture-arguments "shot" '("region" "--geometry" "0,0 10x10")
                                 #:valued '("--geometry"))
        #:name "an option that takes a value takes the next word")
      (assert-equal #:expect '(("region") ("--low" . #t))
        #:got (capture-arguments "gif" '("region" "--low") #:flags '("--low"))
        #:name "and a flag takes none"))))

;; --- screenshots --------------------------------------------------------

(define (screenshot-suite)
  (suite "Screenshots"
    #:concurrent? #f
    (test "An Output Is Captured By Grim And Copied"
      ;; The compositor is asked one question, not two: the list of outputs is
      ;; the answer only when the focused one has none, and asking for both on
      ;; every capture was a round trip - and the slower of the two - for an
      ;; answer nobody read.
      (let ((machine (scratch "shot-output")))
        (let-values (((status calls _) (run machine '("shot" "output"))))
          (assert-equal #:expect 0 #:got status
            #:name "the shot succeeds")
          (assert-equal #:expect 1
            #:got (length (filter (lambda (call) (equal? (car call) "niri"))
                                  calls))
            #:name "the compositor is asked once")
          (assert-true (called-with? calls "niri" "msg" "--json"
                                     "focused-output")
            #:name "and it is the focused output it is asked for")
          (assert-true (called-with? calls "grim" "-o" "eDP-1")
            #:name "grim is given the focused output")
          (assert-true (called-with? calls "wl-copy" "--type" "image/png")
            #:name "the picture is copied to the clipboard")
          (assert-true (called-with? calls "fyi" "-i" "camera-photo-symbolic"
                                     "-u" "normal" "-a" "Capture"
                                     "Screenshot saved")
            #:name "and the person is told where it went")
          (assert-equal #:expect 1 #:got (length (files machine "shots" ".png"))
            #:name "a PNG lands in the screenshots directory"))))
    (test "A Region Is What Slurp Answered"
      (let ((machine (scratch "shot-region")))
        (let-values (((status calls _) (run machine '("shot" "region")
                                            #:slurp "0,0 200x100")))
          (assert-equal #:expect 0 #:got status
            #:name "the shot succeeds")
          (assert-true (called-with? calls "grim" "-g" "0,0 200x100")
            #:name "the geometry slurp answered is what grim is given"))))
    (test "A Cancelled Selection Captures Nothing"
      ;; Escape in slurp is not a failure: the key was pressed and the selection
      ;; was abandoned, which is an answer and not an error.
      (let ((machine (scratch "shot-cancelled")))
        (let-values (((status calls _) (run machine '("shot" "region")
                                            #:slurp "")))
          (assert-equal #:expect 0 #:got status
            #:name "a cancelled selection is not an error")
          (assert-true (not (called? calls "grim"))
            #:name "nothing is captured")
          (assert-true (called-with? calls "fyi" "-i" "camera-photo-symbolic"
                                     "-u" "low" "-a" "Capture" "Capture"
                                     "nothing selected")
            #:name "and the key says so"))))
    (test "A Clipboard-Only Shot Writes No File"
      (let ((machine (scratch "shot-clipboard")))
        (let-values (((status calls _)
                      (run machine '("shot" "region" "--clipboard"))))
          (assert-equal #:expect 0 #:got status
            #:name "the shot succeeds")
          (assert-true (called-with? calls "grim" "-g" "0,0 200x100" "-")
            #:name "grim writes down its standard output instead")
          (assert-equal #:expect '() #:got (files machine "shots" ".png")
            #:name "nothing is written to the screenshots directory"))))
    (test "A Compositor With No IPC Still Captures"
      ;; niri answers no question under LabWC, and grim takes every screen when
      ;; it is given no output - which is the picture somebody meant.
      (let ((machine (scratch "shot-no-niri")))
        (let-values (((status calls _) (run machine '("shot" "output")
                                            #:niri? #f)))
          (assert-equal #:expect 0 #:got status
            #:name "the shot succeeds without a compositor to ask")
          (assert-true (called? calls "grim")
            #:name "and grim takes the whole screen")
          (assert-true (not (argument? calls "-o"))
            #:name "with no empty -o handed to it"))))
    (test "A Window Is Captured By The Compositor"
      (let ((machine (scratch "shot-window")))
        (let-values (((status calls _) (run machine '("shot" "window"))))
          (assert-equal #:expect 0 #:got status
            #:name "the shot succeeds")
          (assert-true (called-with? calls "niri" "msg" "action"
                                     "screenshot-window")
            #:name "niri's own action takes the picture")
          (assert-true (not (called? calls "grim"))
            #:name "grim is not asked for a window it cannot see")
          (assert-true (called-with? calls "wl-copy" "--type" "image/png")
            #:name "the file niri wrote is the one that is copied"))))
    (test "Annotation Runs Only When It Is Asked For"
      (let ((machine (scratch "shot-annotate")))
        (run machine '("shot" "output"))
        (assert-true (not (called? (machine-calls machine) "satty"))
          #:name "a plain screenshot does not open an editor")
        (let-values (((status calls _)
                      (run machine '("shot" "output" "--annotate"))))
          (assert-equal #:expect 0 #:got status
            #:name "an annotated one succeeds")
          (assert-true (called-with? calls "satty" "--filename")
            #:name "--annotate hands the picture to the annotator"))))))

;; --- video --------------------------------------------------------------

(define (video-suite)
  (suite "Video"
    #:concurrent? #f
    (test "The GPU Recorder Records The Focused Output"
      (let ((machine (scratch "video-gpu")))
        (let-values (((status calls _) (run machine '("video" "output"))))
          (assert-equal #:expect 0 #:got status
            #:name "the recording starts")
          (assert-true (called-with? calls "wl-screenrec" "-f")
            #:name "wl-screenrec is the recorder")
          (assert-true (argument? calls "avc")
            #:name "the codec is named the way wl-screenrec spells it")
          (assert-true (argument? calls "60")
            #:name "and the frame rate the launcher configured")
          (assert-true (argument? calls "eDP-1")
            #:name "the focused output is what gets recorded"))
        (let ((file (read-file (state-file machine "video-output" ".file"))))
          (let-values (((status calls _) (run machine '("video" "output"))))
            (assert-equal #:expect 0 #:got status
              #:name "the second press stops the recording")
            (assert-true (called-with? calls "fyi" "-i" "media-record-symbolic"
                                       "-u" "normal" "-a" "Capture"
                                       "Recording saved")
              #:name "the person is told where it went")
            (assert-true (called? calls "wl-copy")
              #:name "and the path is on the clipboard"))
          (assert-true (and (> (string-length file) 0)
                         (> (stat:size (stat file)) 0))
            #:name "the recording is a non-empty file")
          (assert-true
            (not (file-exists? (state-file machine "video-output" ".pid")))
            #:name "the pid file is gone once it stopped"))))
    (test "wf-recorder Is The Fallback"
      (let ((machine (scratch "video-wf")))
        (let-values (((status calls _)
                      (run machine '("video" "output")
                           #:env '("CAPTURE_RECORDER=wf-recorder"))))
          (assert-equal #:expect 0 #:got status
            #:name "the recording starts")
          (assert-true (called-with? calls "wf-recorder" "-f")
            #:name "CAPTURE_RECORDER names the recorder")
          (assert-true (argument? calls "libx264")
            #:name "it is told the encoder explicitly")
          (assert-true (argument? calls "profile=main")
            #:name "and the profile the system's decoder needs"))))
    (test "A Region Recording Is Rounded To Even Pixels"
      (let ((machine (scratch "video-region")))
        (let-values (((status calls _)
                      (run machine '("video" "region")
                           #:env '("CAPTURE_GEOMETRY=10,10 101x99"))))
          (assert-equal #:expect 0 #:got status
            #:name "the recording starts")
          (assert-true (argument? calls "10,10 100x98")
            #:name "an odd region is cut to what H.264 can encode"))))
    (test "A Window Is Refused With A Reason"
      (let ((machine (scratch "video-window")))
        (let-values (((status _ output) (run machine '("video" "window"))))
          (assert-equal #:expect 1 #:got status
            #:name "there is nothing to record a window with")
          (assert-true (holds? output "portal recorder such as OBS")
            #:name "the refusal names the tool that could do it"))))
    (test "The Timer Stops A Recording Nobody Stopped"
      ;; `--seconds' leaves a child behind: the program returns, and the
      ;; recording it started ends when the child comes round.
      (let ((machine (scratch "video-timer")))
        (let-values (((status _calls _output)
                      (run machine '("video" "output" "--seconds" "1"))))
          (assert-equal #:expect 0 #:got status
            #:name "the recording starts and the program returns"))
        (assert-true
          (let wait ((tries 0))
            (cond
              [(not (file-exists? (state-file machine "video-output" ".pid"))) #t]
              [(>= tries 100) #f]
              [else (usleep 100000) (wait (+ tries 1))]))
          #:name "and the timer stopped it without a keypress")))))

;; --- what a press costs -------------------------------------------------

(define (impossible-pid)
  "Return a pid no process can have, from the kernel's own limit."
  (let ((limit (string->number
                (string-trim-both
                 (call-with-input-file "/proc/sys/kernel/pid_max"
                                       get-string-all)
                 #\newline))))
    (+ limit 1)))

(define (settle-suite)
  (suite "A Recorder Is Watched, Not Waited For"
    #:concurrent? #f
    (test "A Recorder That Is Recording Is Answered At Once"
      ;; The wait used to be a flat four-tenths of a second, on the way in of
      ;; every recording and of every failed one.  It is a question asked every
      ;; twenty-five milliseconds now, so a recorder that is up is a recording
      ;; that says so, and one that died says so sooner.
      (let ((machine (scratch "settle-alive")))
        (let-values (((status _calls _output)
                      (run machine '("video" "output"))))
          (assert-equal #:expect 0 #:got status
            #:name "a recording that started is a recording that started")))
      (assert-true (capture-settle-recorder (getpid))
        #:name "a process that is alive settles as one")
      (assert-true (not (capture-settle-recorder (impossible-pid)))
        #:name "and a pid nobody answers for is a recorder that never started"))))

;; --- GIFs ---------------------------------------------------------------

(define (gif-suite)
  (suite "GIFs"
    #:concurrent? #f
    (test "A High-Quality GIF Goes Through gifski"
      (let ((machine (scratch "gif-high")))
        (let-values (((status _calls _output) (run machine '("gif" "output"))))
          (assert-equal #:expect 0 #:got status
            #:name "the recording starts"))
        (let-values (((status calls _) (run machine '("gif" "output"))))
          (assert-equal #:expect 0 #:got status
            #:name "the second press converts it")
          (assert-true (argument? calls "fps=20")
            #:name "twenty frames a second")
          (assert-true (called-with? calls "gifski" "--fps" "20"
                                     "--quality" "90")
            #:name "gifski is given the frame rate and the quality")
          (assert-true (argument? calls "16384")
            #:name "and is told not to shrink the frames")
          (assert-equal #:expect 1 #:got (length (files machine "gifs" ".gif"))
            #:name "a GIF lands in the GIFs directory")
          (assert-true (called-with? calls "wl-copy" "--type" "image/gif")
            #:name "and is copied to the clipboard"))))
    (test "The Low Preset Cuts The Size"
      (let ((machine (scratch "gif-low")))
        (let ((source (write-file! (machine-path machine "sample.mp4")
                                   "bytes")))
          (let-values (((status calls _)
                        (run machine (list "gif-from" source "--low"))))
            (assert-equal #:expect 0 #:got status
              #:name "the conversion succeeds")
            (assert-true
              (argument? calls "fps=12,scale=640:-1:flags=lanczos")
              #:name "twelve frames a second, six hundred and forty wide")
            (assert-true (argument? calls "--lossy=80")
              #:name "gifsicle is allowed to lose what nobody will see")
            (assert-equal #:expect 1 #:got (length (files machine "gifs" ".gif"))
              #:name "a GIF is written")))))
    (test "Without gifski The Palette Path Runs"
      (let ((machine (scratch "gif-fallback")))
        (let ((source (write-file! (machine-path machine "sample.mp4")
                                   "bytes")))
          (let-values (((status calls _)
                        (run machine (list "gif-from" source "--low")
                             #:gifski? #f #:without '("gifski")
                             #:env '("CAPTURE_GIF_ENCODER=ffmpeg"))))
            (assert-equal #:expect 0 #:got status
              #:name "the conversion succeeds")
            (assert-true
              (argument? calls
                         (string-append
                          "fps=12,scale=640:-1:flags=lanczos,"
                          "palettegen=max_colors=128:stats_mode=diff"))
              #:name "the small palette is built from the recording")
            (assert-true
              (argument? calls
                         (string-append
                          "fps=12,scale=640:-1:flags=lanczos[x];[x][1:v]"
                          "paletteuse=dither=sierra2_4a:diff_mode=rectangle"))
              #:name "and the frames are mapped through it")))))
    (test "gif-from Answers With The Path Alone"
      ;; gif-from's caller reads its stdout to learn where the GIF went, so a
      ;; frame counter or a log line mixed into that answer is a path that does
      ;; not exist.
      (let ((machine (scratch "gif-from-answer")))
        (let ((source (write-file! (machine-path machine "sample.mp4")
                                   "bytes")))
          (let-values (((status _ output) (run machine (list "gif-from" source))))
            (assert-equal #:expect 0 #:got status
              #:name "the conversion succeeds")
            (let ((answer (last (printed output))))
              (assert-true (and answer (string-suffix? ".gif" answer))
                #:name "the answer is the path of a GIF")
              (assert-true (and answer (file-exists? answer))
                #:name "and the path names the GIF that was written"))))))
    (test "A Recording Without Content Is Not Encoded"
      (let ((machine (scratch "gif-empty")))
        (let ((source (write-file! (machine-path machine "empty.mp4") "")))
          (let-values (((status calls _) (run machine (list "gif-from" source))))
            (assert-equal #:expect 1 #:got status
              #:name "an empty recording fails")
            (assert-true (not (called? calls "gifski"))
              #:name "no encoder is started for nothing")))))))

;; --- toggles ------------------------------------------------------------

(define (toggle-suite)
  (suite "Toggles"
    #:concurrent? #f
    (test "Status Reports What Is Recording"
      (let ((machine (scratch "toggle-status")))
        (run machine '("gif" "output"))
        (let-values (((status _ output) (run machine '("status"))))
          (assert-equal #:expect 0 #:got status
            #:name "status exits successfully")
          (assert-true (holds? output "gif-high-output")
            #:name "the GIF recording is named"))
        (assert-true (file-exists? (state-file machine "gif-high-output" ".pid"))
          #:name "and is on record where the next press looks")))
    (test "Stop Stops Everything That Started"
      (let ((machine (scratch "toggle-stop")))
        (run machine '("video" "output"))
        (run machine '("gif" "output" "--low"))
        (let-values (((status _calls _output) (run machine '("stop"))))
          (assert-equal #:expect 0 #:got status
            #:name "stop exits successfully")
          (assert-true
            (not (file-exists? (state-file machine "video-output" ".pid")))
            #:name "the video recording is stopped")
          (assert-true
            (not (file-exists? (state-file machine "gif-low-output" ".pid")))
            #:name "the low GIF recording is stopped"))))
    (test "Two Qualities Are Two Recordings"
      ;; Pressing the low key twice must stop the low recording, and the high
      ;; one must not notice.
      (let ((machine (scratch "toggle-presets")))
        (run machine '("gif" "output" "--low"))
        (let-values (((status _calls _output) (run machine '("gif" "output"))))
          (assert-equal #:expect 0 #:got status
            #:name "the high recording starts while the low one runs")
          (assert-true
            (file-exists? (state-file machine "gif-low-output" ".pid"))
            #:name "the low recording is untouched")
          (assert-true
            (file-exists? (state-file machine "gif-high-output" ".pid"))
            #:name "and the high one is its own recording"))))))

;; --- editing ------------------------------------------------------------

(define (editing-suite)
  (suite "Editing"
    #:concurrent? #f
    (test "A GIF Is Cropped And Resized Without Re-encoding"
      (let ((machine (scratch "edit-structural")))
        (let ((source (write-file! (machine-path machine "sample.gif") "gif")))
          (let-values (((status calls _)
                        (run machine (list "gif-edit" source
                                           "--crop" "10,10+100x100"
                                           "--width" "320"
                                           "--colors" "64"
                                           "--lossy" "80"))))
            (assert-equal #:expect 0 #:got status
              #:name "the edit succeeds")
            (assert-true (called-with? calls "gifsicle" "-O3" "--careful"
                                       "--crop" "10,10+100x100"
                                       "--resize-width" "320"
                                       "--colors" "64" "--lossy=80")
              #:name "gifsicle is given the crop, the width, the palette and the loss")
            (assert-true (not (called? calls "ffmpeg"))
              #:name "no frame is decoded for a structural edit")
            (assert-true
              (file-exists?
               (format #f "~a-edit.gif" (string-drop-right source 4)))
              #:name "the edited GIF is a new file beside the original")))))
    (test "Speed And Hue Go Through ffmpeg"
      (let ((machine (scratch "edit-pixels")))
        (let ((source (write-file! (machine-path machine "sample.gif") "gif")))
          (let-values (((status calls _)
                        (run machine (list "gif-edit" source "--speed" "2"))))
            (assert-equal #:expect 0 #:got status
              #:name "the edit succeeds")
            (assert-true (argument? calls "fps=20,setpts=PTS/2")
              #:name "the speed filter doubles the pace"))
          (let-values (((status calls _)
                        (run machine (list "gif-edit" source
                                           "--hue" "90" "--saturation" "1.4"))))
            (assert-equal #:expect 0 #:got status
              #:name "the hue edit succeeds")
            (assert-true (argument? calls "fps=20,hue=h=90:s=1.4")
              #:name "hue and saturation reach the filter")))))
    (test "A Second Edit Keeps The First"
      (let ((machine (scratch "edit-twice")))
        (let ((source (write-file! (machine-path machine "sample.gif") "gif")))
          (run machine (list "gif-edit" source "--colors" "32"))
          (let-values (((status _calls _output)
                        (run machine (list "gif-edit" source "--colors" "16"))))
            (assert-equal #:expect 0 #:got status
              #:name "both edits succeed")
            (assert-true
              (file-exists?
               (format #f "~a-edit.gif" (string-drop-right source 4)))
              #:name "the first edit is still there")
            (assert-true
              (file-exists?
               (format #f "~a-edit-2.gif" (string-drop-right source 4)))
              #:name "and the second gets a name of its own")))))
    (test "A GIF Is Cut By Time"
      (let ((machine (scratch "edit-cut")))
        (let ((source (write-file! (machine-path machine "sample.gif") "gif")))
          (let-values (((status calls _)
                        (run machine (list "gif-edit" source
                                           "--start" "1" "--duration" "2"))))
            (assert-equal #:expect 0 #:got status
              #:name "the edit succeeds")
            (assert-true (called-with? calls "ffmpeg" "-nostdin" "-loglevel"
                                       "error" "-ss" "1" "-t" "2")
              #:name "the cut is a start and a length before the input")))))
    (test "A Screenshot Is Annotated Into A New File"
      (let* ((machine (scratch "annotate"))
             (shot (write-file! (machine-path machine "shots/screen-test.png")
                                "png")))
        (let-values (((status calls _) (run machine (list "annotate" shot))))
          (assert-equal #:expect 0 #:got status
            #:name "the editor runs and returns")
          (assert-true
            (called-with? calls "satty" "--filename" shot
                          "--output-filename"
                          (format #f "~a-annotated.png"
                                  (string-drop-right shot 4)))
            #:name "satty is given the file and where to write")
          (assert-true (called-with? calls "wl-copy" "--type" "image/png")
            #:name "the annotation is copied to the clipboard")
          (assert-equal #:expect "png" #:got (read-file shot)
            #:name "the original screenshot is untouched"))))
    (test "Without satty swappy Is Used"
      (let ((machine (scratch "annotate-swappy")))
        (let ((shot (write-file! (machine-path machine "shots/screen-test.png")
                                 "png")))
          (let-values (((status calls _)
                        (run machine (list "annotate" shot)
                             #:satty? #f #:without '("satty"))))
            (assert-equal #:expect 0 #:got status
              #:name "the fallback editor runs")
            (assert-true (called-with? calls "swappy" "--file")
              #:name "swappy is asked for the same file")))))
    (test "The Doctor Names What Is Missing"
      ;; The doctor answers on standard output, and no notifier is part of it: a
      ;; machine being told what to install is being told, not announced.
      (let ((machine (scratch "doctor")))
        (let-values (((status calls output) (run machine '("doctor"))))
          (assert-equal #:expect 0 #:got status
            #:name "a complete machine passes")
          (assert-true (holds? output (G_ "every capture tool is installed"))
            #:name "and is told so")
          (assert-true (not (called? calls "fyi"))
            #:name "a printed answer is not a notification"))
        (let-values (((status _ output)
                      (run (scratch "doctor-gap") '("doctor")
                           #:gifsicle? #f #:without '("gifsicle"))))
          (assert-equal #:expect 1 #:got status
            #:name "a gap is a failure")
          (assert-true (holds? output "missing: gifsicle")
            #:name "the missing tool is named")
          (assert-true (holds? output "maak install-xbps")
            #:name "and where to install it from"))))
    (test "The Capture Menu Asks What And How Much"
      (let* ((machine (scratch "choose"))
             (answers (write-file! (machine-path machine "answers")
                                   "Screenshot\nRegion\n")))
        (let-values (((status calls _)
                      (run machine '("choose")
                           #:env (list (format #f "DIALOG_ANSWERS=~a"
                                               answers)))))
          (assert-equal #:expect 0 #:got status
            #:name "the two questions are answered")
          (assert-true (called-with? calls "zenity" "--list" "--hide-header")
            #:name "a dialog asks the question")
          (assert-true (argument? calls "--text=Capture")
            #:name "it asks what to take")
          (assert-true (argument? calls "--text=How much?")
            #:name "and how much of the screen")
          (assert-true (called-with? calls "grim" "-g" "0,0 200x100")
            #:name "the region it selected is what gets captured"))))
    (test "A Dismissed Menu Is Not An Error"
      (let ((machine (scratch "choose-cancel")))
        (let-values (((status calls _) (run machine '("choose"))))
          (assert-equal #:expect 0 #:got status
            #:name "a dismissed menu is not an error")
          (assert-true (not (called? calls "grim"))
            #:name "and nothing was captured"))))
    (test "The Studio Menu Cancels Quietly"
      (let ((machine (scratch "studio")))
        (let-values (((status calls _) (run machine '("studio"))))
          (assert-equal #:expect 0 #:got status
            #:name "dismissing the menu is not an error")
          (assert-true (called-with? calls "zenity" "--list")
            #:name "the dialog asked the question"))))))

;; --- reaping what the cases started -------------------------------------

(define (stop-stub-recorders machine)
  "Kill the recorders a case started on MACHINE.

A recording a case left running would outlive the suite, and the stub's own
deadline is the second line of defence: this is the first."
  (let ((pids (format #f "~a.pids" (machine-log machine))))
    (for-each (lambda (pid)
                (and (string->number pid)
                  (catch #t
                         (lambda () (kill (string->number pid) SIGTERM))
                         (lambda arguments #f))))
              (string-split (read-file pids) #\newline))))

(define (spec)
  "Run the suites, and reap the recorders they started however the run ends.

@code{veritas-run} exits on the first erroring case, so the sweep has to run on
the way out of an @code{exit} too - which is what @code{dynamic-wind} is for."
  (dynamic-wind
    (lambda () #t)
    (lambda ()
      ;; Sequential: every case renders a launcher, and a launcher carries the
      ;; settings of the process that rendered it - `capture-settings' reads
      ;; parameters, which are not fiber-local, so two cases at once can each
      ;; carry the other's directories.
      (veritas-run #:concurrent? #f
        (geometry-suite)
        (filter-suite)
        (duration-suite)
        (recorder-suite)
        (encoder-suite)
        (program-suite)
        (screenshot-suite)
        (video-suite)
        (settle-suite)
        (gif-suite)
        (toggle-suite)
        (editing-suite)))
    (lambda ()
      (for-each (lambda (machine)
                  (stop-stub-recorders machine)
                  (catch #t
                         (lambda ()
                           (machine-run machine (program machine) '("stop")))
                         (lambda arguments #f)))
                visited-machines))))
