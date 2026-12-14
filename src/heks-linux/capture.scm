;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Everything this desktop does with the screen's pixels: a screenshot of a
;; region, an output or a window; a GIF of a region or an output, at full size or
;; cut down small enough to paste into a chat; a video recording of either; and
;; the handful of edits worth a keypress.
;;
;; One program, @file{heks-capture}, and one binding per verb.  A second program
;; per feature is how the old region-GIF recorder ended up with its own copy of
;; the geometry parsing, its own notification strings and its own idea of where
;; files go.
;;
;; The program was about a thousand lines of rendered shell - twelve verbs, a
;; @command{printf} per row, and a @command{case} per verb - and the only test
;; that could reach it ran the generated text against stubs.  It is a module now,
;; and the parts a machine is awkward to ask are functions: the geometry H.264 can
;; encode, the flags each recorder is given, the filter a preset encodes with, the
;; frame rate a duration means, and the sentence a missing tool prints.  A case
;; asserts those directly; the verbs are argument vectors a case can read.
;;
;; Two verbs were dead in the script and are real here: @code{--hevc} set a
;; variable nothing read, and @code{capture-video-fps} was exported and never
;; handed to a recorder.  A flag that does nothing is worse than no flag, so both
;; reach the recorder's argument vector now.
;;
;; Three decisions are worth stating, because they are what make the result fast
;; and trustworthy rather than merely working:
;;
;; - The recorder is @code{wl-screenrec} when it is installed.  It copies dma-buf
;;   frames and lets the GPU convert and encode them, so a recording costs a
;;   couple of percent of a core instead of the five hundred percent
;;   @code{wf-recorder}'s software path measured in its own benchmarks.  When it
;;   is absent the program falls back to @code{wf-recorder} with the flags this
;;   repository has always used, rather than failing.
;;
;; - A window is captured by the compositor, not by @code{grim}.  Neither
;;   @code{wlr-screencopy} nor @code{ext-image-copy-capture} gives a client a
;;   toplevel source yet, so @code{niri msg action screenshot-window} is the one
;;   correct answer, and the program finds the file it wrote by looking for a
;;   picture that was not in the directory before the action ran - a timestamp
;;   would miss one written in the same second as the marker it was compared to.
;;
;; - GIFs are encoded by @code{gifski} when it is installed, because its
;;   cross-frame palettes and temporal dithering are the difference between a
;;   demo and a smear; the ffmpeg two-pass palette is the fallback, not the plan.
;;   The low preset additionally cuts the width and frame rate and runs
;;   @code{gifsicle --lossy}, which is what makes a GIF small enough for a chat
;;   window.
;;
;; The recordings are toggles, keyed by what is being recorded (a high region GIF
;; and a low region GIF are two recordings, not one), so pressing the key twice
;; stops exactly the recording that key started.  What a recording is tracked by
;; is a pid file in the runtime directory: a machine that reboots loses them,
;; which is what a recorder that died with the session leaves behind.

;;; Code:

(define-module (heks-linux capture)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (capture-script
            capture-selection-before
            capture-select-geometry
            capture-selection-from
            capture-settings
            capture-settings-expression
            capture-setting
            install-capture-config
            capture-script-filename
            capture-script-dir
            capture-screenshots-dir
            capture-gifs-dir
            capture-videos-dir
            capture-state-dir
            capture-expand
            capture-video-fps
            capture-video-crf
            capture-video-audio?
            capture-video-flags
            capture-gif-fps
            capture-gif-width
            capture-gif-quality
            capture-gif-colors
            capture-gif-low-fps
            capture-gif-low-width
            capture-gif-low-quality
            capture-gif-low-colors
            capture-gif-lossy
            capture-gif-filter
            capture-gif-preset
            capture-gif-edit-chain
            capture-annotate-tool
            capture-stamp
            capture-stem
            capture-edit-target
            capture-mode-name
            capture-option
            capture-arguments
            capture-even-geometry
            capture-crop-filter
            capture-recorder
            capture-recorder-argv
            capture-settle-recorder
            capture-spawn
            capture-duration
            capture-encode-gif
            capture-grim-argv
            capture-gif-frames-argv
            capture-gifski-argv
            capture-gif-palette-argv
            capture-gif-palette-use-argv
            capture-gifsicle-lossy-argv
            capture-gif-edit-gifsicle-argv
            capture-duration-playable?
            capture-output-name
            capture-notify-argv
            capture-doctor-report
            capture-main))

(define s
  (scriba-auto-logger))

;; ===========================================
;; Where the pictures go
;; ===========================================

(define (capture-home)
  "Return the home directory the program is rendered for."
  (or (getenv "HOME") "/tmp"))

(define (capture-expand path)
  "Return @var{path} with a leading @file{~/} expanded to the home directory.

A launcher is started from a compositor binding, where a quoted tilde is a
literal character and not a directory, so every path it is handed is absolute by
the time it is written."
  (if (and (string? path) (string-prefix? "~/" path))
    (format #f "~a/~a" (capture-home) (substring path 2))
    path))

;; Screenshots land where niri writes its own, which is the setting the dock's
;; Screenshots stack reads as well: one directory, or the stack shows an empty
;; folder while every picture goes somewhere else.
(define capture-screenshots-dir
  (make-parameter (heks-linux-screenshots-dir)))

;; GIFs go beside the screenshots for the same reason: they are pictures, and
;; they belong in the folder that already collects them.
(define capture-gifs-dir
  (make-parameter (heks-linux-screenshots-dir)))

;; Recordings are video, and video has a folder.
(define capture-videos-dir
  (make-parameter (format #f "~a/Videos" (capture-home))))

(define capture-script-filename
  (make-parameter "heks-capture"))

(define capture-script-dir
  (make-parameter (format #f "~a/.local/bin" (capture-home))))

;; What a recording is tracked by.  The runtime directory is the right place for
;; it: a pid file outlives nothing, and one left in a home directory would name a
;; recorder that died with the session that started it.
(define capture-state-dir
  (make-parameter (format #f "~a/heks-capture"
                          (or (getenv "XDG_RUNTIME_DIR") "/tmp"))))

;; ===========================================
;; How good the result is
;; ===========================================

;; crf 18 is visually lossless for screen content at these resolutions and is
;; still a fraction of the bitrate of the default; the preset is the fast one
;; because a recording that stutters is worse than one that is 5% larger.
(define capture-video-crf
  (make-parameter 18))

(define capture-video-fps
  (make-parameter 60))

;; Desktop audio off by default: most recordings are of something already
;; talking, and an accidental microphone recording is the one mistake a capture
;; tool must not make on its own.
(define capture-video-audio?
  (make-parameter #f))

(define capture-gif-fps
  (make-parameter 20))

;; 0 means the recorded width: a GIF of a region is already small, and scaling
;; it up would only make the file bigger.
(define capture-gif-width
  (make-parameter 0))

(define capture-gif-quality
  (make-parameter 90))

(define capture-gif-colors
  (make-parameter 256))

(define capture-gif-low-fps
  (make-parameter 12))

(define capture-gif-low-width
  (make-parameter 640))

(define capture-gif-low-quality
  (make-parameter 70))

(define capture-gif-low-colors
  (make-parameter 128))

;; gifsicle's lossy knob, for the small preset only: 80 is the usual sweet spot
;; where the file halves and the text stays readable.
(define capture-gif-lossy
  (make-parameter 80))

;; Annotation is optional: satty is not packaged everywhere, and a screenshot
;; that silently fails to appear because an editor is missing is worse than a
;; plain one.
(define capture-annotate-tool
  (make-parameter "satty"))

;; ===========================================
;; The settings a launcher carries
;; ===========================================

(define (capture-settings)
  "Return this machine's capture settings, as the list a launcher carries.

The program that runs on the machine cannot read the parameters a renderer set,
so the values travel in the launcher instead.  A list rather than a record
because nothing here is more than a value with a name."
  (list (cons 'screenshots-dir (capture-screenshots-dir))
        (cons 'gifs-dir (capture-gifs-dir))
        (cons 'videos-dir (capture-videos-dir))
        (cons 'video-fps (capture-video-fps))
        (cons 'video-crf (capture-video-crf))
        (cons 'video-audio (capture-video-audio?))
        (cons 'gif-fps (capture-gif-fps))
        (cons 'gif-width (capture-gif-width))
        (cons 'gif-quality (capture-gif-quality))
        (cons 'gif-colors (capture-gif-colors))
        (cons 'gif-low-fps (capture-gif-low-fps))
        (cons 'gif-low-width (capture-gif-low-width))
        (cons 'gif-low-quality (capture-gif-low-quality))
        (cons 'gif-low-colors (capture-gif-low-colors))
        (cons 'gif-lossy (capture-gif-lossy))
        (cons 'annotate-tool (capture-annotate-tool))))

(define (capture-settings-expression settings)
  "Return @var{settings} as the Scheme a launcher carries.

@example
(capture-settings-expression '((video-fps . 30)))
@result{} \"'((video-fps . 30))\"
@end example"
  (format #f "'~s" settings))

(define (capture-setting settings name default)
  "Return @var{name}'s value in @var{settings}, or @var{default} when it is not there.

A launcher written by an older renderer has fewer keys than this module asks
for, and a machine that runs it should keep the defaults rather than fail.

@example
(capture-setting '((video-fps . 30)) 'video-fps 60)
@result{} 30
@end example"
  (let ((entry (assoc name settings)))
    (if entry (cdr entry) default)))

;; ===========================================
;; Saying what happened
;; ===========================================

(define (capture-pause seconds)
  "Wait @var{seconds}, which may be a fraction.

@command{sleep} in Guile takes whole seconds, and every wait in this program is
a fraction: the half second a recorder is given to prove it started, the tenth of
a second between two looks at a pid or at a directory."
  (usleep (inexact->exact (round (* seconds 1000000)))))

(define* (capture-notify-argv program urgency title body #:key icon)
  "Return the command that posts one notification through @var{program}.

@var{program} is @command{fyi} or @command{notify-send}: the first is this
desktop's, and the second is what a machine that has not configured the first
still has.  @var{icon} defaults to the camera, and a failure gets the error icon
whatever a caller asked for.

@example
(capture-notify-argv \"fyi\" 'normal \"Screenshot saved\" \"/tmp/a.png\")
@result{} (\"fyi\" \"-i\" \"camera-photo-symbolic\" \"-u\" \"normal\"
             \"-a\" \"Capture\" \"Screenshot saved\" \"/tmp/a.png\")
@end example"
  (let* ((icon (if (eq? urgency 'critical)
                 "dialog-error-symbolic"
                 (or icon "camera-photo-symbolic")))
         (urgency (symbol->string urgency)))
    (if (string=? program "fyi")
      (list "fyi" "-i" icon "-u" urgency "-a" "Capture" title body)
      (list "notify-send" "-i" icon "-u" urgency title body))))

(define* (capture-notify urgency title body #:key icon)
  "Post one notification, or say it on standard error when nothing can.

@command{fyi} is the desktop's notifier and @command{notify-send} is the one
every other machine has; a session with neither still gets the sentence, on the
stream a keybinding's output goes to."
  (cond
    [(command-on-path? "fyi")
     (command-capture (capture-notify-argv "fyi" urgency title body #:icon icon))]
    [(command-on-path? "notify-send")
     (command-capture (capture-notify-argv "notify-send" urgency title body
                                           #:icon icon))]
    [else (format (current-error-port) "~a: ~a~%" title body)]))

(define (capture-print line)
  "Write @var{line} on standard output, and flush it.

@code{gif-from} promises a caller the path of what it made, so the answer is one
line and it is written before the program can exit."
  (format #t "~a~%" line)
  (force-output))

(define (capture-die template . arguments)
  "Say why the verb refused, and exit 1.

A refusal is the program's answer and not a crash: it is a notification with the
error icon and one line on standard error, so the person who pressed the key and
the script that called it both learn the same thing."
  (let ((message (apply format #f template arguments)))
    (capture-notify 'critical (G_ "Capture failed") message)
    (format (current-error-port) "heks-capture: ~a~%" message)
    (exit 1)))

(define (capture-need program)
  "Refuse to go on unless @var{program} is installed."
  (unless (command-on-path? program)
    (capture-die "~a is not installed" program)))

(define (capture-run argv . failure)
  "Run @var{argv}, and refuse with @var{failure} when it did not work.

@var{failure} is a format template and its arguments: this is the one place that
turns a command's exit status into the sentence a person reads, so the sentences
stay about what could not be done instead of about a number."
  (unless (zero? (command-run argv))
    (capture-die "~a"
                 (if (pair? failure)
                   (apply format #f failure)
                   (format #f "~a failed" (car argv))))))

(define (capture-number->text value)
  "Return @var{value} as the one word a command line takes for it.

A setting is a number and an option a person typed is already text; both reach an
argument vector, and this is the one place the difference is lost.

@example
(capture-number->text 1.4)
@result{} \"1.4\"
@end example"
  (if (number? value) (number->string value) (format #f "~a" value)))

;; ===========================================
;; What a command line says
;; ===========================================

(define* (capture-arguments verb arguments #:key (valued '()) (flags '()))
  "Return @code{(@var{positional} . @var{options})} for @var{verb}'s @var{arguments}.

@var{valued} names the options that take the next word and @var{flags} the ones
that do not; anything else that begins with a dash is refused rather than passed
on, because a typo that becomes a file name is a GIF written somewhere nobody
looks.  An option that appears twice takes the last value, which is what a person
correcting themselves means.

@example
(capture-arguments \"shot\" '(\"region\" \"--geometry\" \"0,0 10x10\"))
@result{} ((\"region\") (\"--geometry\" . \"0,0 10x10\"))
@end example"
  (let loop ((rest arguments) (positional '()) (options '()))
    (cond
      [(null? rest) (cons (reverse positional) (reverse options))]
      [(and (string-prefix? "--" (first rest)) (member (first rest) valued))
       (if (null? (cdr rest))
         (capture-die "~a: ~a needs a value" verb (first rest))
         (loop (cddr rest) positional
               (cons (cons (first rest) (second rest)) options)))]
      [(and (string-prefix? "--" (first rest)) (member (first rest) flags))
       (loop (cdr rest) positional (cons (cons (first rest) #t) options))]
      [(and (string-prefix? "-" (first rest)) (> (string-length (first rest)) 1))
       (capture-die "~a: unknown option ~a" verb (first rest))]
      [else (loop (cdr rest) (cons (first rest) positional) options)])))

(define* (capture-option options name #:optional (default #f))
  "Return @var{name}'s value in @var{options}, or @var{default}.

@example
(capture-option '((\"--low\" . #t)) \"--low\")
@result{} #t
@end example"
  (let ((entry (assoc name options)))
    (if entry (cdr entry) default)))

;; ===========================================
;; What a picture is called
;; ===========================================

(define* (capture-stamp #:optional (now (current-time)))
  "Return @var{now} as the word a picture or a recording is stamped with.

The order is the order files sort in, which is what makes the newest one findable
without asking every file for its time.

@example
(capture-stamp 0)
@result{} \"1970-01-01_00-00-00\"
@end example"
  (strftime "%Y-%m-%d_%H-%M-%S" (localtime now)))

(define (capture-stem path)
  "Return @var{path} without its last extension.

A dot in a directory's name is not an extension, so the dot has to come after the
last slash to count: @code{/home/a.b/screen} is a file called @code{screen}.

@example
(capture-stem \"/tmp/screen-1.png\")
@result{} \"/tmp/screen-1\"
@end example"
  (let ((dot (string-rindex path #\.))
        (slash (or (string-rindex path #\/) -1)))
    (if (and dot (> dot slash))
      (substring path 0 dot)
      path)))

(define* (capture-mode-name verb area #:key (preset "high"))
  "Return the name a recording is tracked under.

The verb, the preset and the area all name it, because a high region GIF and a
low region GIF are two recordings: pressing the low key twice must stop the low
one, and the high one must not notice.

@example
(capture-mode-name 'gif \"region\" #:preset \"low\")
@result{} \"gif-low-region\"

(capture-mode-name 'video \"output\")
@result{} \"video-output\"
@end example"
  (if (eq? verb 'gif)
    (format #f "gif-~a-~a" preset area)
    (format #f "~a-~a" verb area)))

(define (capture-preset-of mode)
  "Return the GIF preset a recording mode was started with, read from its name.

The toggle's second press is not told which preset it is: the key that stops the
low recording is the key that started it, and the mode name is what it recorded."
  (if (string-prefix? "gif-low-" mode) 'low 'high))

(define (capture-edit-target source)
  "Return the path an edit of @var{source} is written to.

A GIF is rarely the thing a person wanted on the first attempt, and an edit that
wrote over the file it read would make the second attempt a copy of the first
mistake.

@example
(capture-edit-target \"/tmp/a.gif\")
@result{} \"/tmp/a-edit.gif\"
@end example"
  (let ((stem (format #f "~a-edit" (capture-stem source))))
    (let loop ((count 1))
      (let ((candidate (if (= count 1)
                         (format #f "~a.gif" stem)
                         (format #f "~a-~a.gif" stem count))))
        (if (file-exists? candidate) (loop (+ count 1)) candidate)))))

;; ===========================================
;; The geometry a recorder can encode
;; ===========================================

(define (capture-even-geometry geometry)
  "Return @var{geometry} cut down to pixels a video encoder can take, or #f.

A geometry is @code{WxH} or @code{X,Y WxH} - slurp's full form, not its
dimensions-only one, because a recording needs to know where the region is or it
records from the corner.  H.264 has no odd pixels: a 101-pixel-wide region makes
the encoder fail with a message about alignment rather than about the region, so
the size is rounded down before anything starts.  A region under two pixels in
either direction is @code{#f} - there is nothing there to encode.

@example
(capture-even-geometry \"10,10 101x99\")
@result{} \"10,10 100x98\"

(capture-even-geometry \"101x99\")
@result{} \"100x98\"

(capture-even-geometry \"0,0 1x1\")
@result{} #f
@end example"
  (let* ((halves (remove string-null?
                         (string-split (string-trim-both (or geometry ""))
                                       #\space)))
         (size (and (pair? halves) (last halves)))
         (dimensions (and size (string-split size #\x)))
         (width (and dimensions (= (length dimensions) 2)
                  (string->number (first dimensions))))
         (height (and width (string->number (second dimensions))))
         (position (and (> (length halves) 1)
                     (string-join (drop-right halves 1) " "))))
    (and width height
      (>= width 2) (>= height 2)
      (let ((even (format #f "~ax~a" (- width (modulo width 2))
                          (- height (modulo height 2)))))
        (if position (format #f "~a ~a" position even) even)))))

(define (capture-crop-filter crop)
  "Return the ffmpeg crop filter for the gifsicle-style @var{crop}, or #f.

gifsicle writes a crop as @code{X,Y+WxH} and ffmpeg wants @code{crop=W:H:X:Y}, so
an edit that can be done either way is one word's difference in the two command
lines.  A crop that is not four numbers is @code{#f}: the caller refuses it
instead of handing ffmpeg a filter it will fail to parse.

@example
(capture-crop-filter \"10,20+100x50\")
@result{} \"crop=100:50:10:20\"
@end example"
  (let* ((parts (and (string? crop) (string-split crop #\+)))
         (origin (and (= (length parts) 2) (string-split (first parts) #\,)))
         (size (and origin (= (length origin) 2)
                 (string-split (second parts) #\x)))
         (numbers (and size (= (length size) 2)
                    (append origin size))))
    (and numbers
      (every (lambda (word)
               (and (not (string-null? word))
                 (string-every char-numeric? word)))
             numbers)
      (format #f "crop=~a:~a:~a:~a"
              (third numbers) (fourth numbers)
              (first numbers) (second numbers)))))

;; ===========================================
;; The recorder
;; ===========================================

(define* (capture-recorder requested available?)
  "Return the recorder to record with, or @code{#f} when @var{requested} is nothing.

@var{requested} is what @env{CAPTURE_RECORDER} says: @code{auto} takes
@code{wl-screenrec} when @var{available?} says it is installed, because its GPU
path costs a couple of percent of a core where the software one costs five
hundred.  A name this program does not know is @code{#f} rather than a silent
fallback to @code{auto}: a machine whose recording came out of a recorder nobody
chose is a machine that cannot answer why it was slow.

@example
(capture-recorder \"auto\" #t)
@result{} wl-screenrec

(capture-recorder \"wf-recorder\" #t)
@result{} wf-recorder

(capture-recorder \"auto\" #f)
@result{} wf-recorder
@end example"
  (cond
    [(string=? requested "wl-screenrec") 'wl-screenrec]
    [(string=? requested "wf-recorder") 'wf-recorder]
    [(string=? requested "auto") (if available? 'wl-screenrec 'wf-recorder)]
    [else #f]))

(define* (capture-grim-argv #:key (geometry #f) (output #f) (file #f)
                            (stdout? #f))
  "Return what @command{grim} is run with to take a picture.

A geometry and an output are alternatives: a region is a place on one screen, and
an output is the whole of it.  Neither, and grim takes every screen the machine
has - which is what a session whose compositor has no IPC to answer with is left
with, and the picture somebody meant when they pressed the key.  @var{file} is
where the PNG goes, and @var{stdout?} sends it down grim's standard output
instead, which is how the clipboard is given one without a file in between.

@example
(capture-grim-argv #:geometry \"0,0 10x10\" #:file \"/tmp/a.png\")
@result{} (\"grim\" \"-g\" \"0,0 10x10\" \"/tmp/a.png\")

(capture-grim-argv #:output \"eDP-1\" #:stdout? #t)
@result{} (\"grim\" \"-o\" \"eDP-1\" \"-\")
@end example"
  (append (list "grim")
          (if geometry (list "-g" geometry) '())
          (if output (list "-o" output) '())
          (cond
            [stdout? '("-")]
            [file (list file)]
            [else '()])))

(define* (capture-video-flags #:key (recorder 'wf-recorder)
                              (codec 'h264)
                              (crf (capture-video-crf))
                              (fps (capture-video-fps)))
  "Return the encoder arguments @var{recorder} needs besides its file and area.

@code{wl-screenrec} chooses the encoder through @code{--codec} and the GPU does
the work; @code{wf-recorder} is an ffmpeg front end, so it takes the encoder and
its parameters one flag at a time.  The @code{profile} and @code{level} pair is
load-bearing for H.264: the system's libopenh264 decodes the result, and it
rejects the high profiles ffmpeg would otherwise pick.  x265's profiles are not
those names, so HEVC is left at its own default.

@example
(capture-video-flags #:recorder 'wl-screenrec)
@result{} (\"--codec\" \"avc\" \"--framerate\" \"60\")
@end example"
  (case recorder
    [(wl-screenrec)
     (list "--codec" (if (eq? codec 'hevc) "hevc" "avc")
           "--framerate" (capture-number->text fps))]
    [(wf-recorder)
     (append (list "-c" (if (eq? codec 'hevc) "libx265" "libx264")
                   "-x" "yuv420p"
                   "-r" (capture-number->text fps)
                   "-p" (format #f "crf=~a" (capture-number->text crf))
                   "-p" "preset=veryfast")
             (if (eq? codec 'hevc)
               '()
               (list "-p" "profile=main" "-p" "level=4.2")))]
    [else
      (error "capture-video-flags: unknown recorder" recorder)]))

(define* (capture-recorder-argv #:key (recorder 'wl-screenrec) (file "")
                                (geometry #f) (output #f) (codec 'h264)
                                (crf (capture-video-crf))
                                (fps (capture-video-fps))
                                (audio? (capture-video-audio?)))
  "Return what @var{recorder} is run with to record into @var{file}.

@var{geometry} is a region and @var{output} a whole screen; neither, and the
recorder takes every screen the machine has, which is what a session without a
compositor that answers questions is left with.

@example
(capture-recorder-argv #:file \"/tmp/a.mp4\" #:geometry \"0,0 10x10\")
@result{} (\"wl-screenrec\" \"-f\" \"/tmp/a.mp4\" \"--codec\" \"avc\"
             \"--framerate\" \"60\" \"-g\" \"0,0 10x10\")
@end example"
  (append (list (symbol->string recorder) "-f" file)
          (capture-video-flags #:recorder recorder #:codec codec
                               #:crf crf #:fps fps)
          (cond
            [geometry (list "-g" geometry)]
            [output (list "-o" output)]
            [else '()])
          (if audio? '("--audio") '())))

(define (capture-duration-playable? duration)
  "Return whether @var{duration} seconds of recording is long enough to keep.

A tenth of a second is the line: a file that ended inside its own trailer reports
something under it, and every clip a person meant to make is over it.  The answer
is @code{#f} for anything that is not a decimal number, because ffprobe's
@code{N/A} is not a duration.

@example
(capture-duration-playable? \"1.000000\")
@result{} #t

(capture-duration-playable? \"0.083333\")
@result{} #f
@end example"
  (and (string? duration)
    (not (string-null? duration))
    (string-every (lambda (character)
                    (or (char-numeric? character) (char=? character #\.)))
                  duration)
    (let* ((parts (string-split duration #\.))
           (whole (or (and (pair? parts) (string->number (first parts))) 0))
           (fraction (and (pair? (cdr parts)) (second parts))))
      (if (> whole 0)
        #t
        (and fraction
          (not (string-null? fraction))
          (> (char->integer (string-ref fraction 0))
             (char->integer #\0)))))))

;; ===========================================
;; The encoders
;; ===========================================

(define* (capture-gif-filter #:key (width (capture-gif-width))
                             (fps (capture-gif-fps)))
  "Return the ffmpeg filter that turns a recording into GIF-sized frames.

Width 0 keeps the recorded width; anything else scales with lanczos, which is the
only scaler worth using for text."
  (if (and (number? width) (> width 0))
    (format #f "fps=~a,scale=~a:-1:flags=lanczos"
            (capture-number->text fps) (capture-number->text width))
    (format #f "fps=~a" (capture-number->text fps))))

(define* (capture-gif-preset preset)
  "Return the settings @var{preset} - @code{'high} or @code{'low} - encodes with.

Two presets rather than one setting a person is expected to retune: a GIF that is
good enough to document a feature is far too large to paste into a chat window,
and the low one is the same encoder with the width, the frame rate and the palette
cut down.

@example
(assoc-ref (capture-gif-preset 'low) 'fps)
@result{} 12
@end example"
  (case preset
    [(low)
     (list (cons 'filter (capture-gif-filter #:fps (capture-gif-low-fps)
                                             #:width (capture-gif-low-width)))
           (cons 'fps (capture-gif-low-fps))
           (cons 'quality (capture-gif-low-quality))
           (cons 'colors (capture-gif-low-colors))
           (cons 'lossy (capture-gif-lossy)))]
    [(high)
     (list (cons 'filter (capture-gif-filter #:fps (capture-gif-fps)
                                             #:width (capture-gif-width)))
           (cons 'fps (capture-gif-fps))
           (cons 'quality (capture-gif-quality))
           (cons 'colors (capture-gif-colors))
           (cons 'lossy 0))]
    [else (error "capture-gif-preset: unknown preset" preset)]))

(define* (capture-gif-frames-argv source filter #:key (input '()))
  "Return the ffmpeg command that writes @var{source}'s frames as y4m to stdout.

It is the first half of the gifski path: gifski reads y4m and does the palette and
the dithering itself, which is the reason it is preferred to ffmpeg's own two
passes.  @var{input} is the seeking a cut needs, and it goes before @code{-i}
because ffmpeg seeks faster there than it filters."
  (append (list "ffmpeg" "-nostdin" "-loglevel" "error")
          input
          (list "-i" source "-vf" filter "-f" "yuv4mpegpipe" "-")))

(define* (capture-gifski-argv target #:key (fps (capture-gif-fps))
                              (quality (capture-gif-quality)))
  "Return the gifski command that encodes y4m on its stdin into @var{target}.

@code{--width 16384} is load-bearing: gifski halves anything wider than about
800x600 unless it is told a ceiling, which is how a full-size GIF of a 2256-pixel
desktop arrived 640 pixels wide.

@example
(capture-gifski-argv \"/tmp/a.gif\")
@result{} (\"gifski\" \"--fps\" \"20\" \"--quality\" \"90\" \"--width\" \"16384\"
             \"-o\" \"/tmp/a.gif\" \"-\")
@end example"
  (list "gifski" "--fps" (capture-number->text fps)
        "--quality" (capture-number->text quality)
        "--width" "16384" "-o" target "-"))

(define* (capture-gif-palette-argv source filter #:key (colors 256)
                                   (palette "") (input '()))
  "Return the ffmpeg command that builds the palette @var{source} is mapped through.

@code{stats_mode=diff} spends the palette on what moves between frames, which is
what a recording of a desktop is: a static background with something happening in
one corner of it."
  (append (list "ffmpeg" "-nostdin" "-loglevel" "error" "-y")
          input
          (list "-i" source
                "-vf" (format #f "~a,palettegen=max_colors=~a:stats_mode=diff"
                              filter (capture-number->text colors))
                palette)))

(define* (capture-gif-palette-use-argv source filter #:key (palette "") (target "")
                                       (input '()))
  "Return the ffmpeg command that maps @var{source}'s frames through @var{palette}.

@code{dither=sierra2_4a} with @code{diff_mode=rectangle} is ffmpeg's own
recommendation for GIF: the dithering is only re-run where the frame changed, so
a still background does not shimmer."
  (append (list "ffmpeg" "-nostdin" "-loglevel" "error" "-y")
          input
          (list "-i" source "-i" palette
                "-lavfi" (format #f "~a[x];[x][1:v]~a" filter
                                 "paletteuse=dither=sierra2_4a:diff_mode=rectangle")
                target)))

(define* (capture-gifsicle-lossy-argv target optimised #:key (lossy (capture-gif-lossy)))
  "Return the gifsicle command that rewrites @var{target} as @var{optimised}.

It is the last step of the low preset only, and a rewrite rather than a re-encode:
gifsicle merges the frames and rewrites the palette without decoding a pixel."
  (list "gifsicle" "-O3" "--careful"
        (format #f "--lossy=~a" (capture-number->text lossy))
        target "-o" optimised))

(define* (capture-gif-edit-gifsicle-argv source target options)
  "Return the gifsicle command that edits @var{source} into @var{target}.

Everything that is a property of the file rather than of its pixels goes here: a
crop, a resize, a smaller palette and the lossy knob, all without decoding a
frame, so the frames keep the palette they were recorded with.

@example
(capture-gif-edit-gifsicle-argv \"/tmp/a.gif\" \"/tmp/a-edit.gif\"
                                '((\"--width\" . \"320\")))
@result{} (\"gifsicle\" \"-O3\" \"--careful\" \"--resize-width\" \"320\"
             \"/tmp/a.gif\" \"-o\" \"/tmp/a-edit.gif\")
@end example"
  (append (list "gifsicle" "-O3" "--careful")
          (if (capture-option options "--crop")
            (list "--crop" (capture-option options "--crop")) '())
          (if (capture-option options "--resize")
            (list "--resize" (capture-option options "--resize")) '())
          (if (capture-option options "--width")
            (list "--resize-width" (capture-option options "--width")) '())
          (if (capture-option options "--colors")
            (list "--colors" (capture-option options "--colors")) '())
          (if (capture-option options "--lossy")
            (list (format #f "--lossy=~a" (capture-option options "--lossy"))) '())
          (list source "-o" target)))

(define* (capture-gif-edit-chain options)
  "Return the ffmpeg filter chain a GIF edit asks for.

The frame rate leads, because a GIF is played at a rate rather than at the rate it
was recorded at; every other edit is appended in the order the command line named
them, and each one is the filter for the thing it says.  A crop is the one that
has to be rewritten: gifsicle writes @code{X,Y+WxH} and ffmpeg wants
@code{crop=W:H:X:Y}.

@example
(capture-gif-edit-chain '((\"--speed\" . \"2\") (\"--crop\" . \"10,20+100x50\")))
@result{} \"fps=20,crop=100:50:10:20,setpts=PTS/2\"
@end example"
  (let ((crop (capture-option options "--crop"))
        (speed (capture-option options "--speed"))
        (hue (capture-option options "--hue"))
        (saturation (capture-option options "--saturation"))
        (brightness (capture-option options "--brightness"))
        (contrast (capture-option options "--contrast"))
        (resize (capture-option options "--resize"))
        (width (capture-option options "--width"))
        (fps (or (capture-option options "--fps") (capture-gif-fps))))
    (string-join
     (append (list (format #f "fps=~a" fps))
             (if crop (list (capture-crop-filter crop)) '())
             (if speed (list (format #f "setpts=PTS/~a" speed)) '())
             (cond
               [hue (list (format #f "hue=h=~a:s=~a" hue (or saturation "1")))]
               [saturation (list (format #f "hue=s=~a" saturation))]
               [else '()])
             (if (or brightness contrast)
               (list (format #f "eq=brightness=~a:contrast=~a"
                             (or brightness "0") (or contrast "1")))
               '())
             (if (capture-option options "--reverse") '("reverse") '())
             (cond
               [resize (list (format #f "scale=~a" resize))]
               [width (list (format #f "scale=~a:-1:flags=lanczos" width))]
               [else '()]))
     ",")))

;; ===========================================
;; Where things are
;; ===========================================

(define (capture-state-path mode suffix)
  "Return the path the recording @var{mode} is tracked at with @var{suffix}.

One file per question: @code{.pid} is who is recording, @code{.file} is what they
are writing, @code{.log} is what the recorder said, and @code{.lock} is the
finisher's claim on the ending."
  (format #f "~a/~a~a" (capture-state-dir) mode suffix))

(define (capture-recording? mode)
  "Return whether a recording named @var{mode} is running.

The pid file is the answer and not a nicety: it is what makes the verb a toggle,
and it is gone when the recording ended however it ended."
  (file-exists? (capture-state-path mode ".pid")))

(define (capture-read-file path)
  "Return @var{path}'s text, or @code{#f} when it is not there."
  (and (file-exists? path)
    (call-with-input-file path get-string-all)))

(define (capture-write-file! path text)
  "Write @var{text} into @var{path}, making its directory when it is not there."
  (ensure-directory-tree! (dirname path))
  (call-with-output-file path
                         (lambda (port)
                           (display text port))))

(define (capture-delete! path)
  "Remove @var{path} when it is there, and say nothing when it is not."
  (when (file-exists? path)
    (delete-file path)))

(define (capture-file-size path)
  "Return @var{path}'s size in bytes, or 0 when it cannot be read."
  (catch #t
         (lambda () (stat:size (stat path)))
         (lambda arguments 0)))

(define (capture-files directory suffix)
  "Return the files in @var{directory} whose names end in @var{suffix}."
  (if (file-exists? directory)
    (catch #t
           (lambda ()
             (map (lambda (name) (format #f "~a/~a" directory name))
                  (scandir directory
                           (lambda (name) (string-suffix? suffix name)))))
           (lambda arguments '()))
    '()))

(define (capture-mtime path)
  "Return @var{path}'s modification time in seconds, or 0 when it is not there."
  (catch #t
         (lambda () (stat:mtime (stat path)))
         (lambda arguments 0)))

(define (capture-newest files)
  "Return the newest of @var{files}, or @code{#f} when there are none.

shortcut: @code{stat} answers whole seconds, so two files written inside one
second are ordered by name, which is the moment they were written with; upgrade
this if a directory ever holds pictures this program did not name."
  (if (null? files)
    #f
    (last (sort (list-copy files)
                (lambda (a b)
                  (let ((ta (capture-mtime a))
                        (tb (capture-mtime b)))
                    (if (= ta tb) (string<? a b) (< ta tb))))))))

(define (capture-latest-file directory suffix)
  "Return the newest file in @var{directory} ending in @var{suffix}, or refuse."
  (or (capture-newest (capture-files directory suffix))
    (capture-die "no ~a in ~a" suffix directory)))

(define (capture-ensure-dirs)
  "Make the three picture directories and the state directory, or refuse.

A directory that cannot be made is a capture that would fail later with a message
about a file rather than about a folder somebody can fix."
  (for-each ensure-directory-tree!
            (list (capture-screenshots-dir) (capture-gifs-dir)
                  (capture-videos-dir) (capture-state-dir))))

;; ===========================================
;; Asking the compositor
;; ===========================================

(define* (capture-output-name #:key focused outputs)
  "Return the name of the focused output, from what the compositor answered.

@var{focused} is @code{niri msg --json focused-output}'s answer and @var{outputs}
its @code{--json outputs}: a session where nothing is focused still has outputs,
and the first of them is the picture somebody meant when they pressed the key.
Neither answer, and there is no name - a stacking compositor has no IPC to answer
this at all, and grim and the recorders take every screen when they are given
none.

@example
(capture-output-name #:focused \"{\\\"name\\\":\\\"eDP-1\\\"}\")
@result{} \"eDP-1\"

(capture-output-name #:outputs \"{\\\"DP-1\\\":{}}\")
@result{} \"DP-1\"

(capture-output-name)
@result{} #f
@end example"
  (define (field json name)
    (catch #t
           (lambda () (assoc-ref (json->scm (open-input-string json)) name))
           (lambda arguments #f)))
  (or (and focused (field focused "name"))
    (and outputs
      (catch #t
             (lambda ()
               (let ((table (json->scm (open-input-string outputs))))
                 (and (pair? table) (car (first table)))))
             (lambda arguments #f)))
    #f))

(define (capture-focused-output)
  "Return the focused output's name, or @code{#f} when no compositor answers.

The question is whether a compositor answers, not whether @code{niri} is
installed: a machine can have it and be running the other session.

The list of outputs is asked for only when the focused one does not answer.  Both
answers used to be asked for on every capture - two round trips to the compositor
where one is the answer - and the second is the slower of the two."
  (define focused (command-output '("niri" "msg" "--json" "focused-output")))
  (or (capture-output-name #:focused focused)
    (capture-output-name
     #:outputs (command-output '("niri" "msg" "--json" "outputs")))))

;; ===========================================
;; Asking the person
;; ===========================================

(define (capture-answer text)
  "Return @var{text} without its line ending, or @code{#f} when there is none."
  (let ((answer (string-trim-both (or text "") #\newline)))
    (and (not (string-null? answer)) answer)))

(define (capture-zen-menu prompt choices)
  "Ask one question in a dialog and answer the row taken, or @code{#f} when dismissed.

@command{hittir}'s launcher is asynchronous - it opens, runs its row's command and
returns - so it cannot hand a value back to this program.  Zenity is the dialog
toolkit the desktop's package list already carries, and a dialog that was closed
is @code{#f} rather than an error."
  (capture-need "zenity")
  (let ((result (command-capture
                 (append (list "zenity" "--list" "--hide-header"
                               "--column=Choice"
                               (format #f "--text=~a" prompt))
                         choices))))
    (and (zero? (car result)) (capture-answer (cdr result)))))

(define (capture-ask prompt default)
  "Ask one question in a dialog and answer what was typed, or @code{#f} when dismissed.

The default is offered as the line to accept, so a bare Enter keeps the common
case; an empty answer is the default, and a closed dialog is @code{#f}."
  (capture-need "zenity")
  (let ((result (command-capture
                 (list "zenity" "--entry"
                       (format #f "--text=~a" prompt)
                       (format #f "--entry-text=~a" default)))))
    (and (zero? (car result))
      (or (capture-answer (cdr result)) (capture-number->text default)))))

(define (capture-pick-file directory pattern prompt)
  "Ask for one of @var{directory}'s @var{pattern} files, or @code{#f} when dismissed."
  (capture-need "zenity")
  (let ((result (command-capture
                 (list "zenity" "--file-selection"
                       (format #f "--title=~a" prompt)
                       (format #f "--filename=~a/" directory)
                       (format #f "--file-filter=~a | ~a" prompt pattern)))))
    (and (zero? (car result)) (capture-answer (cdr result)))))

;; ===========================================
;; The clipboard
;; ===========================================

(define (capture-clip-text text)
  "Put @var{text} on the clipboard, when the machine has a clipboard tool.

A path copied to the clipboard is what makes a recording findable by the program
it is about to be pasted into, and a session with no @command{wl-copy} is not a
reason to fail the recording that was just made."
  (when (command-on-path? "wl-copy")
    (command-capture (list "wl-copy") #:input text))
  text)

(define (capture-clip-file file mime)
  "Put @var{file} on the clipboard as @var{mime}, when there is a clipboard tool."
  (when (command-on-path? "wl-copy")
    (command-capture (list "wl-copy" "--type" mime) #:input-file file))
  file)

;; ===========================================
;; Running a pipeline
;; ===========================================

(define (capture-pipeline-status pids)
  "Return the exit status of the last program of a pipeline, once all have ended."
  (let loop ((rest pids) (status 0))
    (if (null? rest)
      status
      (let ((answer (catch #t
                           (lambda () (waitpid (first rest)))
                           (lambda arguments #f))))
        (loop (cdr rest)
              (if (null? (cdr rest))
                (or (and answer (status:exit-val (cdr answer))) 1)
                status))))))

(define (capture-pipeline stages)
  "Run @var{stages} - argument vectors - as one pipeline, and say whether it worked.

The answer is the last stage's, which is the one whose output the caller wanted.
Its standard output is drained rather than shown: the callers here have it write
a file or the clipboard, and a program that talks on a pipe nobody reads is a
program that blocks once the pipe is full."
  (catch #t
         (lambda ()
           (call-with-values
             (lambda () (pipeline stages))
             (lambda (input output pids)
               (close-port output)
               (get-string-all input)
               (close-port input)
               (zero? (capture-pipeline-status pids)))))
         (lambda arguments #f)))

;; ===========================================
;; Starting and stopping a recorder
;; ===========================================

(define (capture-spawn argv log)
  "Start @var{argv} as a child of this process with its output in @var{log}, and
answer its pid.

A fork and an exec rather than a shell, for two reasons that matter to a
recording: the pid is the child's own - there is no @code{$!} to parse and no
shell between - and the recorder gets this program's signal disposition, where a
shell's background job would have SIGINT ignored and the SIGINT that ends a file
properly would do nothing.

The child is not waited for: a recording is a toggle, so the program that started
it is gone long before it stops, and the pid file is all the next press has."
  (force-output)
  (let ((pid (primitive-fork)))
    (if (zero? pid)
      (begin
        (catch #t
               (lambda () (capture-detach-output log))
               (lambda arguments (primitive-exit 1)))
        (catch #t
               (lambda () (apply execlp (car argv) argv))
               (lambda arguments
                 (format (current-error-port)
                         "heks-capture: cannot run ~a~%" (car argv))))
        (primitive-exit 127))
      pid)))

(define (capture-detach-output log)
  "Send this process's standard output and error to @var{log}, and let go of them.

The timer a recording with @code{--seconds} leaves behind is a child of the
program that started it, and a caller may be reading that program's standard
output - @code{gif-from}'s answer, a script's pipe.  A child that kept the pipe
open would keep the caller waiting for a recording that is meant to outlive it."
  (let ((descriptor (open-fdes log (logior O_WRONLY O_CREAT O_APPEND) #o644)))
    (dup2 descriptor 1)
    (dup2 descriptor 2)
    (when (> descriptor 2) (close-fdes descriptor))))

(define* (capture-later seconds thunk #:key (log "/dev/null"))
  "Run @var{thunk} after @var{seconds}, in a child of this process, and return.

This is the timer @code{--seconds} asks for: the program exits, and the recording
it started stops when the child comes round.  A child rather than a thread,
because the program's whole job is to exit and leave the timer behind."
  (when (> seconds 0)
    (force-output)
    (when (zero? (primitive-fork))
      (capture-detach-output log)
      (catch #t
             (lambda ()
               (capture-pause seconds)
               (thunk))
             (lambda arguments #f))
      (primitive-exit 0))))

(define (capture-process-alive? pid)
  "Return whether @var{pid} is a process this account can still signal.

A child this program started is a zombie once it ends, and a zombie still has a
pid: it is waited for with @code{WNOHANG} here, which is how a recorder that
failed to start is seen as dead instead of as a recording that runs for ever."
  (and (integer? pid)
    (let ((child (catch #t
                        (lambda () (waitpid pid WNOHANG))
                        (lambda arguments #f))))
      (if (and child (not (zero? (car child))))
        #f
        (catch 'system-error
               (lambda () (kill pid 0) #t)
               (lambda arguments #f))))))

(define (capture-signal pid signal)
  "Send @var{signal} to @var{pid}, and answer whether it was delivered."
  (catch #t
         (lambda () (kill pid signal) #t)
         (lambda arguments #f)))

(define (capture-recorder-process? pid)
  "Return whether @var{pid} is still one of the recorders.

A pid number is reused, and a SIGINT meant for a recording that already ended
would end something else: the question is asked of @file{/proc}, whose command
line is the one the kernel is running."
  (let ((command (catch #t
                        (lambda ()
                          (call-with-input-file (format #f "/proc/~a/cmdline" pid)
                                                get-string-all))
                        (lambda arguments #f))))
    (and command
      (if (or (string-contains command "wl-screenrec")
            (string-contains command "wf-recorder"))
        #t
        #f))))

(define (capture-recorder-pid mode)
  "Return the pid @var{mode}'s pid file names, when it is still a recorder."
  (let ((pid (string->number
              (string-trim-both
               (or (capture-read-file (capture-state-path mode ".pid")) "")))))
    (and pid (capture-recorder-process? pid) pid)))

(define (capture-wait-for-exit pid tries)
  "Wait up to @var{tries} tenths of a second for @var{pid} to end.

The trailer flush can take seconds behind a busy encoder, and two seconds was
short enough that the fallback SIGTERM cut a trailer off and left a 48-byte
header where a recording should have been."
  (let loop ((remaining tries))
    (cond
      [(not (capture-process-alive? pid)) #t]
      [(zero? remaining) #f]
      [else (capture-pause 0.1) (loop (- remaining 1))])))

(define (capture-stop-recorder mode)
  "Stop the recorder @var{mode} started, and answer how it ended.

0 when it wrote its trailer and left, 1 when there was nothing to stop or the pid
had been reused, and 2 when a SIGINT was not enough and it had to be killed.
SIGINT is how every ffmpeg front end finishes a file properly: the moov atom is
written on the way out, and a SIGTERM leaves an unplayable recording."
  (let ((pid (capture-recorder-pid mode)))
    (capture-delete! (capture-state-path mode ".pid"))
    (cond
      [(not pid) 1]
      [else
        (capture-signal pid SIGINT)
        (cond
          [(capture-wait-for-exit pid 150) 0]
          [else
            (capture-signal pid SIGTERM)
            (capture-wait-for-exit pid 20)
            2])])))

(define (capture-lock! mode)
  "Take @var{mode}'s finish lock, and answer whether this caller is the finisher.

A timer and a second keypress both arrive at the end of a recording; the lock is
what stops the loser from encoding the same clip twice or saving it twice.  It is
a directory because @command{mkdir} is the atomic operation every filesystem
has."
  (catch 'system-error
         (lambda () (mkdir (capture-state-path mode ".lock")) #t)
         (lambda arguments #f)))

(define (capture-unlock! mode)
  "Release @var{mode}'s finish lock, if this process still holds it."
  (catch 'system-error
         (lambda () (rmdir (capture-state-path mode ".lock")))
         (lambda arguments #f)))

(define (capture-recording-file mode)
  "Return the file the recording @var{mode} wrote, or @code{#f} when it is unknown."
  (let ((file (capture-read-file (capture-state-path mode ".file"))))
    (and file (not (string-null? file)) file)))

(define (capture-finish-file mode)
  "Return the file @var{mode}'s recording wrote, and forget where it was."
  (let ((file (capture-recording-file mode)))
    (capture-delete! (capture-state-path mode ".file"))
    file))

(define (capture-duration file)
  "Return the duration ffprobe reports for @var{file}, or @code{#f}."
  (command-output (list "ffprobe" "-v" "error" "-select_streams" "v:0"
                        "-show_entries" "format=duration"
                        "-of" "default=nw=1:nk=1" file)))

(define* (capture-playable? file #:key duration)
  "Return whether @var{file} is a recording rather than the header of one.

A non-empty file is not a recording: a SIGTERM during the trailer flush leaves a
48-byte header that passes a size test.  ffprobe knows better, and where it is not
installed a kilobyte is the best answer available."
  (and (> (capture-file-size file) 0)
    (cond
      [duration (capture-duration-playable? duration)]
      [(command-on-path? "ffprobe")
       (let ((answer (capture-duration file)))
         (and answer (capture-duration-playable? answer)))]
      [else (>= (capture-file-size file) 1024)])))

(define (capture-recorder-choice)
  "Return the recorder this machine records with, or refuse a name nobody knows."
  (or (capture-recorder (or (getenv "CAPTURE_RECORDER") "auto")
                        (command-on-path? "wl-screenrec"))
    (capture-die
     "CAPTURE_RECORDER must be auto, wl-screenrec or wf-recorder")))

(define* (capture-settle-recorder pid #:key (tries 6) (pause 0.025))
  "Wait for the recorder @var{pid} to prove it is recording, and answer whether it did.

A recorder that cannot start - a bad codec, a region the encoder refuses, a
compositor that does not answer - exits at once, and one that is recording does not
need watching for longer than it takes to exec.  So the process is asked every
@var{pause} up to @var{tries} times, which is a hundred and fifty milliseconds of
patience, and a dead one ends the wait as soon as it is dead.

The flat four-tenths of a second this replaces was the wait a person felt between
the keypress and the notification that the recording had started - of every
recording, and of every failed one."
  (let loop ((remaining tries))
    (cond
      [(not (capture-process-alive? pid)) #f]
      [(zero? remaining) #t]
      [else (capture-pause pause) (loop (- remaining 1))])))

(define* (capture-start-recorder mode file geometry #:key (codec 'h264))
  "Start the recorder @var{mode} tracks, and refuse when it did not survive it.

The geometry is rounded here rather than by the caller: the recorder is the
program that would fail on an odd region, and it fails with a message about
alignment rather than about the region somebody selected.  A recorder that exits
before it has started recording never recorded anything, and a pid file for it
would turn the next keypress into a recording that stops nothing - which is what
@code{capture-settle-recorder} decides, in a hundred and fifty milliseconds rather
than half a second."
  (capture-delete! file)
  (let* ((geometry (and geometry (capture-region-geometry-text geometry)))
         (recorder (capture-recorder-choice))
         (output (and (not geometry) (capture-focused-output)))
         (argv (capture-recorder-argv #:recorder recorder #:file file
                                      #:geometry geometry #:output output
                                      #:codec codec))
         (log (capture-state-path mode ".log"))
         (pid (capture-spawn argv log)))
    (capture-write-file! (capture-state-path mode ".pid") (number->string pid))
    (capture-write-file! (capture-state-path mode ".file") file)
    (unless (capture-settle-recorder pid)
      (capture-delete! (capture-state-path mode ".pid"))
      (capture-die "the recorder exited at once: see ~a" log))))

(define (capture-region-geometry-text geometry)
  "Return @var{geometry} as the recorder takes it, or leave the program."
  (or (capture-even-geometry geometry)
    (capture-die "the selected region (~a) is too small to record" geometry)))

(define (capture-region-geometry options)
  "Return the geometry a region recording is of, or leave the program.

A region nobody selected is not a failure: the key was pressed and the selection
was abandoned, which is what Escape means in @command{slurp}."
  (let ((geometry (or (capture-option options "--geometry")
                    (capture-select-geometry))))
    (unless geometry
      (capture-notify 'low "Capture" "nothing selected")
      (exit 0))
    geometry))

(define (capture-select-geometry)
  "Return the region: @env{CAPTURE_GEOMETRY}, the launcher's slurp, or our own.

Three answers, in the order a press produces them.  @env{CAPTURE_GEOMETRY} is what
a script or a test names a region with.  The file is what the launcher's own
@command{slurp} writes: it starts that one before this program exists, which is
the difference between a crosshair that waits for an interpreter and one that does
not - see @code{capture-selection-before}.  And a program started without a
launcher asks @command{slurp} itself, which is what every case but the keybinding
gets.

An answer is only taken when it is complete: the dimensions-only form is not a
region, because a recording that does not know where it starts records from the
corner."
  (let ((given (getenv "CAPTURE_GEOMETRY"))
        (file (getenv "CAPTURE_SELECTION_FILE")))
    (cond
      [(capture-named? given) given]
      [(capture-named? file)
       (capture-selection-from file (getenv "CAPTURE_SELECTION_PID"))]
      [else
        (capture-need "slurp")
        (let ((answer (command-output '("slurp"))))
          (and answer (not (string-null? answer)) answer))])))

(define (capture-named? value)
  "Return @code{#t} when @var{value} is a setting that is actually set."
  (and (string? value) (not (string-null? (string-trim-both value)))))

(define* (capture-selection-from file #:optional pid
                                 #:key (tries 1200) (pause 0.05))
  "Return what the @command{slurp} the launcher started answered, or @code{#f}.

The launcher writes the file and leaves it empty while the pointer is moving, so
the wait is for content rather than for the process: a tenth of a second of
selecting is a tenth of a second of this program sleeping, and there is nothing
to do until the answer is there.  When the process is gone and the file is still
empty, the selection was abandoned - Escape is an answer, and it is
@code{#f} - which is why the pid is passed: a file alone cannot tell \"not yet\"
from \"never\".

@var{tries} of @var{pause} is a minute, which is longer than anybody selects for
and the bound that keeps a lost pid from waiting forever."
  (define (answer)
    (catch #t
           (lambda ()
             (string-trim-both
              (call-with-input-file file get-string-all)))
           (lambda arguments "")))
  (define (gone?)
    (and pid
      (not (string-null? pid))
      (not (file-exists? (format #f "/proc/~a" pid)))))
  (define (finish text)
    (catch #t (lambda () (delete-file file)) (lambda arguments #t))
    (and (not (string-null? text)) text))
  (let loop ((remaining tries))
    (let ((text (answer)))
      (cond
        [(not (string-null? text)) (finish text)]
        ;; The last look before "nothing": a slurp that exited may have written
        ;; between this read and the check that it is gone.
        [(gone?) (finish (answer))]
        [(zero? remaining) (finish "")]
        [else (capture-pause pause) (loop (- remaining 1))]))))

;; ===========================================
;; Finishing a recording
;; ===========================================

(define (capture-finish-video mode)
  "Stop the video recording @var{mode} tracks, check it, and copy its path."
  (when (capture-recording? mode)
    (when (capture-lock! mode)
      (dynamic-wind
        (lambda () #t)
        (lambda ()
          (capture-stop-recorder mode)
          (let ((file (capture-finish-file mode)))
            (unless (and file (> (capture-file-size file) 0))
              (capture-die "the recording came out empty: see ~a"
                           (capture-state-path mode ".stop.log")))
            (unless (capture-playable? file)
              (capture-die "the recording is not playable: see ~a"
                           (capture-state-path mode ".stop.log")))
            (capture-clip-text file)
            (capture-notify 'normal "Recording saved"
                            (format #f "~a (path copied to the clipboard)" file)
                            #:icon "media-record-symbolic")
            (capture-print file)
            0))
        (lambda () (capture-unlock! mode))))))

(define (capture-finish-gif mode)
  "Stop the GIF recording @var{mode} tracks and encode what it recorded."
  (when (capture-recording? mode)
    (when (capture-lock! mode)
      (dynamic-wind
        (lambda () #t)
        (lambda ()
          (capture-stop-recorder mode)
          (let ((file (capture-finish-file mode)))
            (unless file
              (capture-die "no recording to convert: see ~a"
                           (capture-state-path mode ".stop.log")))
            (unless (capture-playable? file)
              (capture-die "the recording is not playable: see ~a"
                           (capture-state-path mode ".stop.log")))
            (let ((target (format #f "~a/gif-~a.gif"
                                  (capture-gifs-dir) (capture-stamp))))
              (capture-encode-gif file target (capture-preset-of mode))
              (capture-delete! file)
              (capture-clip-file target "image/gif")
              (capture-notify 'normal "GIF saved"
                              (format #f "~a (copied to the clipboard)" target)
                              #:icon "image-x-generic-symbolic")
              (capture-print target)
              0)))
        (lambda () (capture-unlock! mode))))))

;; ===========================================
;; Encoding a GIF
;; ===========================================

(define (capture-gif-encoder)
  "Return the GIF encoder this machine uses, or refuse a name nobody knows.

@env{CAPTURE_GIF_ENCODER} is @code{auto}, @code{gifski} or @code{ffmpeg}: the
first takes gifski when it is installed, and the other two exist so a machine - or
a case - can insist on one path."
  (let ((requested (or (getenv "CAPTURE_GIF_ENCODER") "auto")))
    (cond
      [(string=? requested "gifski") 'gifski]
      [(string=? requested "ffmpeg") 'ffmpeg]
      [(string=? requested "auto") (if (command-on-path? "gifski") 'gifski 'ffmpeg)]
      [else
        (capture-die "CAPTURE_GIF_ENCODER must be auto, gifski or ffmpeg")])))

(define (capture-lossy target lossy)
  "Rewrite @var{target} with gifsicle's lossy compression, in place."
  (let ((optimised (string-append target ".opt")))
    (when (zero? (command-run (capture-gifsicle-lossy-argv target optimised
                                                           #:lossy lossy)))
      (rename-file optimised target))))

(define* (capture-encode-gif source target preset #:key encoder)
  "Encode @var{source} into the GIF @var{target} with @var{preset}, and answer its path.

@var{encoder} is @code{'gifski} or @code{'ffmpeg}, and defaults to what
@env{CAPTURE_GIF_ENCODER} asks for.  A source with nothing in it is refused
before an encoder is started, because an empty GIF that looks like a failure of
the encoder is a person debugging the wrong program."
  (unless (> (capture-file-size source) 0)
    (capture-die "the recording came out empty"))
  (capture-need "ffmpeg")
  (let* ((encoder (or encoder (capture-gif-encoder)))
         (settings (capture-gif-preset preset))
         (filter (assoc-ref settings 'filter))
         (fps (assoc-ref settings 'fps))
         (colors (assoc-ref settings 'colors))
         (lossy (assoc-ref settings 'lossy))
         (palette (format #f "~a/palette-~a.png" (capture-state-dir) preset)))
    (capture-delete! target)
    (if (eq? encoder 'gifski)
      (begin
        (capture-need "gifski")
        (unless (capture-pipeline
                 (list (capture-gif-frames-argv source filter)
                       (capture-gifski-argv target #:fps fps
                                            #:quality (assoc-ref settings 'quality))))
          (capture-die "gifski could not encode ~a" source)))
      (begin
        (capture-run (capture-gif-palette-argv source filter
                                               #:colors colors
                                               #:palette palette)
                     "ffmpeg could not build a palette for ~a" source)
        (capture-run (capture-gif-palette-use-argv source filter
                                                   #:palette palette
                                                   #:target target)
                     "ffmpeg could not encode ~a" target)))
    (when (and (> lossy 0) (command-on-path? "gifsicle"))
      (capture-lossy target lossy))
    (unless (> (capture-file-size target) 0)
      (capture-die "the GIF came out empty"))
    target))

;; ===========================================
;; The verbs
;; ===========================================

(define (capture-shot-path)
  "Return the path a screenshot of this moment is saved at."
  (format #f "~a/screen-~a-~a.png"
          (capture-screenshots-dir) (capture-stamp) (getpid)))

(define* (capture-keep-shot file #:key annotate? clip? (title "Screenshot saved"))
  "Annotate @var{file} when asked, copy it, announce it, and print its path."
  (when annotate? (capture-annotate-file file))
  (when clip? (capture-clip-file file "image/png"))
  (capture-notify 'normal title file)
  (capture-print file))

(define* (capture-shot-region options #:key save? annotate? clip?)
  "Take a screenshot of the region slurp - or @option{--geometry} - names."
  (capture-need "grim")
  (let ((geometry (or (capture-option options "--geometry")
                    (capture-select-geometry))))
    (unless geometry
      (capture-notify 'low "Capture" "nothing selected")
      (exit 0))
    (if save?
      (let ((file (capture-shot-path)))
        (capture-run (capture-grim-argv #:geometry geometry #:file file)
                     "grim could not capture ~a" geometry)
        (capture-keep-shot file #:annotate? annotate? #:clip? clip?)
        0)
      (begin
        (capture-need "wl-copy")
        (unless (capture-pipeline
                 (list (capture-grim-argv #:geometry geometry #:stdout? #t)
                       (list "wl-copy" "--type" "image/png")))
          (capture-die "grim could not capture ~a" geometry))
        (capture-notify 'normal "Screenshot copied"
                        "the region is on the clipboard")
        0))))

(define* (capture-shot-output options #:key save? annotate? clip?)
  "Take a screenshot of the focused output, or of every screen when none answers."
  (capture-need "grim")
  (let ((output (capture-focused-output)))
    (if save?
      (let ((file (capture-shot-path)))
        (capture-run (capture-grim-argv #:output output #:file file)
                     "grim could not capture ~a" (or output "the screen"))
        (capture-keep-shot file #:annotate? annotate? #:clip? clip?)
        0)
      (begin
        (capture-need "wl-copy")
        (unless (capture-pipeline
                 (list (capture-grim-argv #:output output #:stdout? #t)
                       (list "wl-copy" "--type" "image/png")))
          (capture-die "grim could not capture ~a" (or output "the screen")))
        (capture-notify 'normal "Screenshot copied"
                        "the output is on the clipboard")
        0))))

(define* (capture-wait-for-shot before
                                #:key (tries 30) (pause 0.02) (slowest 0.1))
  "Return the picture that appeared in the screenshots directory, or @code{#f}.

niri writes the file itself, at the path its own configuration names, and tells
nobody which one it wrote.  The set of pictures that were there before the action
is what makes this precise; a timestamp would miss one written in the same second
as the marker it was compared to.

The file lands in tens of milliseconds, so the first looks are @var{pause} apart
and the wait backs off to @var{slowest}: a fixed tenth of a second was the
granularity a window screenshot was rounded up to, and the directory is read once
per look rather than once per hundred milliseconds for the whole of @var{tries}.
@var{tries} of them is about three seconds, which is what the fixed tenth of a
second gave before: the patience is the same, only the first look is sooner."
  (let loop ((remaining tries) (pause pause))
    (let ((new (remove (lambda (path) (member path before))
                       (capture-files (capture-screenshots-dir) ".png"))))
      (cond
        [(pair? new) (capture-newest new)]
        [(zero? remaining) #f]
        [else
          (capture-pause pause)
          (loop (- remaining 1) (min slowest (* pause 2)))]))))

(define* (capture-shot-window #:key annotate? clip?)
  "Take a screenshot of the focused window, through the compositor's own action."
  (capture-need "niri")
  (let ((before (capture-files (capture-screenshots-dir) ".png")))
    (capture-run '("niri" "msg" "action" "screenshot-window")
                 "niri could not capture the focused window")
    (let ((file (capture-wait-for-shot before)))
      (unless file
        (capture-die
         "niri wrote no screenshot to ~a: check screenshot-path in its config"
         (capture-screenshots-dir)))
      (capture-keep-shot file #:annotate? annotate? #:clip? clip?
                         #:title "Window screenshot saved"))))

(define (capture-shot arguments)
  "Take a screenshot of a region, an output or a window."
  (let* ((parsed (capture-arguments
                  "shot" arguments
                  #:valued '("--geometry")
                  #:flags '("--annotate" "--clipboard" "--no-clipboard")))
         (positional (car parsed))
         (options (cdr parsed))
         (area (or (and (pair? positional) (first positional)) "region"))
         (save? (not (capture-option options "--clipboard")))
         (clip? (not (capture-option options "--no-clipboard")))
         (annotate? (capture-option options "--annotate")))
    (capture-ensure-dirs)
    (cond
      [(string=? area "region")
       (capture-shot-region options #:save? save? #:clip? clip?
                            #:annotate? annotate?)]
      [(string=? area "output")
       (capture-shot-output options #:save? save? #:clip? clip?
                            #:annotate? annotate?)]
      [(string=? area "window")
       (capture-shot-window #:clip? clip? #:annotate? annotate?)]
      [else
        (capture-die "shot: '~a' is not a region, an output or a window" area)])))

(define (capture-seconds options verb)
  "Return how long a recording runs for, or 0 for a toggle.

A number nobody can read is refused rather than treated as no timer: a recording
that never stops is the failure this option exists to prevent."
  (let* ((text (capture-option options "--seconds"))
         (number (and text (string->number text))))
    (cond
      [(not text) 0]
      [number (inexact->exact (max 0 (floor number)))]
      [else (capture-die "~a: --seconds takes a number, not '~a'" verb text)])))

(define (capture-gif arguments)
  "Record a GIF of a region or an output, or convert the recording that is running.

A GIF is a toggle: the first run starts a recording named by its preset and its
area, and the second - or the @option{--seconds} timer - stops that recording and
encodes it."
  (let* ((parsed (capture-arguments "gif" arguments
                                    #:valued '("--seconds" "--geometry")
                                    #:flags '("--low" "--high")))
         (positional (car parsed))
         (options (cdr parsed))
         (area (or (and (pair? positional) (first positional)) "region"))
         (preset (if (capture-option options "--low") 'low 'high))
         (seconds (capture-seconds options "gif"))
         (mode (capture-mode-name 'gif area
                                  #:preset (symbol->string preset))))
    (capture-ensure-dirs)
    (if (capture-recording? mode)
      (capture-finish-gif mode)
      (begin
        (unless (member area '("region" "output"))
          (capture-die "gif: '~a' is not a region or an output" area))
        (let ((file (format #f "~a/~a.mp4" (capture-state-dir) mode))
              (geometry (if (string=? area "region")
                          (capture-region-geometry options)
                          #f)))
          (capture-start-recorder mode file geometry)
          (capture-later seconds (lambda () (capture-finish-gif mode))
                         #:log (capture-state-path mode ".stop.log"))
          (capture-notify 'normal "GIF recording started"
                          "press the same key again to convert it"
                          #:icon "image-x-generic-symbolic")
          0)))))

(define (capture-video arguments)
  "Record a video of a region or an output, as a toggle."
  (let* ((parsed (capture-arguments "video" arguments
                                    #:valued '("--seconds" "--geometry")
                                    #:flags '("--hevc")))
         (positional (car parsed))
         (options (cdr parsed))
         (area (or (and (pair? positional) (first positional)) "output"))
         (codec (if (capture-option options "--hevc") 'hevc 'h264))
         (seconds (capture-seconds options "video"))
         (mode (capture-mode-name 'video area)))
    (capture-ensure-dirs)
    (if (capture-recording? mode)
      (capture-finish-video mode)
      (begin
        (unless (member area '("region" "output"))
          (capture-die
           "video: '~a' cannot be recorded: a window needs a portal recorder such as OBS"
           area))
        (let ((file (format #f "~a/rec-~a.mp4" (capture-videos-dir) (capture-stamp)))
              (geometry (if (string=? area "region")
                          (capture-region-geometry options)
                          #f)))
          (capture-start-recorder mode file geometry #:codec codec)
          (capture-later seconds (lambda () (capture-finish-video mode))
                         #:log (capture-state-path mode ".stop.log"))
          (capture-notify 'normal "Recording started"
                          "press the same key again to stop"
                          #:icon "media-record-symbolic")
          0)))))

(define (capture-gif-from arguments)
  "Convert a video that already exists into a GIF."
  (let* ((parsed (capture-arguments "gif-from" arguments
                                    #:flags '("--low" "--high")))
         (positional (car parsed))
         (options (cdr parsed))
         (source (and (pair? positional) (first positional)))
         (preset (if (capture-option options "--low") 'low 'high)))
    (unless source
      (capture-die "gif-from: name a video file"))
    (unless (file-exists? source)
      (capture-die "gif-from: ~a does not exist" source))
    (capture-ensure-dirs)
    (let ((target (format #f "~a/gif-~a.gif" (capture-gifs-dir) (capture-stamp))))
      (capture-encode-gif source target preset)
      (capture-clip-file target "image/gif")
      (capture-notify 'normal "GIF saved"
                      (format #f "~a (copied to the clipboard)" target)
                      #:icon "image-x-generic-symbolic")
      (capture-print target)
      0)))

;; ===========================================
;; Editing what was captured
;; ===========================================

(define capture-gif-edit-pixel-options
  '("--start" "--duration" "--speed" "--hue" "--saturation" "--brightness"
    "--contrast" "--fps" "--reverse"))

(define (capture-ffmpeg-input-arguments options)
  "Return the cut a GIF edit asks for, as the flags ffmpeg takes before @code{-i}."
  (append (if (capture-option options "--start")
            (list "-ss" (capture-option options "--start")) '())
          (if (capture-option options "--duration")
            (list "-t" (capture-option options "--duration")) '())))

(define (capture-gif-edit-pixels source target options)
  "Edit @var{source} into @var{target} through ffmpeg, and refuse when it is empty.

Anything that has to look at the frames comes here: a speed change, a hue, a
trim, a reverse.  gifsicle would have to decode them to do the same, and its
answer would be a re-encoded GIF with a palette nobody chose."
  (capture-need "ffmpeg")
  (capture-delete! target)
  (let* ((chain (capture-gif-edit-chain options))
         (input (capture-ffmpeg-input-arguments options))
         (fps (or (capture-option options "--fps") (capture-gif-fps)))
         (colors (or (capture-option options "--colors") (capture-gif-colors)))
         (palette (format #f "~a/palette-edit.png" (capture-state-dir)))
         (lossy (capture-option options "--lossy")))
    (if (command-on-path? "gifski")
      (unless (capture-pipeline
               (list (capture-gif-frames-argv source chain #:input input)
                     (capture-gifski-argv target #:fps fps)))
        (capture-die "gifski could not edit ~a" source))
      (begin
        (capture-run (capture-gif-palette-argv source chain
                                               #:colors colors
                                               #:palette palette
                                               #:input input)
                     "ffmpeg could not build a palette for ~a" source)
        (capture-run (capture-gif-palette-use-argv source chain
                                                   #:palette palette
                                                   #:target target
                                                   #:input input)
                     "ffmpeg could not edit ~a" target)))
    (when (and lossy (command-on-path? "gifsicle"))
      (capture-lossy target lossy))))

(define (capture-gif-edit arguments)
  "Edit a GIF: cut it, change its speed, crop or resize it, change its colours or
its hue, reverse it, or make it smaller."
  (let* ((parsed (capture-arguments
                  "gif-edit" arguments
                  #:valued '("--start" "--duration" "--speed" "--crop" "--resize"
                             "--width" "--colors" "--hue" "--saturation"
                             "--brightness" "--contrast" "--fps" "--lossy")
                  #:flags '("--reverse")))
         (positional (car parsed))
         (options (cdr parsed))
         (crop (capture-option options "--crop"))
         (source (or (and (pair? positional) (first positional))
                   (capture-latest-file (capture-gifs-dir) ".gif"))))
    (capture-ensure-dirs)
    (when (and crop (not (capture-crop-filter crop)))
      (capture-die "gif-edit: --crop takes X,Y+WxH, not '~a'" crop))
    (unless (file-exists? source)
      (capture-die "gif-edit: ~a is not a GIF" source))
    (let ((target (capture-edit-target source)))
      (if (any (lambda (name) (assoc name options)) capture-gif-edit-pixel-options)
        (capture-gif-edit-pixels source target options)
        (capture-run (capture-gif-edit-gifsicle-argv source target options)
                     "gifsicle could not edit ~a" source))
      (unless (> (capture-file-size target) 0)
        (capture-die "the edited GIF came out empty"))
      (capture-clip-file target "image/gif")
      (capture-notify 'normal "GIF edited"
                      (format #f "~a (copied to the clipboard)" target)
                      #:icon "image-x-generic-symbolic")
      (capture-print target)
      0)))

(define (capture-annotation-editor)
  "Return the annotation editor this machine has, or refuse with the list of them."
  (or (find command-on-path? '("satty" "swappy" "gimp"))
    (capture-die "no annotation editor: install satty, swappy or gimp")))

(define (capture-annotate-file file)
  "Open @var{file} in the configured annotator, in place.

Annotation is optional and so is its failure: a screenshot that never appeared
because an editor is missing is worse than the plain one already on disk."
  (let ((tool (capture-annotate-tool)))
    (if (command-on-path? tool)
      (unless (zero? (command-run (list tool "--filename" file
                                        "--output-filename" file
                                        "--copy-command" "wl-copy")))
        (capture-notify
         'low "Capture" "annotation failed; kept the plain screenshot"))
      (capture-notify
       'low "Capture"
       (format #f "annotation needs ~a; kept the plain screenshot" tool)))))

(define (capture-run-editor editor target out)
  "Run @var{editor} on @var{target}, writing the result to @var{out}."
  (cond
    [(string=? editor "satty")
     (capture-run (list editor "--filename" target "--output-filename" out
                        "--copy-command" "wl-copy")
                  "satty could not annotate ~a" target)]
    [(string=? editor "swappy")
     (capture-run (list editor "--file" target "--output" out)
                  "swappy could not annotate ~a" target)]
    [(string=? editor "gimp")
     (command-capture (command-spawn-argv (list editor target)))]
    [else
      (capture-die "annotate: ~a is not an editor this knows" editor)]))

(define (capture-annotate arguments)
  "Annotate a screenshot into a new file beside it."
  (let* ((parsed (capture-arguments "annotate" arguments
                                    #:valued '("--editor")))
         (positional (car parsed))
         (options (cdr parsed))
         (target (or (and (pair? positional) (first positional))
                   (capture-latest-file (capture-screenshots-dir) ".png")))
         (editor (or (capture-option options "--editor")
                   (capture-annotation-editor)))
         (out (format #f "~a-annotated.png" (capture-stem target))))
    (capture-ensure-dirs)
    (unless (file-exists? target)
      (capture-die "annotate: ~a does not exist" target))
    (capture-run-editor editor target out)
    (if (> (capture-file-size out) 0)
      (begin
        (capture-clip-file out "image/png")
        (capture-notify 'normal "Screenshot edited"
                        (format #f "~a (copied to the clipboard)" out))
        (capture-print out)
        0)
      (begin
        (capture-notify 'low "Screenshot editor closed"
                        (format #f "~a is unchanged" target))
        0))))

;; ===========================================
;; The menus
;; ===========================================

(define (capture-scope-area scope)
  "Return the area a menu row names: the whole screen is one output."
  (cond
    [(string=? scope "Whole screen") "output"]
    [(string=? scope "Region") "region"]
    [(string=? scope "Window") "window"]
    [else #f]))

(define (capture-choose)
  "Ask what to take and of how much of the screen, then run the verb the keys run.

The menu and the bindings cannot drift apart, because the menu runs the same
verbs: what it adds is two questions, not a second implementation."
  (let ((what (capture-zen-menu "Capture" '("Screenshot" "GIF" "Video"))))
    (when what
      (capture-ensure-dirs)
      (let* ((scopes (if (string=? what "Screenshot")
                       '("Whole screen" "Region" "Window")
                       '("Whole screen" "Region")))
             (scope (capture-zen-menu "How much?" scopes))
             (area (and scope (capture-scope-area scope))))
        (cond
          [(not area) 0]
          [(string=? what "Screenshot") (capture-shot (list area))]
          [(string=? what "GIF") (capture-gif (list area))]
          [(string=? what "Video") (capture-video (list area))]
          [else 0])))))

(define (capture-studio-edit file . questions)
  "Ask @var{questions} - an option, a prompt and a default - and run the edit.

A dialog nobody answered is the whole menu being dismissed: the edit does not run
with the defaults, because a value nobody chose is not an answer."
  (let loop ((rest questions) (arguments (list file)))
    (if (null? rest)
      (capture-gif-edit (reverse arguments))
      (let ((value (capture-ask (second rest) (third rest))))
        (unless value (exit 0))
        (loop (cdddr rest) (cons* value (first rest) arguments))))))

(define (capture-studio-screenshot)
  "Pick a screenshot and do one of the things worth doing to it from a keypress."
  (let* ((file (capture-pick-file (capture-screenshots-dir) "*.png" "Screenshot"))
         (action (and file
                   (capture-zen-menu
                    "Do what?"
                    '("annotate" "open in GIMP" "copy the path"
                      "scale to half")))))
    (cond
      [(not action) 0]
      [(string=? action "annotate") (capture-annotate (list file))]
      [(string=? action "open in GIMP")
       (capture-need "gimp")
       (command-capture (command-spawn-argv (list "gimp" file)))
       0]
      [(string=? action "copy the path")
       (capture-clip-text file)
       (capture-notify 'normal "Path copied" file)
       0]
      [(string=? action "scale to half")
       (capture-need "magick")
       (let ((scaled (format #f "~a-half.png" (capture-stem file))))
         (capture-run (list "magick" file "-resize" "50%" scaled)
                      "magick could not scale ~a" file)
         (capture-clip-file scaled "image/png")
         (capture-notify 'normal "Screenshot scaled"
                         (format #f "~a (copied to the clipboard)" scaled))
         0)]
      [else 0])))

(define (capture-studio-gif)
  "Pick a GIF and do one of the edits a menu can ask for."
  (let* ((file (capture-pick-file (capture-gifs-dir) "*.gif" "GIF"))
         (action (and file
                   (capture-zen-menu
                    "Do what?"
                    '("cut (start, duration)" "speed" "crop" "width"
                      "colours" "hue and saturation"
                      "brightness and contrast" "reverse"
                      "make it smaller")))))
    (cond
      [(not action) 0]
      [(string-prefix? "cut" action)
       (capture-studio-edit file "--start" "Start (s)" "0"
                            "--duration" "Duration (s)" "3")]
      [(string=? action "speed")
       (capture-studio-edit file "--speed" "Speed factor" "2")]
      [(string=? action "crop")
       (capture-studio-edit file "--crop" "Crop X,Y+WxH" "0,0+640x400")]
      [(string=? action "width")
       (capture-studio-edit file "--width" "Width" "640")]
      [(string=? action "colours")
       (capture-studio-edit file "--colors" "Colours" "128")]
      [(string-prefix? "hue" action)
       (capture-studio-edit file "--hue" "Hue degrees" "90"
                            "--saturation" "Saturation" "1.4")]
      [(string-prefix? "brightness" action)
       (capture-studio-edit file "--brightness" "Brightness (-1..1)" "0.1"
                            "--contrast" "Contrast (0..2)" "1.1")]
      [(string=? action "reverse") (capture-gif-edit (list file "--reverse"))]
      [(string-contains action "smaller")
       (capture-gif-edit (list file "--lossy" "80"))]
      [else 0])))

(define (capture-studio arguments)
  "The menu over the last screenshots and GIFs: the few edits worth a keypress."
  (capture-ensure-dirs)
  (let ((kind (or (and (pair? arguments) (first arguments))
                (capture-zen-menu "Edit what?" '("screenshot" "gif")))))
    (cond
      [(not kind) 0]
      [(string-prefix? "screenshot" kind) (capture-studio-screenshot)]
      [(string-prefix? "gif" kind) (capture-studio-gif)]
      [else 0])))

;; ===========================================
;; What is recording, and what to do about it
;; ===========================================

(define (capture-pid-modes)
  "Return the recordings this machine has a pid file for."
  (map (lambda (path) (string-drop-right (basename path) (string-length ".pid")))
       (capture-files (capture-state-dir) ".pid")))

(define (capture-status)
  "Print what is recording now, and answer 0.

The answer is one line per recording because that is what a person typing it can
read, and because it is what a script that waited for a recording to start reads."
  (let ((modes (capture-pid-modes)))
    (if (null? modes)
      (capture-print "nothing is recording")
      (for-each (lambda (mode) (format #t "~a\trunning~%" mode)) modes))
    0))

(define (capture-stop)
  "Stop every recording this machine knows about, and forget them.

@option{stop} is what the session's cleanup and a person who lost track of the
keys use: it asks each recorder to finish, which is the same SIGINT the key would
have sent, so the files that exist are playable."
  (for-each (lambda (mode)
              (let ((pid (capture-recorder-pid mode)))
                (capture-delete! (capture-state-path mode ".pid"))
                (when pid (capture-signal pid SIGINT))
                (format #t "stopped ~a~%" mode)))
            (capture-pid-modes))
  0)

;; ===========================================
;; What this program drives
;; ===========================================

(define capture-doctor-tools
  '("grim" "slurp" "wl-copy" "fyi" "zenity" "ffmpeg" "gifsicle" "magick"))

(define (capture-doctor-hint missing?)
  "Return the report's last line: what to install, or that nothing is absent."
  (if missing?
    (G_ "install with: maak install-xbps or maak install-apt, and maak install-nix-packages")
    (G_ "every capture tool is installed")))

(define* (capture-doctor-report #:key (present? command-on-path?))
  "Return @code{(@var{missing?} . @var{lines})}: what the stack needs and what is absent.

A recorder is a choice between two programs and an annotation editor between
three, so a machine with either of each is complete; everything else is named one
by one.  @code{gifski} is the one absence that is not a failure, because the
ffmpeg palette encodes the same GIF more slowly.

@example
(capture-doctor-report #:present? (lambda (program) #t))
@result{} (#f \"every capture tool is installed\")
@end example"
  (let* ((absent (remove present? capture-doctor-tools))
         (no-recorder? (not (or (present? "wl-screenrec")
                              (present? "wf-recorder"))))
         (no-editor? (not (or (present? "satty") (present? "swappy")
                            (present? "gimp"))))
         (missing? (or (pair? absent) no-recorder? no-editor?))
         (lines (append
                 (map (lambda (tool) (format #f (G_ "missing: ~a") tool))
                      absent)
                 (if no-recorder?
                   (list (G_ "missing: a recorder (wl-screenrec or wf-recorder)"))
                   '())
                 (if no-editor?
                   (list (G_ "missing: an annotation editor (satty, swappy or gimp)"))
                   '())
                 (if (present? "gifski")
                   '()
                   (list (G_ "optional: gifski (ffmpeg encodes the GIF without it)")))))
         (hint (capture-doctor-hint missing?)))
    (cons missing? (append lines (list hint)))))

(define (capture-doctor)
  "Print what is missing from the capture stack, and answer whether anything is."
  (let* ((report (capture-doctor-report))
         (missing? (car report)))
    (for-each capture-print (cdr report))
    (if missing? 1 0)))

;; ===========================================
;; What a person types
;; ===========================================

(define* (capture-usage #:optional (port (current-output-port)))
  "Write what the program takes on @var{port}, and answer 0.

The interface is this text: twelve verbs and the options each one reads, which is
what a person types and what a binding runs."
  (display "heks-capture: pictures and recordings of this desktop

  heks-capture shot region|output|window [--annotate] [--clipboard] [--geometry G]
      A region, the focused output or the focused window.  Saved and copied by
      default; --clipboard keeps it off the disk, --annotate opens the annotator.

  heks-capture gif region|output [--low] [--seconds N] [--geometry G]
      A GIF as a toggle: the same command starts the recording and converts it.
      --low cuts the width, the frame rate and the palette for chat-sized files.
      CAPTURE_GIF_ENCODER=auto|gifski|ffmpeg picks the encoder; auto prefers gifski.

  heks-capture video region|output [--hevc] [--seconds N] [--geometry G]
      A video recording as a toggle; the file's path is copied when it stops.

  heks-capture gif-edit [FILE] [--start S] [--duration S] [--speed F] [--crop X,Y+WxH]
                           [--width W] [--resize WxH] [--colors N] [--hue DEG]
                           [--saturation F] [--brightness F] [--contrast F]
                           [--reverse] [--fps N] [--lossy N]
      Edit a GIF: gifsicle handles crops, resizes and palettes without
      re-encoding; speed, trim, hue and reverse go through ffmpeg.

  heks-capture annotate [FILE] [--editor satty|swappy|gimp]
      Annotate the newest screenshot (or FILE) in the first editor
      installed; the result is a new -annotated.png beside it.

  heks-capture choose
      One menu: screenshot, GIF or video, then the whole screen or a region.

  heks-capture doctor
      What the program needs and what is missing, with where to get it.

  heks-capture studio [screenshot|gif]
      The same edits as the menu, answering prompts.

  heks-capture gif-from FILE [--low]
      Convert a video that already exists into a GIF.

  heks-capture status | stop
      What is recording now, and a way to stop all of it.
"
           port)
  0)

;; ===========================================
;; The program
;; ===========================================

(define* (capture-main args #:key (settings '()))
  "Answer the verb @var{args} names, and exit with a status a caller can read.

@var{args} is @code{(command-line)}.  @var{settings} is what the launcher carries:
the directories, the frame rates and the quality knobs belong to the machine this
was rendered for, and the program that runs on the machine cannot read them where
they were set.

@example
(capture-main '(\"heks-capture\" \"doctor\"))
@end example"
  (parameterize ((capture-screenshots-dir
                  (capture-expand (capture-setting settings 'screenshots-dir
                                                   (capture-screenshots-dir))))
                 (capture-gifs-dir
                  (capture-expand (capture-setting settings 'gifs-dir
                                                   (capture-gifs-dir))))
                 (capture-videos-dir
                  (capture-expand (capture-setting settings 'videos-dir
                                                   (capture-videos-dir))))
                 (capture-video-fps
                  (capture-setting settings 'video-fps (capture-video-fps)))
                 (capture-video-crf
                  (capture-setting settings 'video-crf (capture-video-crf)))
                 (capture-video-audio?
                  (capture-setting settings 'video-audio (capture-video-audio?)))
                 (capture-gif-fps
                  (capture-setting settings 'gif-fps (capture-gif-fps)))
                 (capture-gif-width
                  (capture-setting settings 'gif-width (capture-gif-width)))
                 (capture-gif-quality
                  (capture-setting settings 'gif-quality (capture-gif-quality)))
                 (capture-gif-colors
                  (capture-setting settings 'gif-colors (capture-gif-colors)))
                 (capture-gif-low-fps
                  (capture-setting settings 'gif-low-fps (capture-gif-low-fps)))
                 (capture-gif-low-width
                  (capture-setting settings 'gif-low-width (capture-gif-low-width)))
                 (capture-gif-low-quality
                  (capture-setting settings 'gif-low-quality
                                   (capture-gif-low-quality)))
                 (capture-gif-low-colors
                  (capture-setting settings 'gif-low-colors
                                   (capture-gif-low-colors)))
                 (capture-gif-lossy
                  (capture-setting settings 'gif-lossy (capture-gif-lossy)))
                 (capture-annotate-tool
                  (capture-setting settings 'annotate-tool
                                   (capture-annotate-tool))))
    (let ((command (and (pair? (cdr args)) (second args)))
          (rest (if (pair? (cdr args)) (cddr args) '())))
      (exit
       (cond
         [(not command) (capture-usage (current-error-port)) 2]
         [(string=? command "shot") (capture-shot rest)]
         [(string=? command "gif") (capture-gif rest)]
         [(string=? command "video") (capture-video rest)]
         [(string=? command "gif-from") (capture-gif-from rest)]
         [(string=? command "gif-edit") (capture-gif-edit rest)]
         [(string=? command "annotate") (capture-annotate rest)]
         [(string=? command "choose") (capture-choose)]
         [(string=? command "doctor") (capture-doctor)]
         [(string=? command "studio") (capture-studio rest)]
         [(string=? command "status") (capture-status)]
         [(string=? command "stop") (capture-stop)]
         [(member command '("help" "-h" "--help")) (capture-usage)]
         [else (capture-usage (current-error-port)) 2])))))

;; ===========================================
;; Installing it
;; ===========================================

(define (capture-selection-before)
  "Return the launcher's shell that starts the selection overlay first.

The one thing a person waits for when the key is pressed is the crosshair, and
nothing that draws it needs this tree: @command{slurp} is a program of its own.
So the launcher starts it before the interpreter, writes its answer to a file the
program reads, and the module graph loads while the pointer is still moving.  The
whole delay a region capture had in front of the overlay was the interpreter and
the twenty modules it loads - 60 to 90 ms of a press that felt slow - and none of
it has to be in front of the crosshair.

Only the verbs that select a region take it.  `shot output', `shot window',
`annotate` and `gif-from` name their region another way, and a `--geometry` the
caller passed is already the answer.

A cancelled selection is the launcher's too, which is why its answer is a file and
a pid rather than a value: an empty file whose slurp has gone is Escape, and
`capture-selection-from` reads it as `#f` rather than asking again."
  "selection=\"\"
case \"${1-} ${2-}\" in
    \"shot region\"|\"gif region\"|\"video region\")
        case \" $* \" in
            *\" --geometry \"*) ;;
            *)
                # A geometry a caller or a script already named is the answer: a
                # person is not asked to draw what is written down.
                if [ -n \"${CAPTURE_GEOMETRY-}\" ]; then
                    :
                elif command -v slurp >/dev/null 2>&1; then
                    # A machine without slurp says so from the program, which is
                    # where the sentence about a missing tool already lives.
                    selection=\"$(mktemp \"${TMPDIR:-/tmp}/heks-selection-XXXXXX\")\"
                    slurp >\"$selection\" 2>/dev/null &
                    CAPTURE_SELECTION_FILE=\"$selection\"
                    CAPTURE_SELECTION_PID=$!
                    export CAPTURE_SELECTION_FILE CAPTURE_SELECTION_PID
                fi
                ;;
        esac
        ;;
esac
")

(define (capture-script)
  "Return @file{heks-capture}: the launcher of the capture program.

The program is @code{capture-main}'s, and the settings travel in the launcher
expression because they are the machine's: the directories, the frame rates and
the quality knobs the module was rendered with.  The selection overlay is started
before that expression is evaluated, for the reason
@code{capture-selection-before} gives."
  (machine-launcher (capture-script-filename) "heks-linux capture"
                    #:before (capture-selection-before)
                    #:form (format #f "(capture-main (command-line) #:settings ~a)"
                                   (capture-settings-expression
                                    (capture-settings)))))

(define (install-capture-config)
  "Write @file{heks-capture} to @code{capture-script-dir} with mode #o755.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/capture-settings.scm} first, so the
directories, the frame rates and the quality knobs can be changed per machine
without editing this file."
  (log-info s "Installing capture tooling")
  (load-local-overrides '(heks-linux capture) 'capture-settings)
  (parameterize ((capture-screenshots-dir
                  (capture-expand (capture-screenshots-dir)))
                 (capture-gifs-dir (capture-expand (capture-gifs-dir)))
                 (capture-videos-dir (capture-expand (capture-videos-dir))))
    (capture-ensure-dirs)
    (install-config-file! #:name (capture-script-filename)
                          #:dir (capture-expand (capture-script-dir))
                          #:contents (capture-script)
                          #:perms 493))
  (log-success s "Installed capture tooling"))

;;; capture.scm ends here
