;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-record-demo}: the demo GIF, recorded from a running session.
;;
;; The tour is a recording of the desktop this tree configures, made by the
;; programs the desktop already has rather than by synthetic input: a terminal
;; types its own command, the palette picker switches the palette, the dock shows
;; its launchpad, and hittir opens its launcher last and keeps it there.  The
;; clip goes to @code{(heks-linux capture)}'s own encoder, so the demo and the
;; capture keybinding are one GIF pipeline rather than two copies of one.
;;
;; Reproducible is the word the tour is written for, and it means four things:
;;
;; - The tour is data.  @code{demo-beats} is the list of beats the run plays,
;;   @option{--dry-run} prints it, and a case asserts on it, so the tour a
;;   recording took is the tour the manual describes.
;; - A palette switch is a function call.  @code{theme-menu-apply} is the
;;   procedure the picker program runs, so a beat ends when the switch it called
;;   ends instead of when a progress file the picker wrote happened to say so,
;;   and the palette names come from the registry rather than out of a pipe.
;; - The screen is not guessed at.  niri answers with JSON and the dock with its
;;   own REPL on a unix socket; both are read from Guile, and no @command{nc},
;;   @command{sed} or @command{grep} sits between two Guile programs.
;; - The encode is pinned.  Each preset names the width, frame rate, quality and
;;   palette it encodes with, @option{--width} reaches the encoder's own lanczos
;;   filter instead of a pre-scaling pass that scaled every clip twice, and the
;;   GIF leaves a SHA-256 beside it in the shape @command{sha256sum -c} reads.
;;
;; The tour takes a workspace of its own and gives the session back the one it
;; found, and the palette, the dock's auto-hide, the launchpad and the recorder
;; are put back by one @code{dynamic-wind} unwind - on success, on a failure and
;; on a signal - because a recording that left the desktop on the wrong palette
;; would be a recording of somebody else's afternoon.
;;
;; What this refuses: a lock screen (the session lock keeps the session locked
;; when the locker dies, so a recorded lock is a screen only a password clears),
;; an injected keystroke (nothing here injects one, and the Escape that would
;; close the launcher is exactly that), and a palette name the registry does not
;; carry (the settings file is what a bad name would corrupt, and its corruption
;; outlives the run).

;;; Code:

(define-module (heks-linux record-demo)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (json)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (heks-linux capture)
  #:use-module (heks-linux command)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:export (demo-presets
            demo-default-palette
            demo-default-output
            demo-default-options
            demo-option
            demo-set
            demo-flag
            demo-arguments
            demo-usage
            demo-tour-palettes
            demo-beats
            demo-beat?
            demo-beat-kind
            demo-beat-subject
            demo-beat-seconds
            demo-beat-line
            demo-recipe-lines
            demo-unknown-palettes
            demo-encode-preset
            demo-encode-width
            demo-encode-settings
            demo-encode
            demo-output-path
            demo-workspaces-from-json
            demo-focused-workspace
            demo-empty-workspace
            demo-last-workspace
            demo-workspace-target
            demo-dock-socket
            demo-dock-request
            demo-dock-autohide-request
            demo-dock-autohide-answer
            demo-dock-call
            demo-dock-autohide
            demo-dock-do
            demo-terminal-script
            demo-recorder-argv
            demo-session
            demo-session?
            demo-session-state
            demo-session-options
            demo-session-original-palette
            demo-session-cwd
            demo-session-launchpad-up
            set-demo-session-launchpad-up!
            demo-stop-recorder!
            demo-unwind!
            demo-record
            main))

;; ===========================================
;; Saying what happened
;; ===========================================

(define (demo-say text)
  "Write one line of what the tour did on standard error, and flush it.

Standard error, because the answer on standard output is the path of the GIF and
nothing else: a caller reads that line the way @command{heks-capture} promises it.
"
  (format (current-error-port) "[heks-record-demo] ~a~%" text)
  (force-output (current-error-port)))

(define (demo-log template . arguments)
  "Write one formatted line of what the tour did on standard error."
  (demo-say (apply format #f template arguments)))

(define (demo-refuse template . arguments)
  "Raise a refusal with the sentence a person and a case both read.

A refusal is the program's answer and not a crash: the tour learns why it could
not run before it touches the screen, and the top level prints the one line and
leaves with a status rather than a backtrace.
"
  (throw 'demo-refusal
         (format #f "FAILED: ~a" (apply format #f template arguments))))

(define (demo-pause seconds)
  "Wait @var{seconds}, which is a fraction in every hold and every poll."
  (when (> seconds 0)
    (usleep (inexact->exact (round (* seconds 1000000))))))

;; ===========================================
;; What a recording is asked for
;; ===========================================

;; Catppuccin Latte: light, legible at 640 px, and the palette the tour always had.
(define demo-default-palette "catppuccin-latte")

;; Where the GIF lands when `--output' is not given; a .sha256 lands beside it.
(define demo-default-output "heks-demo.gif")

;; The two encodes a demo GIF is made with, and the width each defaults to.
;;
;; Each is the capture program's own preset - its frame rate, quality, colours
;; and lossy knob - and the width this demo gives it: a full-width GIF of a
;; 2256-pixel desktop is a file nobody opens, and one scaler inside the encoder
;; is worth more than a pre-scaling pass that scaled every clip twice.
(define demo-presets
  '((small . ((preset . low) (width . 640)))
    (full . ((preset . high) (width . 1280)))))

(define demo-default-hold 1.2)
(define demo-default-scene-hold 1.8)
(define demo-default-overlay-hold 1.2)
(define demo-default-picker-hold 1.8)

;; The recording's frame rate.  Thirty, because the GIF's own preset samples at
;; twenty or twelve: a recorder asked for sixty spends the CPU and the disk on
;; frames the encoder throws away.
(define demo-record-fps 30)

;; The waits that are the scene's own rather than the tour's: the half second a
;; window is given to draw itself before the hold starts, the moment the launchpad
;; is given to finish going away, and how long any of those waits is allowed to
;; take before the tour goes on without it.
(define demo-window-settle 0.8)
(define demo-launchpad-settle 0.3)
(define demo-poll-interval 0.1)
(define demo-window-tries 50)
(define demo-launchpad-tries 30)

(define (demo-default-options)
  "Return the options a plain @command{heks-record-demo} runs with."
  (list (cons 'hold demo-default-hold)
        (cons 'scene demo-default-scene-hold)
        (cons 'overlay demo-default-overlay-hold)
        (cons 'picker-hold demo-default-picker-hold)
        (cons 'picker? #f)
        (cons 'terminal? #t)
        (cons 'launcher? #t)
        (cons 'launchpad? #t)
        (cons 'on-workspace? #t)
        (cons 'preset 'small)
        (cons 'output demo-default-output)
        (cons 'keep? #f)
        (cons 'dry-run? #f)
        (cons 'rehearse? #f)))

(define (demo-option options key)
  "Return the value @var{key} has in @var{options}, or @code{#f} when it is not set.

The options are an association list rather than a record because every one of
them is a value with a name: a case builds the options it tests by writing the
list, and @code{--dry-run} prints what the run was handed.
"
  (let ((entry (assq key options)))
    (and entry (cdr entry))))

(define (demo-set options key value)
  "Return @var{options} with @var{key} set to @var{value}."
  (acons key value options))

(define (demo-flag options key)
  "Return @var{options}' @var{key} as a boolean."
  (and (demo-option options key) #t))

(define (demo-decimal flag value)
  "Return @var{value} as a non-negative number, or refuse @var{flag}."
  (let ((number (and (string? value)
                  (not (string-null? value))
                  (string-every (lambda (character)
                                  (or (char-numeric? character)
                                    (char=? character #\.)))
                                value)
                  (string->number value))))
    (unless number
      (demo-refuse "~a needs a number of seconds, not '~a'" flag value))
    number))

(define (demo-whole flag value)
  "Return @var{value} as a whole number, or refuse @var{flag}."
  (let ((number (and (string? value)
                  (not (string-null? value))
                  (string-every char-numeric? value)
                  (string->number value))))
    (unless number
      (demo-refuse "~a needs a whole number, not '~a'" flag value))
    number))

(define (demo-needs-value flag rest)
  "Return the value @var{flag} takes from @var{rest}, or refuse it."
  (if (null? rest)
    (demo-refuse "~a needs a value" flag)
    (car rest)))

(define (demo-arguments arguments)
  "Return the options @var{arguments} name, as the alist every answer is read from.

@var{arguments} is @code{(cdr (command-line))}.  @option{--palette} accumulates
and everything else replaces what came before it, so the last flag of a kind wins
as it does in a shell.  A flag with no value, a value that is not the shape the
flag describes, and a flag this tour does not have are refused here, before the
screen is touched.
"
  (let loop ((rest arguments) (options (demo-default-options)))
    (if (null? rest)
      options
      (let ((flag (car rest)))
        (case (string->symbol flag)
          [(--palette)
           (let ((name (demo-needs-value flag (cdr rest))))
             (loop (cddr rest)
                   (demo-set options 'palettes
                             (append (or (demo-option options 'palettes) '())
                                     (list name)))))]
          [(--width)
           (loop (cddr rest)
                 (demo-set options 'width
                           (demo-whole flag (demo-needs-value flag (cdr rest)))))]
          [(--hold)
           (loop (cddr rest)
                 (demo-set options 'hold
                           (demo-decimal flag (demo-needs-value flag (cdr rest)))))]
          [(--scene)
           (loop (cddr rest)
                 (demo-set options 'scene
                           (demo-decimal flag (demo-needs-value flag (cdr rest)))))]
          [(--overlay)
           (loop (cddr rest)
                 (demo-set options 'overlay
                           (demo-decimal flag (demo-needs-value flag (cdr rest)))))]
          [(--picker)
           (let ((seconds (demo-decimal flag (demo-needs-value flag (cdr rest)))))
             (loop (cddr rest)
                   (demo-set (demo-set options 'picker-hold seconds)
                             'picker? #t)))]
          [(--no-picker)
           (loop (cdr rest) (demo-set options 'picker? #f))]
          [(--workspace)
           (loop (cddr rest)
                 (demo-set options 'workspace
                           (demo-whole flag (demo-needs-value flag (cdr rest)))))]
          [(--no-workspace)
           (loop (cdr rest) (demo-set options 'on-workspace? #f))]
          [(--no-terminal)
           (loop (cdr rest) (demo-set options 'terminal? #f))]
          [(--no-launcher)
           (loop (cdr rest) (demo-set options 'launcher? #f))]
          [(--no-launchpad)
           (loop (cdr rest) (demo-set options 'launchpad? #f))]
          [(--small)
           (loop (cdr rest) (demo-set options 'preset 'small))]
          [(--full)
           (loop (cdr rest) (demo-set options 'preset 'full))]
          [(--output)
           (let ((path (demo-needs-value flag (cdr rest))))
             (when (string-null? path)
               (demo-refuse "--output needs a path"))
             (loop (cddr rest) (demo-set options 'output path)))]
          [(--from)
           (let ((path (demo-needs-value flag (cdr rest))))
             (when (string-null? path)
               (demo-refuse "--from needs a recording"))
             (loop (cddr rest) (demo-set options 'from path)))]
          [(--keep)
           (loop (cdr rest) (demo-set options 'keep? #t))]
          [(--rehearse)
           (loop (cdr rest) (demo-set options 'rehearse? #t))]
          [(--dry-run)
           (loop (cdr rest) (demo-set options 'dry-run? #t))]
          [(-h --help)
           (demo-usage)
           (exit 0)]
          [else
            (demo-refuse "unknown option ~a (try --help)" flag)])))))

(define (demo-usage)
  "Print what the program takes, and return nothing."
  (format #t "heks-record-demo: record the heks-linux demo GIF from a running session~%~%")
  (format #t "Usage: heks-record-demo [options]~%~%")
  (format #t "  --palette NAME     add a palette to the tour (repeatable; default: ~a)~%"
          demo-default-palette)
  (format #t "  --width PX         GIF width (default the preset's: 640 for --small,~%")
  (format #t "                     1280 for --full; 0 keeps the recorded width)~%")
  (format #t "  --hold SECONDS     how long each palette is held (default ~a)~%"
          demo-default-hold)
  (format #t "  --scene SECONDS    how long a window scene is held (default ~a)~%"
          demo-default-scene-hold)
  (format #t "  --overlay SECONDS  how long a full-screen overlay is held (default ~a)~%"
          demo-default-overlay-hold)
  (format #t "  --picker SECONDS   include the swatch picker, held that long (default ~a)~%"
          demo-default-picker-hold)
  (format #t "  --workspace N      record on workspace N instead of the empty one it picks~%")
  (format #t "  --no-workspace     record on the workspace in use~%")
  (format #t "  --no-terminal      leave the typed terminal scene out~%")
  (format #t "  --no-launcher      leave hittir's launcher out~%")
  (format #t "  --no-launchpad     leave the dock's launchpad out~%")
  (format #t "  --no-picker        leave the swatch picker out~%")
  (format #t "  --small            encode with the capture program's small preset (default)~%")
  (format #t "  --full             encode with the high preset instead (1280 px, quality 90)~%")
  (format #t "  --output FILE      where the GIF lands (default ~a), with ~a.sha256 beside it~%"
          demo-default-output demo-default-output)
  (format #t "  --from FILE        skip the tour and encode an existing recording~%")
  (format #t "  --keep             keep the intermediate recording next to the GIF~%")
  (format #t "  --rehearse         run the tour on screen without recording anything~%")
  (format #t "  --dry-run          print the tour and its beats, and exit~%")
  (format #t "  -h, --help         this text~%~%")
  (format #t "The tour: an empty workspace, a terminal that types its own command, the~%")
  (format #t "palette arriving on that terminal and on the bar, the dock's launchpad,~%")
  (format #t "hittir's launcher.  The dock's auto-hide is turned off for the recording~%")
  (format #t "and back on afterwards, the session's palette and workspace are recorded~%")
  (format #t "first and put back at the end, so a run leaves the desktop as it found it.~%~%")
  (format #t "The launcher is a shell surface rather than a process of its own: it is~%")
  (format #t "opened last and left open, because closing it would take an injected~%")
  (format #t "Escape key and a recording that types into the session is the one thing~%")
  (format #t "this tour refuses to do.~%"))

;; ===========================================
;; The tour, as data
;; ===========================================

(define (demo-tour-palettes options)
  "Return the palettes the tour @var{options} describes walks through, in order."
  (or (demo-option options 'palettes) (list demo-default-palette)))

(define (demo-unknown-palettes options)
  "Return the palettes @var{options} names that the registry does not carry."
  (remove palette-known? (demo-tour-palettes options)))

(define (demo-check-options! options)
  "Refuse options the tour cannot be run with, before anything is touched."
  (let ((unknown (demo-unknown-palettes options)))
    (unless (null? unknown)
      (demo-refuse "unknown palette: ~a" (string-join unknown ", ")))))

(define-record-type <demo-beat>
  (demo-beat kind subject seconds)
  demo-beat?
  (kind demo-beat-kind)
  (subject demo-beat-subject)
  (seconds demo-beat-seconds))

(define (demo-beats options)
  "Return the tour @var{options} describes, as the list of beats it plays.

The tour is data and not a sequence of calls: @option{--dry-run} prints this list,
the run performs exactly these beats in this order, and a case asserts on it, so
the tour a recording took and the tour the manual describes cannot differ.

A @code{palette} beat is the switch and the hold that follows it; a @code{pause}
beat holds the desktop with nothing else moving; and the two overlay beats open
their surface last, because neither hittir's card nor the dock's launchpad is
closed by a keystroke this tour is willing to send.
"
  (append
   (list (demo-beat 'pause "start" (demo-option options 'hold)))
   (if (demo-flag options 'terminal?)
     (list (demo-beat 'terminal "fastfetch" (demo-option options 'scene)))
     '())
   (map (lambda (name)
          (demo-beat 'palette name (demo-option options 'hold)))
        (demo-tour-palettes options))
   (if (demo-flag options 'launchpad?)
     (list (demo-beat 'launchpad "dock launchpad" (demo-option options 'overlay)))
     '())
   (list (demo-beat 'pause "desktop" (demo-option options 'hold)))
   (if (demo-flag options 'picker?)
     (list (demo-beat 'picker "swatch picker" (demo-option options 'picker-hold)))
     '())
   (if (demo-flag options 'launcher?)
     (list (demo-beat 'launcher "hittir launcher" (demo-option options 'overlay)))
     '())))

(define (demo-beat-line beat)
  "Return @var{beat} as the one line @option{--dry-run} prints."
  (format #f "~a ~a (hold ~as)"
          (demo-beat-kind beat)
          (demo-beat-subject beat)
          (demo-beat-seconds beat)))

(define (demo-recipe-lines options original)
  "Return the lines that say what the tour @var{options} runs is, from @var{original}.

@var{original} is the palette the session is wearing, which the tour ends on
again.  The scenes and the encode are named, so a log of a recording says which
tour it was without the command line beside it.
"
  (list (format #f "tour: ~a~a -> ~a (restored)"
                original
                (apply string-append
                       (map (lambda (name) (format #f " -> ~a" name))
                            (demo-tour-palettes options)))
                original)
        (format #f "scenes: terminal=~a, launcher=~a, picker=~a, launchpad=~a"
                (if (demo-flag options 'terminal?) "yes" "no")
                (if (demo-flag options 'launcher?) "yes" "no")
                (if (demo-flag options 'picker?) "yes" "no")
                (if (demo-flag options 'launchpad?) "yes" "no"))
        (format #f "encode: ~a preset, ~a, hold ~as, scene ~as, overlay ~as"
                (demo-option options 'preset)
                (let ((width (demo-encode-width options)))
                  (if (> width 0)
                    (format #f "~a px" width)
                    "the recorded width"))
                (demo-option options 'hold)
                (demo-option options 'scene)
                (demo-option options 'overlay))
        (format #f "workspace: ~a"
                (if (demo-flag options 'on-workspace?)
                  "an empty one, given back at the end"
                  "the one in use"))))

;; ===========================================
;; The workspace and the windows
;; ===========================================

;; The default floats; a machine whose TMPDIR was relative would have the socket
;; move under it the moment a palette switch chdirs the process.
(define (demo-absolute path)
  "Return @var{path} as an absolute path, from the directory this is called in."
  (if (string-prefix? "/" path)
    path
    (format #f "~a/~a" (getcwd)
            (if (string-prefix? "./" path) (substring path 2) path))))

(define (demo-workspaces-from-json text)
  "Return niri's workspaces as a list, read from the JSON @var{text} holds.

niri answers @command{niri msg --json workspaces} with an array of objects.  The
two questions this tour asks of it - which workspace is in use, and which one has
nothing in it - are read from the objects rather than matched in the text: a
workspace named @samp{is_focused} is a name and not a state.
"
  (if (or (not text) (string-null? text))
    '()
    (catch #t
           (lambda ()
             (let ((parsed (json-string->scm text)))
               (if (vector? parsed) (vector->list parsed) '())))
           (lambda arguments '()))))

(define (demo-workspace-windows workspace)
  "Return the window @var{workspace} has active, or @code{#f} when it has none.

JSON's @code{null} arrives as the symbol @code{null}, and an answer that leaves
the key out is the same answer: a workspace with no window.
"
  (let ((window (assoc-ref workspace "active_window_id")))
    (and window (not (eq? 'null window)) window)))

(define (demo-focused-workspace workspaces)
  "Return the index of the workspace in use in @var{workspaces}, or @code{#f}."
  (let ((focused (find (lambda (workspace)
                         (eq? #t (assoc-ref workspace "is_focused")))
                       workspaces)))
    (and focused (assoc-ref focused "idx"))))

(define (demo-empty-workspace workspaces)
  "Return the first workspace in @var{workspaces} with no windows, or @code{#f}.

The one in use is left out: it is where the windows somebody is working in are,
and the point of a workspace of the recording's own is that it is not that one.
"
  (let ((empty (find (lambda (workspace)
                       (and (not (demo-workspace-windows workspace))
                         (not (eq? #t (assoc-ref workspace "is_focused")))))
                     workspaces)))
    (and empty (assoc-ref empty "idx"))))

(define (demo-last-workspace workspaces)
  "Return the highest workspace index in @var{workspaces}, or @code{#f}."
  (let ((indices (filter-map (lambda (workspace)
                               (assoc-ref workspace "idx"))
                             workspaces)))
    (and (pair? indices) (apply max indices))))

(define (demo-workspace-exists? workspaces index)
  "Return whether @var{workspaces} holds the workspace numbered @var{index}."
  (and (member index
               (filter-map (lambda (workspace) (assoc-ref workspace "idx"))
                           workspaces))
    #t))

(define (demo-niri-workspaces)
  "Return niri's workspaces, or the empty list when niri cannot be asked."
  (let ((answer (catch #t
                       (lambda ()
                         (command-capture
                          (list "niri" "msg" "--json" "workspaces")))
                       (lambda arguments (cons 1 "")))))
    (if (zero? (car answer))
      (demo-workspaces-from-json (cdr answer))
      '())))

(define (demo-window-count)
  "Return how many windows niri reports, or 0 when it cannot be asked.

Counted rather than matched by application: the session may already have a
terminal open on another workspace, and the window the terminal scene waits for
is the one this run started.
"
  (let ((answer (catch #t
                       (lambda ()
                         (command-capture (list "niri" "msg" "--json" "windows")))
                       (lambda arguments (cons 1 "")))))
    (if (zero? (car answer))
      (catch #t
             (lambda ()
               (let ((parsed (json-string->scm (cdr answer))))
                 (if (vector? parsed) (vector-length parsed) 0)))
             (lambda arguments 0))
      0)))

(define (demo-niri-do action . arguments)
  "Ask niri to do @var{action} with @var{arguments}, and answer whether it did."
  (and (command-on-path? "niri")
    (zero? (command-run (append (list "niri" "msg" "action" action) arguments)))))

(define (demo-wait-for-window before)
  "Wait for a window to appear past the @var{before} the scene counted, or give up.

Bounded, because a window that never opens is a scene to skip rather than a tour
that never ends.
"
  (let loop ((remaining demo-window-tries))
    (cond
      [(> (demo-window-count) before) #t]
      [(zero? remaining) #f]
      [else (demo-pause demo-poll-interval) (loop (- remaining 1))])))

;; ===========================================
;; The dock, over its own REPL
;; ===========================================

;; lambdock is a Guile program with a REPL on a socket of its own, and
;; @code{(lambdock core)} exports what the dock's buttons do: the launchpad, and
;; the auto-hide setting.  Driving those is the difference between a demo of a
;; dock that is off-screen and one that is there.
(define demo-dock-socket
  (make-parameter (format #f "~a/lambdock-repl.sock"
                          (let ((tmp (or (getenv "TMPDIR") "/tmp")))
                            (if (string-prefix? "/" tmp)
                              tmp
                              (format #f "~a/~a" (getcwd) tmp))))))

;; How long the dock's REPL is given to answer before a beat goes on without it.
(define demo-dock-timeout
  (make-parameter 4))

(define* (demo-dock-available? #:key (socket-path (demo-dock-socket)))
  "Return whether the dock's REPL socket is there to be talked to."
  (and (file-exists? socket-path)
    (eq? 'socket
         (catch #t
                (lambda () (stat:type (stat socket-path)))
                (lambda arguments #f)))))

(define (demo-dock-request procedure argument)
  "Return the Scheme the dock's REPL evaluates to call @var{procedure}.

@var{argument} is one value or @code{'none} for a call that takes none.  The form
is the one the dock's own REPL reads, so nothing about it passes through a shell;
the procedures this tour calls are constants here.
"
  (format #f
          "(let ((m (resolve-module (quote (lambdock core))))) ((module-ref m '~a)~a))"
          procedure
          (if (eq? argument 'none) "" (format #f " ~s" argument))))

(define (demo-dock-autohide-request)
  "Return the Scheme the dock's REPL evaluates to write its auto-hide setting.

Written rather than read back from a value line, because the answer a dock prints
for a value is its REPL's formatting and this only wants the @code{#t} or
@code{#f}.
"
  (string-append
   "(let ((m (resolve-module (quote (lambdock core))))) "
   "(write ((module-ref m 'get-dock-auto-hide?))) (newline))"))

(define (demo-dock-autohide-answer line)
  "Return @samp{#t} or @samp{#f} from what the dock's REPL printed, or #f."
  (let ((matches (and line (list-matches "#[tf]" line))))
    (and (pair? matches) (match:substring (last matches)))))

(define (demo-read-answer port timeout quiet)
  "Read what @var{port} prints within @var{timeout} seconds, and answer it.

A REPL prints its banner and a prompt when a client connects, then the answer,
then another prompt, and the connection stays open: so a read is over when
nothing has arrived for @var{quiet} seconds rather than at a newline or at the
end of the socket.  @var{timeout} bounds the whole exchange, because a dock that
answers nothing is a beat that is skipped and not a tour that hangs.
"
  (let loop ((waited 0.0) (idle 0.0) (text ""))
    (cond
      [(char-ready? port)
       (let ((character (read-char port)))
         (if (eof-object? character)
           (and (not (string-null? text)) text)
           (loop waited 0.0 (string-append text (string character)))))]
      [(and (not (string-null? text)) (>= idle quiet)) text]
      [(>= waited timeout) (and (not (string-null? text)) text)]
      [else (demo-pause 0.02)
        (loop (+ waited 0.02) (+ idle 0.02) text)])))

(define* (demo-dock-call form #:key (socket-path (demo-dock-socket))
                         (timeout (demo-dock-timeout)))
  "Send @var{form} to the dock's REPL and answer what it printed.

Answers @code{#f} when the socket cannot be opened or nothing came back: a session
with no dock is a recording without the launchpad, not a failed recording.
"
  (catch #t
         (lambda ()
           (let ((port (socket AF_UNIX SOCK_STREAM 0)))
             (dynamic-wind
               (lambda () #t)
               (lambda ()
                 (connect port (make-socket-address AF_UNIX socket-path))
                 (display form port)
                 (newline port)
                 (force-output port)
                 (demo-read-answer port timeout 0.2))
               (lambda () (close-port port)))))
         (lambda arguments #f)))

(define* (demo-dock-do procedure #:key (argument 'none)
                       (socket-path (demo-dock-socket)))
  "Send one call to the dock's REPL and ignore what it printed."
  (demo-dock-call (demo-dock-request procedure argument)
                  #:socket-path socket-path)
  #t)

(define* (demo-dock-autohide #:key (socket-path (demo-dock-socket)))
  "Return @samp{#t}, @samp{#f} or @code{#f}: the dock's auto-hide setting, when it answers."
  (demo-dock-autohide-answer
   (demo-dock-call (demo-dock-autohide-request) #:socket-path socket-path)))

(define (demo-launchpad-shown?)
  "Return whether niri reports the dock's launchpad layer on screen."
  (let ((layers (catch #t
                       (lambda () (command-output (list "niri" "msg" "layers")))
                       (lambda arguments #f))))
    (and layers (string-contains layers "lambdock-launchpad") #t)))

(define (demo-wait-for-launchpad expected?)
  "Wait for the launchpad to be @var{expected?}, or give up after a few seconds."
  (let loop ((remaining demo-launchpad-tries))
    (cond
      [(eq? (demo-launchpad-shown?) expected?) #t]
      [(zero? remaining) #f]
      [else (demo-pause demo-poll-interval) (loop (- remaining 1))])))

;; ===========================================
;; The terminal
;; ===========================================

(define (demo-tilde-path path)
  "Return @var{path} the way a shell prompt shows it: with @samp{~} for home."
  (let ((home (getenv "HOME")))
    (cond
      [(or (not home) (string-null? home)) path]
      [(string=? path home) "~"]
      [(string-prefix? (string-append home "/") path)
       (string-append "~" (substring path (string-length home)))]
      [else path])))

(define (demo-shell-prompt cwd)
  "Return the prompt a shell would have shown in @var{cwd}."
  (format #f "~a@~a ~a $ "
          (passwd:name (getpwuid (geteuid)))
          (car (string-split (gethostname) #\.))
          (demo-tilde-path cwd)))

(define (demo-terminal-script command prompt)
  "Return the Scheme the terminal runs: it types @var{command} and then runs it.

No input-injection tool is installed and none is wanted, so the window prints the
command a character at a time under the prompt a shell would have shown, and then
runs that command in the same terminal.  The command is the one the desktop runs,
so what follows it on screen is real output.
"
  (format #f "(begin
  (display \"\\033[H\\033[2J\")
  (display ~s)
  (force-output)
  (let loop ((chars (string->list ~s)))
    (unless (null? chars)
      (display (car chars))
      (force-output)
      (usleep 35000)
      (loop (cdr chars))))
  (newline)
  (force-output)
  (system* ~s)
  (newline)
  (force-output)
  (let forever () (usleep 1000000) (forever)))
"
          prompt command command))

;; ===========================================
;; The session a run puts back
;; ===========================================

;; The five things a recording turns and has to turn back, in the order the
;; unwind handles them: the terminal, the launchpad, the recorder, the dock's
;; auto-hide, the palette and the workspace - and the scratch directory they were
;; recorded into.  A record rather than a handful of globals, because a case can
;; hand an unwind a session of its own and nothing on the desk has to be running.
(define-record-type <demo-session>
  (%make-demo-session state options original-palette cwd
                      recorder-pid terminal-pid original-workspace
                      workspace-switched palette-switched autohide-flipped
                      launchpad-up dock-repl sigint sigterm)
  demo-session?
  (state demo-session-state)
  (options demo-session-options)
  (original-palette demo-session-original-palette)
  (cwd demo-session-cwd)
  (recorder-pid demo-session-recorder-pid set-demo-session-recorder-pid!)
  (terminal-pid demo-session-terminal-pid set-demo-session-terminal-pid!)
  (original-workspace demo-session-original-workspace
                      set-demo-session-original-workspace!)
  (workspace-switched demo-session-workspace-switched
                      set-demo-session-workspace-switched!)
  (palette-switched demo-session-palette-switched
                    set-demo-session-palette-switched!)
  (autohide-flipped demo-session-autohide-flipped
                    set-demo-session-autohide-flipped!)
  (launchpad-up demo-session-launchpad-up set-demo-session-launchpad-up!)
  (dock-repl demo-session-dock-repl set-demo-session-dock-repl!)
  (sigint demo-session-sigint set-demo-session-sigint!)
  (sigterm demo-session-sigterm set-demo-session-sigterm!))

(define (demo-session state options original-palette)
  "Return a session for @var{state} and @var{options} that has done nothing yet.

@var{original-palette} is the palette the session was wearing; every flag the
unwind reads starts @code{#f}, so a run that died before its first beat unwinds
nothing.
"
  (%make-demo-session state options original-palette (getcwd)
                      #f #f #f #f #f #f #f #f #f #f))

(define (demo-restore-palette! session)
  "Switch the desktop back to the palette the session was wearing, and say so."
  (when (demo-session-palette-switched session)
    (set-demo-session-palette-switched! session #f)
    (let ((original (demo-session-original-palette session)))
      (demo-log "restoring palette: ~a" original)
      (unless (zero? (catch #t
                            (lambda () (theme-menu-apply original))
                            (lambda arguments 1)))
        (demo-log "warning: could not restore ~a" original)))))

(define (demo-unwind! session)
  "Put the desktop back the way the recording found it, and remove the scratch directory.

Every step is independent: one that fails does not stop the next one, and the
whole is safe to call twice - on the way out of a run that worked and on the way
out of one that did not.
"
  (let ((terminal (demo-session-terminal-pid session)))
    (when terminal
      (set-demo-session-terminal-pid! session #f)
      (catch #t (lambda () (kill terminal SIGTERM)) (lambda arguments #f))))
  (when (demo-session-launchpad-up session)
    (set-demo-session-launchpad-up! session #f)
    (catch #t (lambda () (demo-dock-do 'hide-launchpad!))
           (lambda arguments #f)))
  (catch #t (lambda () (demo-stop-recorder! session)) (lambda arguments #f))
  (when (demo-session-autohide-flipped session)
    (set-demo-session-autohide-flipped! session #f)
    (catch #t (lambda () (demo-dock-do 'set-dock-auto-hide! #:argument #t))
           (lambda arguments #f)))
  (catch #t (lambda () (demo-restore-palette! session)) (lambda arguments #f))
  (when (demo-session-workspace-switched session)
    (set-demo-session-workspace-switched! session #f)
    (let ((original (demo-session-original-workspace session)))
      (when original
        (demo-log "workspace: back to ~a" original)
        (catch #t (lambda () (demo-niri-do "focus-workspace" original))
               (lambda arguments #f)))))
  (demo-remove-tree! (demo-session-state session)))

(define (demo-watch-signals! session)
  "Turn SIGINT and SIGTERM into an unwind, so the desktop goes back on both.

SIGINT is what a person presses and SIGTERM is what a time-out sends; a signal
that ended the process outright would leave the palette, the dock and the
workspace where the tour left them.
"
  (let ((handler (lambda (signum) (throw 'demo-interrupted signum))))
    (set-demo-session-sigint! session (sigaction SIGINT handler))
    (set-demo-session-sigterm! session (sigaction SIGTERM handler))))

(define (demo-restore-signal signum previous)
  "Put back the disposition @var{previous} of @var{signum}, as @code{sigaction} reported it.

@code{sigaction} answers the handler it replaced as a pair of the handler and its
flags, and does not accept that pair back: @code{0} is the default disposition,
@code{1} is ignore, and a handler this process installed is the procedure itself.
"
  (let ((handler (and (pair? previous) (car previous))))
    (sigaction signum
               (cond
                 [(procedure? handler) handler]
                 [(eqv? handler 1) SIG_IGN]
                 [else SIG_DFL]))))

(define (demo-unwatch-signals! session)
  "Put back the handlers @code{demo-watch-signals!} took over."
  (demo-restore-signal SIGINT (demo-session-sigint session))
  (demo-restore-signal SIGTERM (demo-session-sigterm session)))

;; ===========================================
;; The recorder
;; ===========================================

(define (demo-recorder)
  "Return the recorder this machine has, or @code{#f}.

@command{wl-screenrec} is preferred: its GPU path costs a couple of percent of a
core where @command{wf-recorder} costs five hundred.  Neither is a store's
package, and a recording is not a reason to install one behind a person's back.
"
  (cond
    [(command-on-path? "wl-screenrec") 'wl-screenrec]
    [(command-on-path? "wf-recorder") 'wf-recorder]
    [else #f]))

(define (demo-recorder-argv recorder clip)
  "Return @var{recorder} as an argument vector, recording @var{clip} with no cursor.

The flags are @code{capture-recorder-argv}'s, so the demo and the capture
keybinding start the same recorder the same way; @option{--no-cursor} is added
where the recorder has it, because a demo shows the desktop and not a pointer
nobody moved.
"
  (append (capture-recorder-argv #:recorder recorder #:file clip
                                 #:fps demo-record-fps)
          (if (eq? recorder 'wl-screenrec) '("--no-cursor") '())))

(define (demo-log-tail path)
  "Return the last few lines of @var{path}, for a sentence about why a program failed."
  (if (file-exists? path)
    (let* ((text (catch #t
                        (lambda () (call-with-input-file path get-string-all))
                        (lambda arguments "")))
           (lines (filter (lambda (line) (not (string-null? line)))
                          (string-split text #\newline))))
      (if (null? lines)
        "the log is empty"
        (string-join (take-right lines (min 3 (length lines))) " / ")))
    "no log"))

(define (demo-wait-for-exit pid tenths)
  "Wait up to @var{tenths} of a second for @var{pid} to end, and answer whether it did."
  (let loop ((remaining tenths))
    (let ((state (catch #t
                        (lambda () (waitpid pid WNOHANG))
                        (lambda arguments (list pid 0)))))
      (cond
        [(not (zero? (car state))) #t]
        [(zero? remaining) #f]
        [else (demo-pause demo-poll-interval) (loop (- remaining 1))]))))

(define (demo-stop-recorder! session)
  "End the recording with SIGINT, so the trailer is written, and reap it.

SIGTERM leaves a header that passes a size test and plays nothing, so SIGINT is
how the recorder is asked to finish the file.  The wait is bounded, and a
recorder SIGINT did not stop is terminated rather than left running.
"
  (let ((pid (demo-session-recorder-pid session)))
    (when pid
      (set-demo-session-recorder-pid! session #f)
      (catch #t (lambda () (kill pid SIGINT)) (lambda arguments #f))
      (unless (demo-wait-for-exit pid 150)
        (catch #t (lambda () (kill pid SIGTERM)) (lambda arguments #f))
        (demo-wait-for-exit pid 20)))))

;; ===========================================
;; The encode
;; ===========================================

(define (demo-file-size path)
  "Return the size of @var{path} in bytes, or 0 when it cannot be read."
  (catch #t (lambda () (stat:size (stat path))) (lambda arguments 0)))

(define (demo-human-size path)
  "Return the size of @var{path} as a person reads it: B, KiB or MiB."
  (let ((bytes (demo-file-size path)))
    (cond
      [(< bytes 1024) (format #f "~a B" bytes)]
      [(< bytes (* 1024 1024)) (format #f "~,1f KiB" (/ bytes 1024.0))]
      [else (format #f "~,1f MiB" (/ bytes 1048576.0))])))

(define (demo-output-path options)
  "Return the absolute path of the GIF @var{options} names.

Absolute from the moment the run starts, because a palette switch renders inside
the checkout and the session is left somewhere else afterwards: a relative
@option{--output} resolved at the end would land wherever the render left this
process.
"
  (demo-absolute (demo-option options 'output)))

(define (demo-encode-preset options)
  "Return @code{'low} or @code{'high}: the capture preset @var{options} encodes with."
  (assoc-ref (cdr (assq (demo-option options 'preset) demo-presets)) 'preset))

(define (demo-encode-width options)
  "Return the width @var{options} encodes at, or 0 for the recorded width.

@option{--width} overrides the preset's own width when it is given; without it
each preset keeps the width @code{demo-presets} names, which is what makes the
small encode a file a page loads inline and the full one a file a person opens.
"
  (let ((asked (demo-option options 'width)))
    (or asked
      (assoc-ref (cdr (assq (demo-option options 'preset) demo-presets))
                 'width))))

(define (demo-encode-settings options)
  "Return the settings the encode @var{options} describes runs with.

It is the capture program's own preset - the filter, the frame rate, the quality,
the colours and the lossy knob - with the width this demo asked for, which is why
the answer here is the answer a keypress gets and not a second copy of it.
"
  (let ((width (demo-encode-width options)))
    (parameterize ((capture-gif-width width)
                   (capture-gif-low-width width))
      (capture-gif-preset (demo-encode-preset options)))))

(define (demo-raw-path target)
  "Return the path the recording is kept at beside the GIF @var{target}."
  (if (string-suffix? ".gif" target)
    (string-append (string-drop-right target (string-length ".gif")) "-raw.mp4")
    (string-append target "-raw.mp4")))

(define (demo-move-file source target)
  "Move @var{source} to @var{target}, copying when they are on different filesystems."
  (ensure-directory-tree! (dirname target))
  (catch 'system-error
         (lambda () (rename-file source target))
         (lambda (key . arguments)
           (copy-file source target)
           (delete-file source))))

(define (demo-optimise-gif! gif state)
  "Merge the frames of @var{gif} once more with gifsicle, losslessly, when it is there.

@option{-O3 --careful} rewrites the table and merges frames without touching a
pixel, so the high preset stays the high preset and the small one loses nothing
the lossy pass before it had kept.
"
  (when (command-on-path? "gifsicle")
    (let ((optimised (format #f "~a/optimised.gif" state)))
      (when (zero? (command-run (list "gifsicle" "-O3" "--careful"
                                      gif "-o" optimised)))
        (when (> (demo-file-size optimised) 0)
          (rename-file optimised gif))))))

(define (demo-write-digest! path)
  "Write the SHA-256 of @var{path} beside it, in the shape @command{sha256sum -c} reads.

The digest names the file's own name and sits beside it, so what was handed over
is what can be checked - the rule the two media's artefacts already follow.
"
  (let ((sum (command-output (list "sha256sum" "--" path))))
    (if sum
      (let ((digest (car (string-split sum #\space))))
        (call-with-output-file (format #f "~a.sha256" path)
                               (lambda (port)
                                 (format port "~a  ~a~%" digest (basename path))))
        (demo-log "SHA-256: ~a" digest))
      (demo-log "warning: could not hash ~a" path))))

(define (demo-state-directory)
  "Return a fresh scratch directory for one recording."
  (let* ((tmp (demo-absolute (or (getenv "TMPDIR") "/tmp")))
         (answer (command-output (list "mktemp" "-d"
                                       (format #f "~a/heks-demo.XXXXXX" tmp)))))
    (unless answer
      (demo-refuse "cannot create a work directory under ~a" tmp))
    answer))

(define (demo-remove-tree! directory)
  "Remove @var{directory} and everything in it, and say nothing when it is gone."
  (when (file-exists? directory)
    (catch #t
           (lambda ()
             (for-each (lambda (name)
                         (unless (member name '("." ".."))
                           (let ((path (format #f "~a/~a" directory name)))
                             (if (eq? 'directory
                                      (catch #t
                                             (lambda () (stat:type (lstat path)))
                                             (lambda arguments #f)))
                               (demo-remove-tree! path)
                               (delete-file path)))))
                       (scandir directory))
             (rmdir directory))
           (lambda arguments #f))))

(define* (demo-encode source options #:key state-dir clip)
  "Encode the recording @var{source} into the GIF @var{options} names.

@var{state-dir} is the scratch directory the encoder's palette and the
optimiser's temporary file live in; one is made for the call and removed
afterwards when it is not given.  @var{clip} is the recording kept beside the
GIF when @option{--keep} asked for it.  Answers the absolute path of the GIF,
and leaves a @file{.sha256} beside it.
"
  (let* ((target (demo-output-path options))
         (own-state (not state-dir))
         (state (or state-dir (demo-state-directory)))
         (gif (format #f "~a/demo.gif" state)))
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        (unless (file-exists? source)
          (demo-refuse "~a does not exist" source))
        (unless (> (demo-file-size source) 0)
          (demo-refuse "the recording is empty: ~a" source))
        (let ((duration (capture-duration source)))
          (unless (and duration (capture-duration-playable? duration))
            (demo-refuse "the recording has no video in it: ~a" source))
          (demo-log "recording: ~as" duration))
        (demo-log "encoding: ~a preset, ~a"
                  (demo-option options 'preset)
                  (let ((width (demo-encode-width options)))
                    (if (> width 0)
                      (format #f "~a px" width)
                      "the recorded width")))
        (ensure-directory-tree! state)
        (parameterize ((capture-state-dir state)
                       (capture-gif-width (demo-encode-width options))
                       (capture-gif-low-width (demo-encode-width options)))
          (capture-encode-gif source gif (demo-encode-preset options)))
        (demo-optimise-gif! gif state)
        (demo-move-file gif target)
        (when (and (demo-flag options 'keep?) clip (file-exists? clip))
          (unless (zero? (command-run (list "cp" "-f" clip
                                            (demo-raw-path target))))
            (demo-log "warning: could not keep ~a" clip)))
        (demo-write-digest! target)
        (demo-log "GIF: ~a (~a)" target (demo-human-size target))
        target)
      (lambda () (when own-state (demo-remove-tree! state))))))

;; ===========================================
;; The beats
;; ===========================================

(define (demo-dock-show-setup! session)
  "Turn the dock's auto-hide off for the recording, when the dock answers.

A dock that hides itself is off-screen for the whole recording.  The setting is
the dock's and not a file's: nothing is written, so an interrupted run leaves no
half-rewritten configuration behind.
"
  (if (demo-dock-available?)
    (begin
      (set-demo-session-dock-repl! session #t)
      (when (string=? (or (demo-dock-autohide) "") "#t")
        (demo-dock-do 'set-dock-auto-hide! #:argument #f)
        (set-demo-session-autohide-flipped! session #t)
        (demo-log "dock: auto-hide off for the recording")))
    (begin
      (set-demo-session-dock-repl! session #f)
      (demo-log "dock: no REPL on ~a, so the launchpad and auto-hide are left alone"
                (demo-dock-socket)))))

(define (demo-dock-keep-shown! session)
  "Turn the dock's auto-hide off again when a beat turned it back on.

A palette switch re-renders the dock's own settings and the running dock reads
them back, so the auto-hide the recording turned off is on again after every
switch - which would take the dock off-screen for the rest of the tour.  Saying
when it came back is also the evidence that this is what happened.
"
  (when (and (demo-session-autohide-flipped session)
          (string=? (or (demo-dock-autohide) "") "#t"))
    (demo-log "dock: auto-hide had come back, turned off again")
    (demo-dock-do 'set-dock-auto-hide! #:argument #f)))

(define (demo-workspace-target workspaces asked)
  "Return the workspace @var{workspaces} offers a recording, or refuse @var{asked}.

@var{asked} is @option{--workspace} or @code{#f}.  An empty workspace is taken when
the session has one and the last one otherwise, and an index the session does not
have is refused rather than opened: a recording that opened a workspace of its own
would leave it behind.
"
  (if asked
    (if (demo-workspace-exists? workspaces asked)
      asked
      (demo-refuse
       "workspace ~a does not exist: open it once, or leave --workspace out" asked))
    (or (demo-empty-workspace workspaces)
      (let ((last (demo-last-workspace workspaces)))
        (when last
          (demo-log "workspace: none is empty, using the last one (~a)" last))
        last))))

(define (demo-enter-workspace! session)
  "Move the session to the workspace the recording is taken on, when it can.

The tour opens a terminal and the launcher, and doing that on top of the windows
somebody is working in is not a demo, it is an interruption.  It runs on a
workspace of its own - an empty one when the session has one, the last one
otherwise - and the way back is the session's own unwind.
"
  (if (demo-flag (demo-session-options session) 'on-workspace?)
    (let ((workspaces (demo-niri-workspaces))
          (options (demo-session-options session)))
      (cond
        [(not (command-on-path? "niri"))
         (demo-log "workspace: no niri to ask, recording where the session is")]
        [(null? workspaces)
         (demo-log "workspace: could not read the focused workspace")]
        [else
          (let ((original (demo-focused-workspace workspaces)))
            (if original
              (let ((target (demo-workspace-target
                             workspaces (demo-option options 'workspace))))
                (cond
                  [(not target) #t]
                  [(= target original)
                   (demo-log "workspace: ~a is the one in use, recording there" target)]
                  [(not (demo-niri-do "focus-workspace" (number->string target)))
                   (demo-log
                    "workspace: could not switch to ~a, recording where the session is"
                    target)]
                  [else
                    (set-demo-session-original-workspace! session
                                                          (number->string original))
                    (set-demo-session-workspace-switched! session #t)
                    (demo-pause 0.6)
                    (demo-log "workspace: recording on ~a (the session was on ~a)"
                              target original)]))
              (demo-log "workspace: could not read the focused workspace")))]))
    (demo-log "workspace: recording on the workspace in use")))

(define (demo-palette-beat! session name seconds)
  "Switch the desktop to the palette @var{name}, and hold it for @var{seconds}."
  (demo-log "switching: ~a" name)
  (set-demo-session-palette-switched! session #t)
  (unless (zero? (theme-menu-apply name))
    (demo-refuse "the switch to ~a failed: see ~a" name (theme-log-file)))
  (demo-dock-keep-shown! session)
  (demo-pause seconds))

(define (demo-terminal-scene! session seconds)
  "Open a terminal that types @command{fastfetch} and runs it, and hold it.

The window is waited for by counting niri's windows rather than by matching an
application id: the session may already have a terminal open on another
workspace, and the window this waits for is the one this run started.
"
  (if (or (not (command-on-path? "kitty"))
        (not (command-on-path? "fastfetch")))
    (demo-log "terminal: kitty or fastfetch is not installed, skipping")
    (let* ((state (demo-session-state session))
           (before (demo-window-count))
           (script (demo-terminal-script "fastfetch"
                                         (demo-shell-prompt
                                          (demo-session-cwd session)))))
      (demo-log "terminal: open, typing fastfetch")
      (let ((pid (capture-spawn
                  (list "kitty" "--single-instance=no" "--"
                        "guile" "--no-auto-compile" "-c" script)
                  (format #f "~a/terminal.log" state))))
        (set-demo-session-terminal-pid! session pid)
        (unless (demo-wait-for-window before)
          (demo-log "terminal: no window appeared, recording without it"))
        (demo-pause demo-window-settle)
        (demo-pause seconds)))))

(define (demo-launchpad-scene! session seconds)
  "Show the dock's launchpad, hold it for @var{seconds}, and put it away again."
  (if (demo-session-dock-repl session)
    (begin
      (demo-log "launchpad: open")
      (demo-dock-do 'show-launchpad!)
      (set-demo-session-launchpad-up! session #t)
      (demo-wait-for-launchpad #t)
      (demo-pause seconds)
      (demo-dock-do 'hide-launchpad!)
      (set-demo-session-launchpad-up! session #f)
      (demo-wait-for-launchpad #f)
      (demo-pause demo-launchpad-settle))
    (demo-log "launchpad: the dock's REPL is not there, skipping")))

(define (demo-picker-scene! session seconds)
  "Open the palette picker's swatch menu, and hold it for @var{seconds}."
  (if (command-on-path? "hittir")
    (begin
      (demo-log "picker: open")
      (if (zero? (command-run (palette-picker-argv)))
        (demo-pause seconds)
        (demo-log "picker: hittir did not open the palette picker, skipping")))
    (demo-log "picker: hittir is not installed, skipping")))

(define (demo-launcher-scene! session seconds)
  "Open hittir's launcher, and hold it for @var{seconds}.

The launcher is a layer surface rather than a process of its own, so it is opened
last and left open: closing it would take an injected Escape key, and a recording
that types into the session is the one thing this tour refuses to do.
"
  (if (command-on-path? "hittir")
    (begin
      (demo-log "launcher: open")
      (if (zero? (command-run (list "hittir" "--launcher")))
        (demo-pause seconds)
        (demo-log "launcher: hittir did not open, skipping")))
    (demo-log "launcher: hittir is not installed, skipping")))

(define (demo-perform-beat! session beat)
  "Play one beat of the tour."
  (let ((seconds (demo-beat-seconds beat)))
    (case (demo-beat-kind beat)
      [(pause) (demo-pause seconds)]
      [(terminal) (demo-terminal-scene! session seconds)]
      [(palette) (demo-palette-beat! session (demo-beat-subject beat) seconds)]
      [(launchpad) (demo-launchpad-scene! session seconds)]
      [(picker) (demo-picker-scene! session seconds)]
      [(launcher) (demo-launcher-scene! session seconds)]
      [else (demo-refuse "unknown beat: ~a" (demo-beat-kind beat))])))

(define (demo-start-recorder! session)
  "Start recording into the session's clip, and refuse a recorder that died at once."
  (let* ((state (demo-session-state session))
         (clip (format #f "~a/clip.mp4" state))
         (log (format #f "~a/recorder.log" state))
         (recorder (demo-recorder)))
    (unless recorder
      (demo-refuse "no recorder: install wl-screenrec or wf-recorder"))
    (when (file-exists? clip) (delete-file clip))
    (let ((pid (capture-spawn (demo-recorder-argv recorder clip) log)))
      (set-demo-session-recorder-pid! session pid)
      (unless (capture-settle-recorder pid #:tries 20 #:pause 0.05)
        (set-demo-session-recorder-pid! session #f)
        (demo-refuse "the recorder exited at once: ~a" (demo-log-tail log))))))

(define (demo-preflight!)
  "Refuse a machine the tour cannot record on, before it touches the screen.

The recorder and the two programs the encode needs are asked for here rather than
after the tour: a tour that ends in \"ffmpeg is not installed\" has spent the
whole recording learning something the first second could have said.
"
  (unless (demo-recorder)
    (demo-refuse "no recorder: install wl-screenrec or wf-recorder"))
  (for-each (lambda (program)
              (unless (command-on-path? program)
                (demo-refuse "~a is not installed" program)))
            '("ffmpeg" "ffprobe")))

(define (demo-log-plan options original)
  "Say what the tour is, and print every beat @var{options} plays."
  (for-each (lambda (line) (demo-say line))
            (demo-recipe-lines options original))
  (for-each (lambda (beat) (demo-log "  ~a" (demo-beat-line beat)))
            (demo-beats options)))

(define (demo-record options)
  "Record the tour @var{options} describes, and answer the GIF's path.

A rehearsal plays the same beats and answers @code{#f}: the recorder is what
@code{recording?} asks for, and the encode is what happens after it.
"
  (let* ((original (symbol->string (heks-linux-palette)))
         (state (demo-state-directory))
         (clip (format #f "~a/clip.mp4" state))
         (session (demo-session state options original)))
    (dynamic-wind
      (lambda () (demo-watch-signals! session))
      (lambda ()
        (demo-dock-show-setup! session)
        (demo-enter-workspace! session)
        (let ((recording? (not (demo-flag options 'rehearse?))))
          (when recording? (demo-start-recorder! session))
          (for-each (lambda (beat) (demo-perform-beat! session beat))
                    (demo-beats options))
          (when recording? (demo-stop-recorder! session))
          (demo-restore-palette! session)
          (if recording?
            (demo-encode clip options #:state-dir state #:clip clip)
            (begin
              (demo-say "rehearsal: nothing recorded")
              #f))))
      (lambda ()
        (catch #t (lambda () (demo-unwatch-signals! session))
               (lambda arguments #f))
        (demo-unwind! session)))))

;; ===========================================
;; What a person types
;; ===========================================

(define (demo-drive arguments)
  "Do what @var{arguments} asks, and answer the exit status.

@var{arguments} is @code{(cdr (command-line))}.  @option{--from} skips the tour
and encodes a clip that already exists; everything else checks the options first,
prints the plan, and then either stops at @option{--dry-run} or plays the tour.
"
  (let ((options (demo-arguments arguments)))
    (cond
      [(demo-option options 'from)
       (let ((target (demo-encode (demo-option options 'from) options)))
         (display target)
         (newline)
         (force-output)
         0)]
      [else
        (demo-check-options! options)
        (unless (or (demo-flag options 'dry-run?)
                  (demo-flag options 'rehearse?))
          (demo-preflight!))
        (let ((original (symbol->string (heks-linux-palette))))
          (demo-log-plan options original)
          (if (demo-flag options 'dry-run?)
            (begin
              (demo-say "dry run: nothing recorded")
              0)
            (let ((target (demo-record options)))
              (when target
                (display target)
                (newline)
                (force-output))
              0)))])))

(define (main args)
  "Entry point for @command{heks-record-demo}; @var{args} is @code{(command-line)}.

A refusal is one line and a non-zero status, and a signal that arrived mid-tour
is the same: the unwind has already put the desktop back by the time the sentence
is printed.
"
  (let ((status (catch 'demo-refusal
                       (lambda ()
                         (catch 'demo-interrupted
                                (lambda () (demo-drive (cdr args)))
                                (lambda (key signum)
                                  (demo-say (format #f "interrupted by signal ~a" signum))
                                  1)))
                       (lambda (key message)
                         (demo-say message)
                         1))))
    (exit status)))

;;; record-demo.scm ends here
