;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The two hooks the music player runs: the one that announces the song, and the
;; one that runs when the song changes.
;;
;; rmpc runs a program at every track boundary and hands it @env{ARTIST} and
;; @env{TITLE} in the environment, so a hook is a program like any other - and
;; these two were rendered shell, one of them running another program of the
;; tree's by a path written into the text.
;;
;; What a machine adds is one setting: the radio stream.  A machine with a stream
;; keeps an @command{mpv} playing it across the boundaries - the stream is
;; continuous, so an MPV that is already running carries the next song by itself,
;; and restarting it would only cost a reconnect, a fresh buffer and the silence
;; while both happen.  A machine with none gets the announcement and nothing
;; else: @command{mpv} handed an empty URL fails into a log at every track
;; boundary, which is a log nobody reads filled by a program that was never meant
;; to run.  The stream travels in the launcher, because it is the renderer's
;; setting and the hook that runs cannot read it.

;;; Code:

(define-module (heks-linux rmpc-hooks)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (rmpc-hook-tmp-dir
            rmpc-notify-artwork
            rmpc-notify-argv
            rmpc-notify-main
            rmpc-poller-argv
            rmpc-player-argv
            rmpc-song-change-main))

;; Where the hooks keep what they make of the album art.  The directory is the
;; program's own, and it is created on the way past: `/tmp' is cleaned by the
;; machine, so nothing here may assume it is still there.
(define rmpc-hook-tmp-dir
  (make-parameter "/tmp/rmpc"))

;; ===========================================
;; The announcement
;; ===========================================

(define* (rmpc-notify-artwork #:key (dir (rmpc-hook-tmp-dir)))
  "Return the path the album art is saved to before it is announced.

It is inside @var{dir}, the hooks' temporary directory, and it is where
@command{rmpc} writes the art for the track that is playing."
  (format #f "~a/notification_cover" dir))

(define* (rmpc-notify-argv artist title #:key (image (rmpc-notify-artwork)))
  "Return the command that announces @var{artist} and @var{title}.

@command{fyi} is the notifier this desktop uses; @var{image} is the art
@command{rmpc} saved, or the machine's own picture when a track has none.

@example
(rmpc-notify-argv \"Band\" \"Song\")
@result{} (\"fyi\" \"-i\" \"/tmp/rmpc/notification_cover\" \"Now Playing\"
             \"Band - Song\")
@end example"
  (list "fyi" "-i" image "Now Playing"
        (format #f "~a - ~a" artist title)))

(define* (rmpc-notify-main args #:key (port (current-output-port))
                           (dir (rmpc-hook-tmp-dir)))
  "Save the album art of the track rmpc announced, post it, and exit 0.

@var{args} is @code{(command-line)} and is not read: rmpc hands the artist and the
title in @env{ARTIST} and @env{TITLE}, which is the shape a hook that is run at
every track boundary takes.  @var{dir} is the hooks' temporary directory, carried
by the launcher so a case can name one of its own.

A track with no art - a radio stream, a file with no cover - is announced with the
machine's own picture when it has one: @file{default_album_art.jpg} beside the
saved art is where such a machine puts it, and a machine with neither is announced
with the path @command{rmpc} would have written."
  (let* ((art (rmpc-notify-artwork #:dir dir))
         (fallback (format #f "~a/default_album_art.jpg" dir)))
    (catch 'system-error
           (lambda () (mkdir dir #o755))
           (lambda arguments #f))
    (let ((image (if (zero? (command-run (list "rmpc" "albumart"
                                               "--output" art)))
                   art
                   (if (file-exists? fallback) fallback art))))
      (when (and port (not (string=? image art)))
        (format port "rmpc-hooks: this track has no art of its own~%"))
      (command-run (rmpc-notify-argv (or (getenv "ARTIST") "")
                                     (or (getenv "TITLE") "")
                                     #:image image))))
  (exit 0))

;; ===========================================
;; At the track boundary
;; ===========================================

(define (rmpc-poller-argv)
  "Return the command that asks whether the radio's player is already running.

@command{pgrep} answers with a status, not with output, so the caller reads
whether it succeeded rather than what it printed.  The pattern names the format
the stream is in, so a video that happens to be playing is not mistaken for it."
  (list "pgrep" "-f" "--" "mpv .*radio[.]opus"))

(define* (rmpc-player-argv stream #:key (dir (rmpc-hook-tmp-dir)))
  "Return the command that starts the radio @var{stream} in the background.

It is @code{command-spawn-argv}'s shape: a session of its own, and the output kept
in a log inside @var{dir}, because a stream that will not play says why there.

@example
(rmpc-player-argv \"https://example/radio.opus\")
@end example"
  (command-spawn-argv (list "mpv" "-v" "--no-video" stream)
                      #:log (format #f "~a/heks-mpv.log" dir)))

(define* (rmpc-song-change-main args #:key notify (stream "") (dir (rmpc-hook-tmp-dir)))
  "Announce the new track, keep the radio playing, and exit 0.

@var{args} is @code{(command-line)} and is not read.  @var{notify} is the
announcement program beside this one - rmpc runs the two hooks separately, and
this one calls the other so a machine gets the announcement whether it runs one
hook or both.  @var{stream} is the radio the machine configured, if any, and
@var{dir} is where the player's log goes.

The stream is continuous, so an MPV that is already running carries the next song
by itself: the question is whether it is running, not what it is playing."
  (when notify
    ;; A machine whose announcement fails is a machine with one notification
    ;; fewer, not one whose music stops.
    (command-capture (list "bash" notify)))
  (unless (string-null? (or stream ""))
    (unless (zero? (car (command-capture (rmpc-poller-argv))))
      (command-run (rmpc-player-argv stream #:dir dir))))
  (exit 0))

;;; rmpc-hooks.scm ends here
