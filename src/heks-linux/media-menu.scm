;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-media-menu}: the transport controls behind the bar's music glyph.
;;
;; A Rofi dmenu rather than a GTK menu, so it wears the same glass as the
;; launcher, shows the track and the player's state above the list, and can be
;; driven from the keyboard.  Every row is @command{playerctl}'s - the player the
;; bar's glyph watches - except the last, which opens the player's own interface.
;;
;; It was a rendered Bash script: a `playerctl metadata' call, a `playerctl
;; status' call, a `sed' that took the markup characters out of the headline, a
;; `printf' of five rows into Rofi, and a `case' that ran the chosen one.  A row
;; is @code{(@var{label} @var{argv})} here and the headline is a function, so a
;; case asserts what the player was asked instead of grepping for the verb.
;;
;; The headline strips @code{<}, @code{>} and @code{&}: the track is somebody
;; else's text, and whether a theme's Pango markup draws it is a property of the
;; theme, so a title carrying an angle bracket is a title and not an instruction.

;;; Code:

(define-module (heks-linux media-menu)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (media-menu-rows
            media-menu-lines
            media-menu-headline
            media-menu-rofi-argv
            media-menu-main))

;; ===========================================
;; The rows
;; ===========================================

(define (media-menu-rows)
  "Return the popover's rows, in the order they are listed.

Each row is @code{(@var{label} @var{argv})}.  The transport verbs are
@command{playerctl}'s own, and the last row opens the player's interface in the
terminal the desktop starts programs in - it is the row that leaves this menu for
another program rather than asking the player for something.

@example
(media-menu-rows)
@result{} ((\"Play / Pause\" (\"playerctl\" \"play-pause\")) ...)
@end example"
  (list (list "Play / Pause" '("playerctl" "play-pause"))
        (list "Next track" '("playerctl" "next"))
        (list "Previous track" '("playerctl" "previous"))
        (list "Stop" '("playerctl" "stop"))
        (list "Open RMPC" '("kitty" "rmpc"))))

(define (media-menu-lines)
  "Return the labels of @code{media-menu-rows}, which is what Rofi lists.

@example
(media-menu-lines)
@result{} (\"Play / Pause\" \"Next track\" ...)
@end example"
  (map first (media-menu-rows)))

;; ===========================================
;; The headline
;; ===========================================

(define (media-menu-headline status track)
  "Return the line the menu is headed with: the player's state and the track.

Both arrive from the player, which is another program reporting somebody else's
words, so the three characters a markup renderer reads are taken out before the
line reaches a theme.

@example
(media-menu-headline \"Playing\" \"Loud & Fast\")
@result{} \"Playing · Loud Fast\"
@end example"
  (string-delete (lambda (character)
                   (memv character (list #\< #\> #\&)))
                 (format #f "~a · ~a" status track)))

;; ===========================================
;; The window
;; ===========================================

(define* (media-menu-rofi-argv headline #:key (offset 0))
  "Return the @command{rofi} argv for a popover headed by @var{headline}.

@var{offset} is how far down the screen the window is pinned: the bar's height
plus the gap a menu's shadow needs, which is the bar's arithmetic and not this
module's.  The window is as tall as the five rows, because a menu that drops from
a bar is read and not browsed.

@example
(media-menu-rofi-argv \"Playing · Song\" #:offset 36)
@end example"
  (list "rofi" "-dmenu" "-i" "-no-custom"
        "-theme-str"
        (string-append "entry { enabled: false; }"
                       " mode-switcher { enabled: false; }"
                       " inputbar { enabled: false; }")
        "-p" "Media"
        "-mesg" headline
        "-theme-str"
        (format #f "window { width: 24%; location: north; yoffset: ~apx; }"
                offset)
        "-theme-str"
        (format #f "listview { lines: ~a; dynamic: false; }"
                (length (media-menu-rows)))
        "-theme-str"
        "inputbar { children: [ button-light-close, prompt, entry ]; }"))

;; ===========================================
;; The program
;; ===========================================

(define* (media-menu-main args #:key (offset 0))
  "Ask what the player is doing, offer the rows, and run the one chosen, then exit.

@var{args} is @code{(command-line)} and is not read.  @var{offset} is where under
the bar the window is pinned, rendered into the launcher by
@code{(heks-linux waybar)}.

A menu that closed with nothing chosen - Escape, or a click outside - runs
nothing and is not an error.  A machine with no player running gets the two
sentences the bar itself shows, so the menu opens with \"Stopped · Nothing
playing\" rather than a headline with holes in it.

@example
(media-menu-main '(\"heks-media-menu\"))
@end example"
  (let* ((track (or (command-output '("playerctl" "metadata" "--format"
                                      "{{title}} — {{artist}}"))
                  ""))
         (status (or (command-output '("playerctl" "status")) ""))
         (headline (media-menu-headline (if (string-null? status)
                                          "Stopped"
                                          status)
                                        (if (string-null? track)
                                          "Nothing playing"
                                          track)))
         (answer (command-capture
                  (media-menu-rofi-argv headline #:offset offset)
                  #:input (string-append
                           (string-join (media-menu-lines) "\n")
                           "\n")))
         (choice (string-trim-right (cdr answer) #\newline))
         (row (find (lambda (entry) (string=? choice (first entry)))
                    (media-menu-rows))))
    (when row (command-run (second row)))
    (exit 0)))

;;; media-menu.scm ends here
