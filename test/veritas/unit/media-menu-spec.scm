;;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; Unit tests for (heks-linux media-menu), the transport controls behind the
;;; bar's music glyph.
;;;
;;; The menu was a rendered Bash script: a `playerctl' pair for the headline, a
;;; `sed' that took the markup characters out of it, a `printf' of five rows into
;;; Rofi, and a `case' that ran the one chosen.  The cases here read the table and
;;; the argv, and run the program the way the bar does.
;;;
;;; The break the runs pin is the row the person picked: a menu whose labels and
;;; commands disagree reads the same in a file, and what the player was asked is
;;; the only answer a case can trust.

;;; Code:

(define-module (veritas unit media-menu-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux media-menu)
  #:use-module (heks-linux waybar)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (media-driver machine)
  "Return the program the bar launches, rendered against @var{machine}."
  (render-script! machine "heks-media-menu" (waybar-media-menu)))

(define (source-env)
  "Return the @code{HEKS_LINUX_CLONE} word that points a launcher at this tree."
  (format #f "HEKS_LINUX_CLONE=~a"
          (dirname (source-tree "heks-linux/media-menu"))))

(define (playerctl-stub track)
  "Return a @command{playerctl} stub that reports @var{track} and a playing state."
  (format #f "case \"$1\" in
    metadata) printf '%s\\n' ~a ;;
    status) printf 'Playing\\n' ;;
esac
exit 0"
          (format #f "'~a'" track)))

(define (rofi-answering answer)
  "Return a @command{rofi} stub that answers every menu with @var{answer}."
  (format #f "printf '%s\\n' ~a
exit 0"
          (if (string-null? answer) "''" (format #f "'~a'" answer))))

(define (call-to machine program)
  "Return the call @var{machine} recorded to @var{program}, if any."
  (find (lambda (call) (equal? (car call) program))
        (machine-calls machine)))

(define media-menu-test-suite
  (suite "media menu test suite"
    (test "The Menu Is A Table Of The Player's Own Verbs"
      (assert-equal #:expect '("Play / Pause" "Next track" "Previous track"
                               "Stop" "Open RMPC")
        #:got (media-menu-lines)
        #:name "The transport controls are listed in the order a person reads them")
      (assert-equal #:expect '()
        #:got (remove (lambda (row)
                        (member (first (second row)) '("playerctl" "kitty")))
                      (media-menu-rows))
        #:name "Every row runs the player, or the terminal the desktop starts")
      (assert-equal #:expect '("kitty" "rmpc")
        #:got (second (last (media-menu-rows)))
        #:name "And the last row opens the player's own interface"))

    (test "The Headline Is Plain Text, Whoever Wrote The Track"
      ;; The break: a title carrying a tag is a title, not an instruction to a
      ;; markup renderer.  `Playing · bLoud/b  Fast' is what the sed produced and
      ;; what this must keep producing.
      (assert-equal #:expect "Playing · Loud — Band"
        #:got (media-menu-headline "Playing" "Loud — Band")
        #:name "The state and the track, in that order")
      (assert-equal #:expect "Playing · bLoud/b  Fast"
        #:got (media-menu-headline "Playing" "<b>Loud</b> & Fast")
        #:name "The three characters a theme's markup reads are taken out"))

    (test "The Window Is Pinned Under The Bar, As Tall As Its Rows"
      (let ((argv (media-menu-rofi-argv "Playing · Song" #:offset 36)))
        (assert-true (not (eq? #f (member "-dmenu" argv)))
          #:name "It is a dmenu")
        (assert-equal #:expect "Media"
          #:got (cadr (member "-p" argv))
          #:name "With a prompt")
        (assert-equal #:expect "Playing · Song"
          #:got (cadr (member "-mesg" argv))
          #:name "And the headline above the list")
        (assert-true (not (eq? #f (find (lambda (word)
                                          (string-contains word "yoffset: 36px"))
                                        argv)))
          #:name "Pinned by the offset the launcher carries")
        (assert-true (not (eq? #f (find (lambda (word)
                                          (string-contains word "lines: 5"))
                                        argv)))
          #:name "And as tall as the five rows")))

    (test "The Row A Person Picks Is The Player Command It Runs"
      (let* ((machine (test-machine "media-next"))
             (script (media-driver machine))
             (run (machine-run machine script '()
                               #:env (list (source-env))
                               #:stubs (list (list "playerctl"
                                                   (playerctl-stub "Song — Band"))
                                             (list "rofi" (rofi-answering "Next track"))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The popover closes")
        (assert-true (not (eq? #f (member '("playerctl" "next")
                                          (machine-calls machine))))
          #:name "The chosen row asks the player for the next track")))

    (test "A Closed Popover Skips Nothing"
      (let* ((machine (test-machine "media-cancel"))
             (script (media-driver machine))
             (run (machine-run machine script '()
                               #:env (list (source-env))
                               #:stubs (list (list "playerctl"
                                                   (playerctl-stub "Song — Band"))
                                             (list "rofi" (rofi-answering ""))))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Closing the menu is not an error")
        (assert-true (eq? #f (member '("playerctl" "next")
                                     (machine-calls machine)))
          #:name "And nothing is skipped")))

    (test "The Headline The Menu Shows Has No Markup In It"
      (let* ((machine (test-machine "media-markup"))
             (script (media-driver machine))
             (run (machine-run machine script '()
                               #:env (list (source-env))
                               #:stubs (list (list "playerctl"
                                                   (playerctl-stub "<b>Loud</b> & Fast"))
                                             (list "rofi" (rofi-answering "")))))
             (menu (call-to machine "rofi"))
             (headline (and menu (cadr (member "-mesg" menu)))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The popover opens")
        (assert-true (and headline (eq? #f (string-contains headline "<")) #t)
          #:name "The angle brackets are gone")
        (assert-true (and headline (eq? #f (string-contains headline "&")) #t)
          #:name "And so is the ampersand")))))

(define (spec)
  (veritas-run media-menu-test-suite))
