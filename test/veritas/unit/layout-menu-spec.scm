;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux layout-menu), the bar's keyboard-layout pair.
;;
;; Two things here were shell arithmetic and shell parsing, and neither could be
;; asked a question: which way round the compositor should walk to reach a layout,
;; and what a listing from `niri msg keyboard-layouts` means.  Both are functions
;; now, and the cases are about the parts a machine cannot easily show you - the
;; tie that has to go forwards, the layout before the first one, a listing with no
;; star in it, a code list shorter than the compositor's.
;;
;; The programs themselves are run where a program is run: `waybar-spec` renders
;; both, hands the label a four-layout machine and the menu a choice, and reads the
;; argv the stubs were given.

;;; Code:

(define-module (veritas unit layout-menu-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux layout-menu)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; The listing niri prints: a header, then one row per layout, the one in use
;; marked with a star in the column before the index.
(define three
  "Keyboard layouts
  0 English (US)
 * 1 Dutch
  2 German")

(define four
  "Keyboard layouts
 * 0 English (US)
  1 Dutch
  2 German
  3 French")

(define (rows-of listing)
  "Return the rows @var{listing} parses to, discarding the current index."
  (call-with-values (lambda () (keyboard-layouts listing)) list))

(define (current-of listing)
  "Return the index @var{listing} marks as in use."
  (call-with-values (lambda () (keyboard-layouts listing)) (lambda (current rows) current)))

(define layout-menu-test-suite
  (suite "layout menu test suite"
    (test "A Listing Is A Header And A Row Per Layout"
      (assert-equal #:expect '(1 ((0 . "English (US)") (1 . "Dutch") (2 . "German")))
        #:got (rows-of three)
        #:name "The header is not a row, and the star is not part of the name")
      (assert-equal #:expect '(#f ((0 . "English (US)") (1 . "Dutch")))
        #:got (rows-of "Keyboard layouts\n  0 English (US)\n  1 Dutch")
        #:name "A listing where nothing is marked has no current layout")
      (assert-equal #:expect '(#f ()) #:got (rows-of "")
        #:name "A machine with no compositor to ask parses to nothing"))

    (test "The Bar Shows The Code Of The Layout In Use"
      (assert-equal #:expect "NL"
        #:got (layout-label '("us" "nl" "de") three)
        #:name "Two letters, in capitals, for the layout the compositor is on")
      (assert-equal #:expect "US"
        #:got (layout-label '("us" "nl" "de") four)
        #:name "And the first layout of a machine that starts on it"))

    (test "A Layout The Desktop Does Not Know Is Named, Not Numbered"
      (assert-equal #:expect "Français"
        #:got (layout-label '("us" "nl")
                            "Keyboard layouts\n  0 English (US)\n * 2 Français")
        #:name "Somebody edited the compositor by hand: its name beats nothing")
      (assert-equal #:expect #f
        #:got (layout-label '() "Keyboard layouts\n  0 English (US)")
        #:name "A listing with no star and no codes has nothing to show"))

    (test "The Shorter Way Round Is The One The Menu Takes"
      ;; The break this exists for: a menu that always steps `next' walks the whole
      ;; list to reach the layout before the first one, and three commands that read
      ;; the same as one feel nothing alike.
      (assert-equal #:expect '(1 . prev)
        #:got (layout-steps 0 3 4)
        #:name "The last layout of four is one step back, not three forward")
      (assert-equal #:expect '(1 . next)
        #:got (layout-steps 0 1 4)
        #:name "And the one beside it is one step forward")
      (assert-equal #:expect '(1 . next)
        #:got (layout-steps 2 0 3)
        #:name "The first layout, from the last of three, wraps forwards")
      (assert-equal #:expect '(2 . next)
        #:got (layout-steps 0 2 4)
        #:name "A tie goes forwards: half of four is two either way")
      (assert-equal #:expect '(0 . next)
        #:got (layout-steps 1 1 4)
        #:name "Asking for the layout in use asks for no step at all")
      (assert-equal #:expect '(0 . next)
        #:got (layout-steps 0 0 0)
        #:name "And a machine with no layouts is not a division by zero"))

    (test "The Menu Marks The Layout In Use"
      (assert-equal #:expect '("  English (US)" "✓ Dutch")
        #:got (layout-menu-lines '((0 . "English (US)") (1 . "Dutch")) 1)
        #:name "The row in use carries the check, the rest carry its width")
      (assert-equal #:expect "Dutch"
        #:got (layout-chosen-name "✓ Dutch")
        #:name "The check is what comes back off a chosen row")
      (assert-equal #:expect "German"
        #:got (layout-chosen-name "  German")
        #:name "And so are the two spaces of a row that was not in use")
      (assert-equal #:expect "English (US)"
        #:got (layout-chosen-name "English (US)")
        #:name "A name with nothing in front of it is a name"))

    (test "A Chosen Row Is Found By The Name It Shows"
      (assert-equal #:expect 1
        #:got (layout-row-index '((0 . "English (US)") (1 . "Dutch")) "Dutch")
        #:name "The index is the compositor's, not the row's position in a menu")
      (assert-true (not (layout-row-index '((0 . "English (US)")) "German"))
        #:name "And a name no row carries is no index"))

    (test "One Command Per Step, Because That Is What The Compositor Takes"
      (assert-equal #:expect '()
        #:got (remove (lambda (command)
                        (equal? command '("niri" "msg" "action" "switch-layout" "prev")))
                      (layout-switch-commands 2 'prev))
        #:name "Two steps back are two commands, both of them back")
      (assert-equal #:expect 3
        #:got (length (layout-switch-commands 3 'next))
        #:name "And three forwards are three"))

    (test "The Window Is As Tall As The Layouts, And Pinned Under The Bar"
      (let ((argv (layout-menu-argv 2 #:offset 38)))
        (assert-equal #:expect "rofi"
          #:got (car argv)
          #:name "The menu is Rofi's")
        (assert-true (not (eq? #f (member "Keyboard layout" argv)))
          #:name "Titled so a person knows which menu this is")
        (assert-true (not (eq? #f (member "listview { lines: 2; dynamic: false; }" argv)))
          #:name "With a list exactly as long as the layouts it offers")
        (assert-true (not (eq? #f (member "window { width: 22%; location: north; yoffset: 38px; }"
                                          argv)))
          #:name "And pinned by the offset the bar's own height gives it"))
      (assert-equal #:expect '("pkill" "-RTMIN+8" "waybar")
        #:got (layout-notify-command)
        #:name "The bar is poked rather than polled"))))

(define (spec)
  (veritas-run layout-menu-test-suite))
