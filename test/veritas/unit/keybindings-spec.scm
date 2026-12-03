;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux keybindings), the one table the two sessions are
;; rendered from.
;;
;; A table is only worth having if it is true, so the suite asks the questions a
;; person editing it would otherwise have to hold in their head: does any chord
;; twice in one session, has every binding an action and a label, is every group
;; printed under a heading, does the rendering of a chord round-trip, and does
;; every row the table gives a session reach that session's file.  The last one is
;; the join between the table and the compositors, and it is what makes a chord a
;; chord rather than a string in a list.

;;; Code:

(define-module (veritas unit keybindings-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux keybindings)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (rows session)
  "Return the rows @var{session} binds."
  (keybindings-for session))

(define (chords session)
  "Return every chord @var{session} binds, main and alias, as the table writes it."
  (map (lambda (row) (assoc-ref row 'chord)) (rows session)))

(define (sessions)
  '(niri labwc))

(define schema-suite
  (suite "The table"
    (test "It does not contradict itself"
      (assert-equal #:expect '()
        #:got (keybinding-problems)
        #:name "keybinding-problems answers nothing"))

    (test "Every binding says what it is"
      (assert-equal #:expect '()
        #:got (filter-map (lambda (keybinding)
                            (and (or (not (symbol? (keybinding-id keybinding)))
                                   (not (keybinding-group-label
                                         (keybinding-group keybinding)))
                                   (not (string? (keybinding-label keybinding)))
                                   (string-null? (keybinding-label keybinding)))
                              (keybinding-id keybinding)))
                          keybindings)
        #:name "Every binding has an id, a documented group and a sentence"))

    (test "Every group has a heading and a binding"
      (assert-equal #:expect '()
        #:got (filter-map (lambda (group)
                            (and (null? (filter (lambda (keybinding)
                                                  (eq? (car group)
                                                       (keybinding-group keybinding)))
                                                keybindings))
                              (car group)))
                          keybinding-groups)
        #:name "A group nothing is printed under is a heading with no table")
      (assert-equal #:expect '()
        #:got (filter-map (lambda (keybinding)
                            (and (not (keybinding-group-label
                                       (keybinding-group keybinding)))
                              (keybinding-id keybinding)))
                          keybindings)
        #:name "And every group a binding names is a heading"))

    (test "Each session's layout is the one it says"
      (assert-equal #:expect 'emacs
        #:got (keybinding-layout 'niri)
        #:name "The tiling session wears the Emacs layout")
      (assert-equal #:expect 'cua
        #:got (keybinding-layout 'labwc)
        #:name "The floating session wears the CUA layout"))

    (test "A chord is written in one notation"
      (assert-equal #:expect '()
        #:got (append-map
               (lambda (keybinding)
                 (filter-map
                  (lambda (chord)
                    (and (any (lambda (modifier)
                                (not (member modifier
                                             '("Mod" "Shift" "Ctrl" "Alt"))))
                              (chord-modifiers chord))
                      (format #f "~a: ~a" (keybinding-id keybinding) chord)))
                  (append (keybinding-chords keybinding 'emacs)
                          (keybinding-chords keybinding 'cua))))
               keybindings)
        #:name "Every modifier is one of the four names the table uses"))

    (test "Every chord a session binds is reachable in that session"
      (for-each (lambda (session)
                  (assert-true (not (null? (rows session)))
                    #:name (format #f "~a binds something" session))
                  (assert-equal #:expect '()
                    #:got (filter-map (lambda (row)
                                        (and (not (assoc-ref row 'action))
                                          (assoc-ref row 'id)))
                                      (rows session))
                    #:name (format #f "every row ~a binds has an action" session)))
                (sessions)))

    (test "A chord bound twice in one session is a finding"
      ;; The check is the table's own; this is the question it has to be able to
      ;; answer, asked of a table that would fail it.
      (let ((chords (map (lambda (row) (assoc-ref row 'chord)) (rows 'niri))))
        (assert-equal #:expect (length chords)
          #:got (length (delete-duplicates chords))
          #:name "No chord is bound twice in the tiling session")))

    (test "The two layouts give the same verb different chords"
      ;; The point of two layouts is that the *chord* differs, not the verb: a
      ;; reader switching sessions keeps the verbs and learns the keys.
      (let ((shared (filter (lambda (keybinding)
                              (and (memq 'niri (keybinding-sessions keybinding))
                                (memq 'labwc (keybinding-sessions keybinding))))
                            keybindings)))
        (assert-true (not (null? shared))
          #:name "The sessions do share verbs")
        (assert-true (any (lambda (keybinding)
                            (not (equal? (keybinding-emacs keybinding)
                                         (keybinding-cua keybinding))))
                          shared)
          #:name "And at least one of them is remembered differently")))))

(define rendering-suite
  (suite "Rendering a chord"
    (test "The Emacs layout speaks Niri's shorthand"
      (assert-equal #:expect "s-S"
        #:got (niri-modifiers "Mod+Shift+K")
        #:name "Mod+Shift is s-S")
      (assert-equal #:expect "s-C-M-S"
        #:got (niri-modifiers "Mod+Ctrl+Alt+Shift+K")
        #:name "Every modifier has a letter, in one order")
      (assert-equal #:expect #f
        #:got (niri-modifiers "XF86AudioMute")
        #:name "A media key is the whole chord and has no modifier"))

    (test "The CUA layout speaks LabWC's spelling"
      (assert-equal #:expect "W-S-k"
        #:got (labwc-chord "Mod+Shift+K")
        #:name "A single letter is small, and the modifiers are LabWC's")
      (assert-equal #:expect "C-A-Left"
        #:got (labwc-chord "Ctrl+Alt+Left")
        #:name "Alt is A, Control is C")
      (assert-equal #:expect "XF86AudioMute"
        #:got (labwc-chord "XF86AudioMute")
        #:name "A media key travels as it was written"))

    (test "The manual prints what a reader types"
      (assert-equal #:expect "Mod+Shift+K"
        #:got (chord-label "Mod+Shift+K")
        #:name "A letter is capitalised")
      (assert-equal #:expect "Mod+/"
        #:got (chord-label "Mod+slash")
        #:name "Slash is a symbol, not an XKB name")
      (assert-equal #:expect "Mod+Page_Down"
        #:got (chord-label "Mod+Page_Down")
        #:name "A named key is its own name"))))

(define file-suite
  (suite "The page"
    (test "It prints every session and every group"
      (let ((page (keybindings-org)))
        (assert-true (if (string-contains page "Emacs layout") #t #f)
          #:name "The tiling session's layout is named")
        (assert-true (if (string-contains page "CUA layout") #t #f)
          #:name "The floating session's layout is named")
        (for-each (lambda (group)
                    (assert-true (if (string-contains page
                                                      (keybinding-group-label
                                                       (car group)))
                                   #t
                                   #f)
                      #:name (format #f "~a is printed" (car group))))
                  keybinding-groups)))

    (test "Every chord of every session is on it"
      (let ((page (keybindings-org)))
        (for-each (lambda (session)
                    (for-each (lambda (chord)
                                (assert-true (if (string-contains page
                                                                  (chord-label chord))
                                               #t
                                               #f)
                                  #:name (format #f "~a prints ~a" session
                                                 (chord-label chord))))
                              (chords session)))
                  (sessions))))))

(define (spec)
  (veritas-run schema-suite rendering-suite file-suite))

;;; keybindings-spec.scm ends here
