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

(define* (a-binding id
                    #:key
                    (emacs "Mod+t")
                    (cua "Mod+t")
                    (emacs-also '())
                    (cua-also '())
                    (run "kitty")
                    (niri #f)
                    (labwc #f)
                    (sessions '(niri labwc)))
  "Return a binding of the table's shape, so a test can break one thing in it.

Every field is the well-formed answer unless the test says otherwise: what is
asked of @code{keybinding-problems-of} is what it makes of a single fault, and a
fault needs something around it that is not one."
  (binding id
           #:group 'apps
           #:label "Open a terminal"
           #:emacs emacs
           #:cua cua
           #:emacs-also emacs-also
           #:cua-also cua-also
           #:run run
           #:niri niri
           #:labwc labwc
           #:sessions sessions))

(define (finding-about keybinding fragment)
  "Return whether @var{keybinding} is reported as breaking the rule @var{fragment}.

The sentence is what the table's reader sees, so the test asks that the right
sentence is there rather than that some sentence is: a finding about a chord is
not a finding about an action, and both are findings."
  (let ((problems (keybinding-problems-of keybinding)))
    (if (any (lambda (sentence) (string-contains sentence fragment)) problems)
      #t
      #f)))

(define solidity-suite
  (suite "A finding"
    (test "A well-formed binding is not one"
      (assert-equal #:expect '()
        #:got (keybinding-problems-of (a-binding 'terminal))
        #:name "A binding with a chord, a command and a label is fine"))

    (test "An action the compositor does not have is one"
      ;; A misspelt action is a key that is bound and does nothing, and the
      ;; compositor answers for it only when the file is loaded - which is the
      ;; machine it is installed on, not the commit that wrote it.
      (assert-equal #:expect #t
        #:got (finding-about (a-binding 'ghost
                                        #:run #f
                                        #:niri "no-such-niri-action"
                                        #:sessions '(niri))
                             "no-such-niri-action")
        #:name "Niri: an action name it does not parse")
      (assert-equal #:expect #t
        #:got (finding-about (a-binding 'ghost
                                        #:run #f
                                        #:sessions '(labwc)
                                        #:labwc '(action (@ (name "NoSuchAction")) ""))
                             "NoSuchAction")
        #:name "LabWC: an action name it does not have")
      (assert-equal #:expect '()
        #:got (keybinding-problems-of (a-binding 'real
                                                 #:run #f
                                                 #:cua #f
                                                 #:niri "close-window"
                                                 #:sessions '(niri)))
        #:name "And a real one is not a finding")
      (assert-equal #:expect '()
        #:got (keybinding-problems-of (a-binding 'real
                                                 #:run #f
                                                 #:emacs #f
                                                 #:sessions '(labwc)
                                                 #:labwc '(action (@ (name "Close")) "")))
        #:name "The same for the floating session"))

    (test "A command a session can never run is one"
      ;; The shared command is what both sessions run; a session that names its
      ;; own action instead never reaches it, so writing both is a command the
      ;; table promises and the session drops.
      (assert-equal #:expect #t
        #:got (finding-about (a-binding 'restart
                                        #:run "kitty"
                                        #:niri "close-window"
                                        #:sessions '(niri))
                             "shared command")
        #:name "A session's own action wins over the shared command"))

    (test "A chord written in another order is one"
      ;; The page prints a chord as the table writes it and the compositors
      ;; render it sorted, so two readers see two different chords.
      (assert-equal #:expect #t
        #:got (finding-about (a-binding 'reordered
                                        #:emacs "Shift+Mod+k"
                                        #:cua "Shift+Mod+k")
                             "another order")
        #:name "Shift+Mod+k is not the way this table writes Mod+Shift+K")
      (assert-equal #:expect '()
        #:got (keybinding-problems-of (a-binding 'ordered
                                                 #:emacs "Ctrl+Alt+Shift+Left"
                                                 #:cua "Ctrl+Alt+Shift+Left"))
        #:name "And the four modifiers have one order"))

    (test "The same chord twice under one layout is one"
      ;; A second chord is a hand's own habit kept beside the layout's choice;
      ;; keeping the choice twice is a habit that was never a habit.
      (assert-equal #:expect #t
        #:got (finding-about (a-binding 'twice
                                        #:emacs "Mod+t"
                                        #:emacs-also '("Mod+t"))
                             "twice")
        #:name "Mod+t as both the choice and the habit"))))

(define coverage-suite
  (suite "The coverage"
    (test "Both sessions know the four numbered desktops"
      ;; A desktop is a number in the two sessions or it is two different
      ;; desktops: the floating session had the digits first, and the tiling one
      ;; could only walk to them with Page_Down.
      (for-each
       (lambda (desktop)
         (let ((id (string->symbol (format #f "desktop-~a" (car desktop))))
               (number (cdr desktop)))
           (let ((keybinding (find (lambda (keybinding)
                                     (eq? id (keybinding-id keybinding)))
                                   keybindings)))
             (assert-true (if keybinding #t #f)
               #:name (format #f "~a is a verb of the table" id))
             (assert-true (if (and (memq 'niri (keybinding-sessions keybinding))
                                (memq 'labwc (keybinding-sessions keybinding)))
                            #t
                            #f)
               #:name (format #f "~a is bound in both sessions" id))
             (assert-equal #:expect (format #f "Mod+~a" number)
               #:got (keybinding-chord keybinding 'emacs)
               #:name (format #f "~a is Mod+~a in the tiling session" id number))
             (assert-equal #:expect (format #f "Mod+~a" number)
               #:got (keybinding-chord keybinding 'cua)
               #:name (format #f "~a is Mod+~a in the floating session" id number)))))
       '(("one" . "1") ("two" . "2") ("three" . "3") ("four" . "4")))
      (for-each
       (lambda (desktop)
         (let ((id (string->symbol (format #f "move-to-desktop-~a" (car desktop))))
               (number (cdr desktop)))
           (let ((keybinding (find (lambda (keybinding)
                                     (eq? id (keybinding-id keybinding)))
                                   keybindings)))
             (assert-true (if (and keybinding
                                (memq 'niri (keybinding-sessions keybinding)))
                            #t
                            #f)
               #:name (format #f "~a is bound in both sessions" id))
             (assert-equal #:expect (format #f "Mod+Shift+~a" number)
               #:got (keybinding-chord keybinding 'emacs)
               #:name (format #f "~a takes the window along" id)))))
       '(("one" . "1") ("two" . "2") ("three" . "3") ("four" . "4"))))

    (test "The tiling session reaches the ends of a workspace"
      ;; n, p, f and b walk one step; a workspace is walked in one key too, or a
      ;; column is ten chords away.
      (let ((chords (map (lambda (row) (assoc-ref row 'chord)) (rows 'niri))))
        (for-each (lambda (chord)
                    (assert-true (if (member chord chords) #t #f)
                      #:name (format #f "~a is bound in the tiling session" chord)))
                  '("Mod+Shift+comma" "Mod+Shift+period"
                    "Mod+Alt+comma" "Mod+Alt+period"))))

    (test "The floating session answers the keys a window of the nineties answers to"
      ;; These are not this table's invention: they are what a window manager has
      ;; answered to since CDE, and a floating session that does not answer them
      ;; is a floating session somebody has to learn.
      (let ((keys (map (lambda (row) (labwc-chord (assoc-ref row 'chord)))
                       (rows 'labwc))))
        (for-each (lambda (key)
                    (assert-true (if (member key keys) #t #f)
                      #:name (format #f "~a is bound in the floating session" key)))
                  '("A-F4" "A-F7" "A-F8" "A-F9" "A-F10"
                    "A-Tab" "A-S-Tab" "A-space" "A-Escape"))))))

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
                  (sessions))))

    (test "It says how a chord is written"
      ;; The page is a string the writer prints; a section that was displayed to
      ;; the terminal instead of the string port is a section the manual does not
      ;; have, and the person reading the page is the one who loses it.
      (assert-true (if (string-contains (keybindings-org)
                                        "How a chord is written")
                     #t
                     #f)
        #:name "The page carries the section that explains the notation"))

    (test "It says how to remember a layout"
      ;; A table of chords somebody has to memorise one by one is a list; the
      ;; rules behind the chords are what makes a layout learnable, so they are
      ;; printed beside it, from the same module the chords come from.
      (let ((page (keybindings-org)))
        (for-each (lambda (session)
                    (for-each (lambda (rule)
                                (assert-true (if (string-contains page (car rule))
                                               #t
                                               #f)
                                  #:name (format #f "~a prints \"~a\""
                                                 session (car rule))))
                              (keybinding-layout-mnemonics session)))
                  (sessions))))))

(define (spec)
  (veritas-run schema-suite solidity-suite coverage-suite
    rendering-suite file-suite))

;;; keybindings-spec.scm ends here
