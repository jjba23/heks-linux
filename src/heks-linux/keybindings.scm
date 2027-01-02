;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The desktop's keys, as one table, in two layouts.
;;
;; There used to be two binding lists - one inside @code{(heks-linux niri)} and
;; one inside @code{(heks-linux labwc)} - and everything about them was a copy:
;; the command, written twice; the sentence that describes it, written twice and
;; usually differently; the chord, chosen twice, so the two sessions disagreed
;; about the same verb and nothing noticed.  This module is the one table, and the
;; compositors are two renderings of it.
;;
;; *The schema.*  A @code{keybinding} names what a key does, not where it goes:
;;
;; @example
;; (binding 'terminal
;;          #:group 'apps
;;          #:label "Open a terminal"
;;          #:emacs "Mod+t"
;;          #:cua "Mod+Return"
;;          #:run "kitty")
;; @end example
;;
;; - @code{id} is the stable name a spec, a page or another project can talk
;;   about.  Renaming a chord never renames the verb;
;; - @code{group} is the section the manual prints it under;
;; - @code{label} is the sentence the manual prints and the compositor shows in
;;   its own hotkey overlay: one wording, two readers;
;; - @code{emacs} and @code{cua} are the chord each layout gives it, in one
;;   notation for both - @code{Mod+Shift+K}, with XKB key names - so the page can
;;   print what the table says without a second spelling;
;; - @code{run} is the program to launch; @code{niri} and @code{labwc} are for
;;   what only one compositor can do (a Niri action, a LabWC @code{<action>}), or
;;   for a command that has to differ between the sessions.
;;
;; *The two layouts.*  A layout is a way of remembering chords, not a set of
;; features.  The tiling session wears the *Emacs* one, because its people live in
;; Emacs - movement on @code{n}, @code{p}, @code{f}, @code{b} is @code{C-n},
;; @code{C-p}, @code{C-f}, @code{C-b}; @code{Mod+o} is @code{C-x o}, another
;; window; the clipboard is @code{Mod+y}, yank - and the floating session wears
;; the *CUA* one, because a window that behaves like a 1990s window manager should
;; be told so with 1990s keys: @code{Mod+q} closes, the arrows snap, @code{Tab}
;; switches.
;;
;; @code{(keybinding-layout 'niri)} answers @code{emacs} and
;; @code{(keybinding-layout 'labwc)} answers @code{cua}; a binding that names one
;; chord and not the other is only bound in the session that has a layout for it,
;; which is what @code{sessions} defaults to.
;;
;; *What is checked.*  @code{keybinding-problems} answers every way the table
;; contradicts itself: a duplicate id, a chord bound twice in one session, a
;; binding with a chord but no action, a chord in a session it says it is not in,
;; a chord written in another modifier order, the same chord kept twice under one
;; layout, a shared command a session's own action makes unreachable, an action
;; the compositor does not have, a group nobody documented.  The last one needs a
;; vocabulary to check against, and @code{niri-actions} and @code{labwc-actions}
;; are it: the names were read off the compositors (Niri 26.04's @code{niri
;; validate}, LabWC 0.20's labwc-actions(5)) rather than invented here, because an
;; action nobody parses is a key that is bound, looks right in the tree and does
;; nothing on the machine.  A spec asserts the list is empty, and it is the same
;; list a person can print while editing the table.
;;
;; *How the chords are remembered.*  A layout is a rule before it is a table:
;; @code{keybinding-layout-mnemonics} holds the rules the chords obey - the four
;; directions, Shift as the bigger sibling, Ctrl as the session's own service - and
;; the manual prints them above the tables they explain.
;;
;; *What the compositors do with it.*  @code{keybindings-for} answers the rows one
;; session binds, each with the chord in that session's layout and the action it
;; runs.  @code{(heks-linux niri)} writes them as KDL and @code{(heks-linux
;; labwc)} writes them as @code{<keybind>} elements; neither chooses a chord, and
;; neither writes a description.

;;; Code:

(define-module (heks-linux keybindings)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux palette-picker)
  #:use-module (heks-linux balkr)
  #:use-module (heks-linux session)
  #:use-module (heks-linux welcome)
  #:export (binding keybinding?
                    keybinding-id
                    keybinding-label
                    keybinding-group
                    keybinding-emacs
                    keybinding-cua
                    keybinding-emacs-also
                    keybinding-cua-also
                    keybinding-run
                    keybinding-niri
                    keybinding-labwc
                    keybinding-sessions
                    keybinding-locked?
                    keybinding-inhibiting?
                    keybinding-cooldown
                    keybinding-groups
                    keybinding-group-label
                    keybinding-group-description
                    keybinding-layout
                    keybinding-layout-label
                    keybinding-layout-description
                    keybinding-layout-mnemonics
                    keybinding-chords
                    keybinding-chord
                    niri-modifiers
                    niri-actions
                    labwc-actions
                    keybindings
                    keybindings-for
                    keybinding-problems
                    keybinding-problems-of
                    chord-modifiers
                    chord-key
                    chord-label
                    niri-chord
                    labwc-chord
                    keybindings-org
                    write-keybindings-doc))

;;; ====== The schema ======

(define-record-type <keybinding>
  (%binding id group label emacs cua emacs-also cua-also run niri labwc sessions
            locked? inhibiting? cooldown)
  keybinding?
  (id keybinding-id)
  (group keybinding-group)
  (label keybinding-label)
  (emacs keybinding-emacs)
  (cua keybinding-cua)
  (emacs-also keybinding-emacs-also)
  (cua-also keybinding-cua-also)
  (run keybinding-run)
  (niri keybinding-niri)
  (labwc keybinding-labwc)
  (sessions keybinding-sessions)
  (locked? keybinding-locked?)
  (inhibiting? keybinding-inhibiting?)
  (cooldown keybinding-cooldown))

(define* (binding id
                  #:key
                  group
                  label
                  (emacs #f)
                  (cua #f)
                  (emacs-also '())
                  (cua-also '())
                  (run #f)
                  (niri #f)
                  (labwc #f)
                  (sessions '(niri labwc))
                  (locked? #f)
                  (inhibiting? #t)
                  (cooldown #f))
  "Describe one verb of the desktop: what it does, and the chord each layout gives it.

@var{id} is the stable name, @var{group} the section of the manual it is printed
under and @var{label} the sentence both the manual and the compositor's own
hotkey overlay show.

@var{emacs} and @var{cua} are the chords the two layouts give it, in one
notation for both: the modifiers the session's layout uses - @code{Mod},
@code{Ctrl}, @code{Alt}, @code{Shift} - joined to an XKB key name with
@code{+}, as in @code{Mod+Shift+K}.  A key that is the whole chord, such as a
media key, is written on its own.  @var{emacs-also} and @var{cua-also} are the
second chords a layout may keep for the same verb - the one a hand already knows,
kept beside the one the layout chose.

@var{run} is the program the verb launches, the same in both sessions.
@var{niri} and @var{labwc} are for what only one compositor can do: a Niri action
such as @code{close-window}, or a LabWC action s-expression.  They are also how a
command that differs between the two sessions is written: a string in @var{labwc}
is a program, because that is what a labwc binding runs, and @var{niri} says so
with @code{(cons 'run COMMAND)} - a pair, so a Niri action name and a shell line
cannot be mistaken for one another.

@var{sessions} is which sessions bind it at all - a Niri-only verb such as the
column geometry is @code{(niri)}.  @var{locked?} lets a key work on the lock
screen, which is what the volume and brightness keys are for, and
@var{inhibiting?} is @code{#f} for the one chord that has to work when a window
has taken the keyboard.  @var{cooldown} is how many milliseconds Niri waits
before it fires the binding again - what a wheel needs, because one flick is
eight events and eight events are eight desktops without it."
  (%binding id
            group
            label
            emacs
            cua
            emacs-also
            cua-also
            run
            niri
            labwc
            sessions
            locked?
            inhibiting?
            cooldown))

;;; ====== The groups, and the layouts ======

;; The sections the manual prints the keys under, in the order it prints them.
;;
;; Each entry is (ID LABEL DESCRIPTION): the symbol a binding names as its
;; group, the heading, and the sentence under it.  A group is a promise that the
;; keys in it belong together - `capture' is every way to take a picture,
;; `system' is every way to leave - which is what makes the table readable
;; rather than an alphabetical list.
(define keybinding-groups
  '((launcher "The launcher"
              "One key, every way in: applications, windows, files and the clipboard.")
    (apps "Applications"
          "The programs a session opens, by name.")
    (windows "Windows"
             "The window in front of you: close it, fill it, float it, move it.")
    (workspaces "Desktops and outputs"
                "The desktops, the monitors they sit on, and the overview.")
    (layout "Columns"
            "The tiling session's geometry: which column a window is in, and how wide.")
    (capture "Capture"
             "Screenshots, GIFs and video, and the editor they land in.")
    (overlays "The overlays"
              "The lens, the zoom and the colour picker, over whatever is on screen.")
    (media "Sound, light and the player"
           "The keys a laptop's own keyboard has, and they work when it is locked.")
    (system "The session"
            "Lock it, leave it, restart what it runs, and ask it what a key does.")))

(define (keybinding-group-label group)
  "Return the heading @var{group} is printed under."
  (let ((entry (assq group keybinding-groups)))
    (and entry (list-ref entry 1))))

(define (keybinding-group-description group)
  "Return the sentence that says what @var{group} holds."
  (let ((entry (assq group keybinding-groups)))
    (and entry (list-ref entry 2))))

(define (keybinding-layout session)
  "Return the layout @var{session} wears: @code{emacs} or @code{cua}."
  (case session
    [(niri) 'emacs]
    [(labwc) 'cua]
    [else (error "keybinding-layout: unknown session:" session)]))

(define (keybinding-layout-label session)
  "Return the name of the layout @var{session} wears, for a heading."
  (case (keybinding-layout session)
    [(emacs) "the Emacs layout"]
    [(cua) "the CUA layout"]
    [else "the layout"]))

(define (keybinding-layout-description session)
  "Return the sentence that says what @var{session}'s layout is for."
  (case (keybinding-layout session)
    [(emacs)
     (string-append "Movement is Emacs' own: ~n~, ~p~, ~f~ and ~b~ walk the "
                    "windows, ~Mod+o~ is the other window, and the clipboard is "
                    "where yank is.")]
    [(cua)
     (string-append "A window that behaves like a window of the nineties is told so "
                    "with its keys: ~Mod+q~ closes, the arrows snap, Tab "
                    "switches.")]))

;; The rules behind the chords, one list per layout.
;;
;; A table of keys is memorised one chord at a time unless the chords obey a rule,
;; and a rule nobody writes down is a rule only its author knows.  Each entry is
;; (TITLE SENTENCE): the rule in three or four words, and why the chords it covers
;; are where they are.  The manual prints them under the layout, so a person
;; learning the session learns the rule rather than the row.
(define keybinding-mnemonics
  `((emacs
     ("The four directions"
      ,(string-append
        "~n~, ~p~, ~f~ and ~b~ are what ~C-n~, ~C-p~, ~C-f~ and ~C-b~ are in "
        "Emacs - down, up, right and left - and Alt is the same four carrying the "
        "window rather than the focus."))
     ("The ends of the row"
      ,(string-append
        "Comma and period are the first and last column, the way ~M-<~ and ~M->~ "
        "are the ends of a buffer; Alt moves the column there instead of the "
        "focus."))
     ;; Every chord is written as Org code: `Shift+T' and `Shift+E' in one
     ;; sentence are a `+' either side of the words between them, and Org reads
     ;; that as a strikethrough - the page arrived with the rule crossed out.
     ("Shift is the bigger sibling"
      ,(string-append
        "The letter keeps its verb and Shift grows it: ~t~ is a terminal and "
        "~Shift+T~ an Eshell, ~e~ an Emacs frame and ~Shift+E~ an Emacs client "
        "in a terminal, ~w~ picks a wallpaper and ~Shift+W~ paints the screen."))
     ("Ctrl is the session's own service"
      ,(string-append
        "A Ctrl chord restarts what the session runs rather than acting on a "
        "window: ~Ctrl+W~ the bar and its siblings, ~Ctrl+E~ the editor daemon, "
        "~Ctrl+B~ the next wallpaper."))
     ("The window verbs are Emacs verbs"
      ,(string-append
        "~m~ maximizes the column the way ~M-m~ returns to the indentation, ~c~ "
        "centers it, ~k~ kills the window, ~y~ yanks the clipboard, ~o~ is the "
        "other window (~C-x o~) and ~d~ is dired.")))
    (cua
     ("The window keys of every desktop since 1995"
      ,(string-append
        "~Alt+F4~ closes, ~Alt+F7~ moves, ~Alt+F8~ resizes, ~Alt+F9~ minimizes "
        "and ~Alt+F10~ maximizes, and ~Alt+space~ opens the window's own menu."))
     ("The arrows snap, Ctrl+Alt walks the monitors"
      ,(string-append
        "Mod plus an arrow pushes the window against that edge; ~Ctrl+Alt~ plus "
        "an arrow gives the keyboard to the next monitor, and ~Ctrl+Alt+Shift~ "
        "takes the window along."))
     ("Every desktop is a digit"
      ,(string-append
        "~Mod+1~ to ~Mod+4~ are the four desktops and Shift takes the window "
        "with you, which is how a desktop has been reached since the first "
        "taskbar."))
     ("Tab switches, Escape walks"
      ,(string-append
        "~Mod+Tab~ and ~Alt+Tab~ raise the switcher; ~Alt+Escape~ moves to the "
        "next window without it.")))))

(define (keybinding-layout-mnemonics session)
  "Return the rules that make @var{session}'s chords memorable, as (TITLE SENTENCE).

They are the why of the table rather than the table: a chord can be looked up,
but a person types their session's keys from memory, and memory is a rule."
  (or (assq-ref keybinding-mnemonics (keybinding-layout session)) '()))

;;; ====== Chords ======

(define (chord-parts chord)
  "Return the modifiers and the key @var{chord} names, as a list of strings."
  (string-split chord #\+))

(define (chord-modifiers chord)
  "Return the modifiers of @var{chord}, in the order it wrote them."
  (drop-right (chord-parts chord) 1))

(define (chord-key chord)
  "Return the key @var{chord} names."
  (last (chord-parts chord)))

(define (canonical-modifier modifier)
  "Return @var{modifier} as one of the four names this table uses.

A chord is written once and rendered twice, so the spelling has to survive the
translation: @code{Mod} is the session's own modifier key, @code{Ctrl} is
Control, @code{Alt} is Alt and @code{Shift} is Shift, whatever the compositor
calls them."
  (cond
    [(member modifier '("Mod" "Super" "Win")) "Mod"]
    [(member modifier '("Ctrl" "Control")) "Ctrl"]
    [(member modifier '("Alt")) "Alt"]
    [(member modifier '("Shift")) "Shift"]
    [else modifier]))

(define (niri-modifiers chord)
  "Return the Niri shorthand @var{chord} is written as: @code{s-S} for Mod+Shift.

The shorthand is this tree's own - @code{s} for the Mod key, @code{S} Shift,
@code{C} Control and @code{M} Alt - and it is the spelling
@code{niri-translate-mod} reads into KDL."
  (let ((modifiers (map canonical-modifier (chord-modifiers chord))))
    (if (null? modifiers)
      #f
      (string-join (map (lambda (modifier)
                          (cond
                            [(string=? modifier "Mod") "s"]
                            [(string=? modifier "Shift") "S"]
                            [(string=? modifier "Ctrl") "C"]
                            [(string=? modifier "Alt") "M"]
                            [else modifier]))
                        ;; One order for every chord, so a reading of the table
                        ;; and a reading of the rendered file sort the same way.
                        (sort modifiers
                              (lambda (a b)
                                (< (modifier-rank a) (modifier-rank b)))))
                   "-"))))

(define (modifier-rank modifier)
  "Return where @var{modifier} sorts in a chord: Mod, Ctrl, Alt, Shift."
  (cond
    [(string=? modifier "Mod") 0]
    [(string=? modifier "Ctrl") 1]
    [(string=? modifier "Alt") 2]
    [(string=? modifier "Shift") 3]
    [else 4]))

(define (niri-chord chord)
  "Return @var{chord} in the spelling Niri's binding table uses."
  (let ((modifier (niri-modifiers chord))
        (key (chord-key chord)))
    (if modifier (format #f "~a/~a" modifier key) key)))

(define (labwc-chord chord)
  "Return @var{chord} in the spelling LabWC's keybinds use: @code{W-S-k}.

LabWC names its modifiers @code{W} (Super), @code{S} (Shift), @code{C}
(Control) and @code{A} (Alt), and a single-letter key is written small - the
capital in the table is the way a chord reads, not a modifier."
  (let* ((modifiers (map canonical-modifier (chord-modifiers chord)))
         (given (chord-key chord))
         (key (if (and (= 1 (string-length given))
                    (char-alphabetic? (string-ref given 0)))
                (string-downcase given)
                given)))
    (string-join (append (map (lambda (modifier)
                                (cond
                                  [(string=? modifier "Mod") "W"]
                                  [(string=? modifier "Shift") "S"]
                                  [(string=? modifier "Ctrl") "C"]
                                  [(string=? modifier "Alt") "A"]
                                  [else modifier]))
                              modifiers)
                         (list key))
                 "-")))

(define (display-key key)
  "Return @var{key} the way a page prints it: @code{/} for @code{slash}.

The table names a key by its XKB name, because that is what the compositors read;
a page that printed @code{Mod+slash} would be a page about XKB.  The symbols a
reader types are spelled back, a single letter is capitalised, and everything else
- @code{Page_Down}, @code{Left}, @code{F4}, @code{XF86AudioMute} - is what a
reader types anyway."
  (cond
    [(string=? key "slash") "/"]
    [(string=? key "question") "?"]
    [(string=? key "minus") "-"]
    [(string=? key "equal") "="]
    [(string=? key "comma") ","]
    [(string=? key "period") "."]
    [(string=? key "space") "Space"]
    [(and (= 1 (string-length key)) (char-alphabetic? (string-ref key 0)))
     (string-upcase key)]
    [else key]))

(define (chord-label chord)
  "Return @var{chord} the way the manual prints it: @code{Mod+Shift+K}."
  (string-join (append (map canonical-modifier (chord-modifiers chord))
                       (list (display-key (chord-key chord))))
               "+"))

(define (chord-org-label chord)
  "Return @var{chord} as the manual writes it in Org: @code{~Mod+Shift+K~}.

A chord carries a @code{+} either side of its modifiers, and Org reads two of
them as a strikethrough: the page arrived with @code{Mod+Shift+P} printed as
@code{Mod}, the word @code{Shift} crossed out, and the letter.  Written as Org
code it is the monospace word the reader expects, and nothing in it is markup."
  (format #f "~a~a~a" "~" (chord-label chord) "~"))

;;; ====== The table ======
;;
;; The order is the order the manual prints a group in, so the busiest verb of a
;; group comes first.  A binding that names one chord and not the other is bound
;; only in the session whose layout has one; `sessions' is left at its default
;; when both do.

;; Every key the desktop binds, once, with the chord each layout gives it.
(define keybindings
  (list
   ;; ---- The launcher --------------------------------------------------------
   (binding 'launcher
            #:group 'launcher
            #:label "Open the launcher"
            #:emacs "Mod+slash"
            #:emacs-also '("Mod+space")
            #:cua "Mod+space"
            #:cua-also '("Mod+slash")
            #:run (session-launcher-command))
   (binding 'session-menu
            #:group 'launcher
            #:label "Open the session menu"
            #:emacs "Mod+Escape"
            #:cua "Mod+p"
            #:run (hittir-session-menu-command))
   (binding 'display-studio
            #:group 'launcher
            #:label "Arrange the monitors"
            #:emacs "Mod+Shift+P"
            #:cua "Mod+Shift+p"
            #:run "vindauga")
   (binding 'switcher
            #:group 'launcher
            #:label "Switch between windows"
            #:emacs "Mod+o"
            #:cua "Mod+Tab"
            #:cua-also '("Alt+Tab")
            ;; Both sessions switch windows, and not with the same program: the
            ;; floating session asks its own compositor, which is what a window
            ;; switcher looks like in a stacking desktop.
            #:niri (cons 'run (hittir-window-switcher-command))
            #:labwc '(action (@ (name "NextWindow")
                                (workspace "current")
                                (output "focused"))
                             ""))
   (binding 'switcher-previous
            #:group 'launcher
            #:label "Switch to the previous window"
            #:cua "Mod+Shift+Tab"
            #:cua-also '("Alt+Shift+Tab")
            #:sessions '(labwc)
            #:labwc '(action (@ (name "PreviousWindow")
                                (workspace "current")
                                (output "focused"))
                             ""))
   (binding 'switcher-immediate
            #:group 'launcher
            #:label "Switch to the next window without the switcher"
            ;; Alt+Escape is the other half of Alt+Tab: the same walk, without the
            ;; list drawn over the desktop.
            #:cua "Alt+Escape"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "NextWindowImmediate")
                                (workspace "current")
                                (output "focused"))
                             ""))

   ;; ---- Applications --------------------------------------------------------
   (binding 'terminal
            #:group 'apps
            #:label "Open a terminal"
            #:emacs "Mod+t"
            #:emacs-also '("Mod+Return")
            #:cua "Mod+Return"
            #:run "kitty")
   (binding 'shell
            #:group 'apps
            #:label "Open a shell in the terminal"
            #:cua "Mod+t"
            #:sessions '(labwc)
            #:run "kitty bash")
   (binding 'emacs-frame
            #:group 'apps
            #:label "Open an Emacs frame"
            #:emacs "Mod+e"
            #:cua "Mod+e"
            #:run "emacsclient -c")
   (binding 'emacs-terminal
            #:group 'apps
            #:label "Open a terminal Emacs client"
            #:emacs "Mod+Shift+E"
            #:cua "Mod+Shift+e"
            #:run "kitty emacsclient -t")
   (binding 'eshell
            #:group 'apps
            #:label "Open an Eshell window"
            #:emacs "Mod+Shift+T"
            #:cua "Mod+Shift+t"
            #:run (string-append
                   "emacsclient -ce '(eshell \"new\")"
                   "(rename-buffer (concat \"*eshell: \" (float-time) \"*\"))'"))
   (binding 'browser
            #:group 'apps
            #:label "Open the browser"
            #:emacs "Mod+i"
            #:cua "Mod+i"
            #:run "chromium")
   (binding 'files
            #:group 'apps
            #:label "Open the file manager"
            #:emacs "Mod+d"
            #:cua "Mod+b"
            #:run "nautilus -w")
   (binding 'agent
            #:group 'apps
            #:label "Ask the assistant"
            #:emacs "Mod+j"
            #:cua "Mod+j"
            ;; The key opens the table of agents the machine declares
            ;; (see (heks-linux agents)), not one client: with a single agent
            ;; installed it starts it, and with several it opens the menu.
            #:run "heks-agent")
   (binding 'model-ask
            #:group 'apps
            #:label "Ask the local model"
            ;; The same command the desktop entry runs: a prompt from zenity and
            ;; the answer beside it, with the endpoint started for the question.
            #:emacs "Mod+Shift+I"
            #:cua "Mod+Shift+i"
            #:run "heks-model ask --prompt")
   (binding 'music
            #:group 'apps
            #:label "Open RMPC in the terminal"
            #:emacs "Mod+Shift+M"
            #:cua "Mod+m"
            #:run "kitty rmpc")
   (binding 'clipboard
            #:group 'apps
            #:label "Browse the clipboard"
            #:emacs "Mod+y"
            #:cua "Mod+v"
            #:run (hittir-clipboard-command))
   (binding 'palette
            #:group 'apps
            #:label "Open the palette chooser"
            #:emacs "Mod+Shift+C"
            #:cua "Mod+Shift+c"
            #:run (palette-picker-command))
   (binding 'wallpaper-pick
            #:group 'apps
            #:label "Pick a wallpaper from the collection"
            #:emacs "Mod+Shift+W"
            #:cua "Mod+Shift+w"
            #:run "skyla pick")
   (binding 'wallpaper-random
            #:group 'apps
            #:label "Shuffle the wallpaper"
            #:emacs "Mod+Shift+B"
            #:cua "Mod+Shift+b"
            #:run "skyla random")
   (binding 'wallpaper-next
            #:group 'apps
            #:label "Show the next wallpaper picture"
            #:emacs "Mod+Ctrl+b"
            #:cua "Mod+Ctrl+b"
            #:run "skyla next")
   (binding 'dnd
            #:group 'apps
            #:label "Toggle do-not-disturb notifications"
            #:emacs "Mod+Shift+N"
            #:cua "Mod+Shift+n"
            #:run "heks-session-start dnd")
   (binding 'dock
            #:group 'apps
            #:label "Restart the dock"
            #:emacs "Mod+Shift+D"
            #:sessions '(niri)
            ;; The dock the key just killed still holds the lock while it dies,
            ;; so the replacement queues for it; the session's own start
            ;; command is the one that holds the lock in the first place.
            #:run (format #f "pkill lambdock || true; ~a"
                          (session-dock-command #:wait #t)))

   ;; ---- Windows -------------------------------------------------------------
   (binding 'close
            #:group 'windows
            #:label "Close the focused window"
            #:emacs "Mod+k"
            #:emacs-also '("Mod+q")
            #:cua "Mod+q"
            #:cua-also '("Alt+F4")
            #:niri "close-window"
            #:labwc '(action (@ (name "Close")) ""))
   (binding 'fullscreen
            #:group 'windows
            #:label "Toggle fullscreen"
            #:emacs "Mod+Shift+F"
            #:cua "Mod+Shift+f"
            #:niri "fullscreen-window"
            #:labwc '(action (@ (name "ToggleFullscreen")) ""))
   (binding 'maximize
            #:group 'windows
            #:label "Maximize the focused window"
            #:cua "Mod+f"
            #:cua-also '("Alt+F10")
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleMaximize")) ""))
   (binding 'minimize
            #:group 'windows
            #:label "Minimize the focused window"
            #:cua "Alt+F9"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "Iconify")) ""))
   (binding 'move-window
            #:group 'windows
            #:label "Move the window with the keyboard"
            #:cua "Alt+F7"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "Move")) ""))
   (binding 'resize-window
            #:group 'windows
            #:label "Resize the window with the keyboard"
            #:cua "Alt+F8"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "Resize")) ""))
   (binding 'snap-left
            #:group 'windows
            #:label "Snap the window to the left edge"
            #:cua "Mod+Left"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "SnapToEdge") (direction "left")) ""))
   (binding 'snap-right
            #:group 'windows
            #:label "Snap the window to the right edge"
            #:cua "Mod+Right"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "SnapToEdge") (direction "right")) ""))
   (binding 'snap-up
            #:group 'windows
            #:label "Snap the window to the top edge"
            #:cua "Mod+Up"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "SnapToEdge") (direction "up")) ""))
   (binding 'snap-down
            #:group 'windows
            #:label "Snap the window to the bottom edge"
            #:cua "Mod+Down"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "SnapToEdge") (direction "down")) ""))
   (binding 'stick
            #:group 'windows
            #:label "Stick the window to every desktop"
            #:cua "Mod+Shift+space"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleOmnipresent")) ""))
   (binding 'above
            #:group 'windows
            #:label "Keep the window above the others"
            #:cua "Mod+Shift+d"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleAlwaysOnTop")) ""))
   (binding 'below
            #:group 'windows
            #:label "Keep the window below the others"
            #:cua "Mod+Shift+a"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleAlwaysOnBottom")) ""))
   (binding 'shade
            #:group 'windows
            #:label "Shade or unshade the window"
            #:cua "Mod+Shift+h"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleShade")) ""))
   (binding 'decorations
            #:group 'windows
            #:label "Show or hide the window's decorations"
            #:cua "Mod+Shift+o"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleDecorations")) ""))
   (binding 'show-desktop
            #:group 'windows
            #:label "Show the desktop"
            #:cua "Mod+d"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleShowDesktop")) ""))
   (binding 'tearing
            #:group 'windows
            #:label "Toggle tearing"
            #:cua "Mod+Shift+k"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleTearing")) ""))
   (binding 'magnifier
            #:group 'windows
            #:label "Toggle the magnifier"
            #:cua "Mod+Shift+m"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ToggleMagnify")) ""))
   (binding 'client-menu
            #:group 'windows
            #:label "Open the focused window's menu"
            #:cua "Alt+space"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ShowMenu") (menu "client-menu")) ""))
   (binding 'desktop-menu
            #:group 'windows
            #:label "Open the desktop menu"
            #:cua "Mod+Shift+slash"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "ShowMenu") (menu "root-menu")) ""))
   (binding 'reconfigure
            #:group 'windows
            #:label "Re-read the compositor's configuration"
            #:cua "Mod+r"
            #:sessions '(labwc)
            #:labwc '(action (@ (name "Reconfigure")) ""))
   ;; The geometry of a column is the tiling session's: a stacking compositor has
   ;; no column to be a tenth wider, and its windows are resized with the mouse or
   ;; with Alt+F8 rather than by a chord.
   (binding 'wider
            #:group 'windows
            #:label "Widen the window by a tenth"
            #:emacs "Mod+equal"
            #:sessions '(niri)
            #:niri "set-column-width \"+10%\"")
   (binding 'narrower
            #:group 'windows
            #:label "Narrow the window by a tenth"
            #:emacs "Mod+minus"
            #:sessions '(niri)
            #:niri "set-column-width \"-10%\"")
   (binding 'taller
            #:group 'windows
            #:label "Grow the window's height by a tenth"
            #:emacs "Mod+Shift+equal"
            #:sessions '(niri)
            #:niri "set-window-height \"+10%\"")
   (binding 'shorter
            #:group 'windows
            #:label "Shrink the window's height by a tenth"
            #:emacs "Mod+Shift+minus"
            #:sessions '(niri)
            #:niri "set-window-height \"-10%\"")

   ;; ---- Desktops and outputs ------------------------------------------------
   (binding 'workspace-next
            #:group 'workspaces
            #:label "Go to the next desktop"
            #:emacs "Mod+Page_Down"
            #:cua "Mod+Page_Down"
            #:niri "focus-workspace-down"
            #:labwc '(action (@ (name "GoToDesktop") (to "right") (wrap "yes"))
                             ""))
   (binding 'workspace-previous
            #:group 'workspaces
            #:label "Go to the previous desktop"
            #:emacs "Mod+Page_Up"
            #:cua "Mod+Page_Up"
            #:niri "focus-workspace-up"
            #:labwc '(action (@ (name "GoToDesktop") (to "left") (wrap "yes"))
                             ""))
   (binding 'move-to-workspace-next
            #:group 'workspaces
            #:label "Move the window to the next desktop"
            #:emacs "Mod+Shift+Page_Down"
            #:cua "Mod+Shift+Page_Down"
            #:niri "move-column-to-workspace-down"
            #:labwc '(action (@ (name "SendToDesktop") (to "right") (follow "yes")
                                (wrap "yes"))
                             ""))
   (binding 'move-to-workspace-previous
            #:group 'workspaces
            #:label "Move the window to the previous desktop"
            #:emacs "Mod+Shift+Page_Up"
            #:cua "Mod+Shift+Page_Up"
            #:niri "move-column-to-workspace-up"
            #:labwc '(action (@ (name "SendToDesktop") (to "left") (follow "yes")
                                (wrap "yes"))
                             ""))
   ;; The wheel with Mod is how a mouse reaches the desktops: no modifier and the
   ;; column, Mod and it is the desktop.  The cooldown is the difference between
   ;; one gesture and one desktop per notch, and it is Niri's own answer to the
   ;; same question - its default configuration binds these four chords the same
   ;; way.  LabWC binds no wheel, so these rows are the tiling session's.
   (binding 'workspace-next-mouse
            #:group 'workspaces
            #:label "Go to the next desktop with the wheel"
            #:emacs "Mod+WheelScrollDown"
            #:sessions '(niri)
            #:niri "focus-workspace-down"
            #:cooldown 150)
   (binding 'workspace-previous-mouse
            #:group 'workspaces
            #:label "Go to the previous desktop with the wheel"
            #:emacs "Mod+WheelScrollUp"
            #:sessions '(niri)
            #:niri "focus-workspace-up"
            #:cooldown 150)
   (binding 'move-to-workspace-next-mouse
            #:group 'workspaces
            #:label "Take the column to the next desktop with the wheel"
            #:emacs "Mod+Ctrl+WheelScrollDown"
            #:sessions '(niri)
            #:niri "move-column-to-workspace-down"
            #:cooldown 150)
   (binding 'move-to-workspace-previous-mouse
            #:group 'workspaces
            #:label "Take the column to the previous desktop with the wheel"
            #:emacs "Mod+Ctrl+WheelScrollUp"
            #:sessions '(niri)
            #:niri "move-column-to-workspace-up"
            #:cooldown 150)
   (binding 'overview
            #:group 'workspaces
            #:label "Toggle the workspace overview"
            #:emacs "Mod+Shift+O"
            #:sessions '(niri)
            #:niri "toggle-overview")
   (binding 'monitor-left
            #:group 'workspaces
            #:label "Focus the monitor to the left"
            #:emacs "Ctrl+Alt+Left"
            #:cua "Ctrl+Alt+Left"
            #:niri "focus-monitor-left"
            #:labwc '(action (@ (name "FocusOutput") (direction "left") (wrap "yes"))
                             ""))
   (binding 'monitor-right
            #:group 'workspaces
            #:label "Focus the monitor to the right"
            #:emacs "Ctrl+Alt+Right"
            #:cua "Ctrl+Alt+Right"
            #:niri "focus-monitor-right"
            #:labwc '(action (@ (name "FocusOutput") (direction "right") (wrap "yes"))
                             ""))
   (binding 'monitor-up
            #:group 'workspaces
            #:label "Focus the monitor above"
            #:emacs "Ctrl+Alt+Up"
            #:cua "Ctrl+Alt+Up"
            #:niri "focus-monitor-up"
            #:labwc '(action (@ (name "FocusOutput") (direction "up") (wrap "yes"))
                             ""))
   (binding 'monitor-down
            #:group 'workspaces
            #:label "Focus the monitor below"
            #:emacs "Ctrl+Alt+Down"
            #:cua "Ctrl+Alt+Down"
            #:niri "focus-monitor-down"
            #:labwc '(action (@ (name "FocusOutput") (direction "down") (wrap "yes"))
                             ""))
   (binding 'move-to-monitor-left
            #:group 'workspaces
            #:label "Move the window to the monitor on the left"
            #:emacs "Ctrl+Alt+Shift+Left"
            #:cua "Ctrl+Alt+Shift+Left"
            #:niri "move-column-to-monitor-left"
            #:labwc '(action (@ (name "MoveToOutput") (direction "left") (wrap "yes"))
                             ""))
   (binding 'move-to-monitor-right
            #:group 'workspaces
            #:label "Move the window to the monitor on the right"
            #:emacs "Ctrl+Alt+Shift+Right"
            #:cua "Ctrl+Alt+Shift+Right"
            #:niri "move-column-to-monitor-right"
            #:labwc '(action (@ (name "MoveToOutput") (direction "right") (wrap "yes"))
                             ""))
   (binding 'move-to-monitor-up
            #:group 'workspaces
            #:label "Move the window to the monitor above"
            #:emacs "Ctrl+Alt+Shift+Up"
            #:cua "Ctrl+Alt+Shift+Up"
            #:niri "move-column-to-monitor-up"
            #:labwc '(action (@ (name "MoveToOutput") (direction "up") (wrap "yes"))
                             ""))
   (binding 'move-to-monitor-down
            #:group 'workspaces
            #:label "Move the window to the monitor below"
            #:emacs "Ctrl+Alt+Shift+Down"
            #:cua "Ctrl+Alt+Shift+Down"
            #:niri "move-column-to-monitor-down"
            #:labwc '(action (@ (name "MoveToOutput") (direction "down") (wrap "yes"))
                             ""))
   ;; A desktop is a number in both sessions.  Niri's workspaces are made as they
   ;; are needed, so the number is this table's own order rather than something the
   ;; compositor declares - but it is the same order the floating session's four
   ;; desktops are, which is what makes Mod+4 the fourth desktop in either session.
   (binding 'desktop-one
            #:group 'workspaces
            #:label "Go to the first desktop"
            #:emacs "Mod+1"
            #:cua "Mod+1"
            #:niri "focus-workspace 1"
            #:labwc '(action (@ (name "GoToDesktop") (to "1")) ""))
   (binding 'desktop-two
            #:group 'workspaces
            #:label "Go to the second desktop"
            #:emacs "Mod+2"
            #:cua "Mod+2"
            #:niri "focus-workspace 2"
            #:labwc '(action (@ (name "GoToDesktop") (to "2")) ""))
   (binding 'desktop-three
            #:group 'workspaces
            #:label "Go to the third desktop"
            #:emacs "Mod+3"
            #:cua "Mod+3"
            #:niri "focus-workspace 3"
            #:labwc '(action (@ (name "GoToDesktop") (to "3")) ""))
   (binding 'desktop-four
            #:group 'workspaces
            #:label "Go to the fourth desktop"
            #:emacs "Mod+4"
            #:cua "Mod+4"
            #:niri "focus-workspace 4"
            #:labwc '(action (@ (name "GoToDesktop") (to "4")) ""))
   (binding 'move-to-desktop-one
            #:group 'workspaces
            #:label "Move the window to the first desktop"
            #:emacs "Mod+Shift+1"
            #:cua "Mod+Shift+1"
            #:niri "move-column-to-workspace 1"
            #:labwc '(action (@ (name "SendToDesktop") (to "1") (follow "yes")) ""))
   (binding 'move-to-desktop-two
            #:group 'workspaces
            #:label "Move the window to the second desktop"
            #:emacs "Mod+Shift+2"
            #:cua "Mod+Shift+2"
            #:niri "move-column-to-workspace 2"
            #:labwc '(action (@ (name "SendToDesktop") (to "2") (follow "yes")) ""))
   (binding 'move-to-desktop-three
            #:group 'workspaces
            #:label "Move the window to the third desktop"
            #:emacs "Mod+Shift+3"
            #:cua "Mod+Shift+3"
            #:niri "move-column-to-workspace 3"
            #:labwc '(action (@ (name "SendToDesktop") (to "3") (follow "yes")) ""))
   (binding 'move-to-desktop-four
            #:group 'workspaces
            #:label "Move the window to the fourth desktop"
            #:emacs "Mod+Shift+4"
            #:cua "Mod+Shift+4"
            #:niri "move-column-to-workspace 4"
            #:labwc '(action (@ (name "SendToDesktop") (to "4") (follow "yes")) ""))

   ;; ---- Movement: the tiling session's own --------------------------------
   (binding 'focus-down
            #:group 'layout
            #:label "Focus the window below"
            #:emacs "Mod+n"
            #:sessions '(niri)
            #:niri "focus-window-down")
   (binding 'focus-up
            #:group 'layout
            #:label "Focus the window above"
            #:emacs "Mod+p"
            #:sessions '(niri)
            #:niri "focus-window-up")
   (binding 'focus-right
            #:group 'layout
            #:label "Focus the column to the right"
            #:emacs "Mod+f"
            #:sessions '(niri)
            #:niri "focus-column-right")
   (binding 'focus-left
            #:group 'layout
            #:label "Focus the column to the left"
            #:emacs "Mod+b"
            #:sessions '(niri)
            #:niri "focus-column-left")
   ;; n, p, f and b walk one step, which is one chord per column; comma and period
   ;; are the two ends of the row, the way M-< and M-> are the ends of a buffer.
   (binding 'focus-first-column
            #:group 'layout
            #:label "Focus the first column"
            #:emacs "Mod+Shift+comma"
            #:sessions '(niri)
            #:niri "focus-column-first")
   (binding 'focus-last-column
            #:group 'layout
            #:label "Focus the last column"
            #:emacs "Mod+Shift+period"
            #:sessions '(niri)
            #:niri "focus-column-last")
   (binding 'move-window-down
            #:group 'layout
            #:label "Move the window down"
            #:emacs "Mod+Alt+n"
            #:sessions '(niri)
            #:niri "move-window-down")
   (binding 'move-window-up
            #:group 'layout
            #:label "Move the window up"
            #:emacs "Mod+Alt+p"
            #:sessions '(niri)
            #:niri "move-window-up")
   (binding 'move-window-right
            #:group 'layout
            #:label "Move the column right"
            #:emacs "Mod+Alt+f"
            #:sessions '(niri)
            #:niri "move-column-right")
   (binding 'move-window-left
            #:group 'layout
            #:label "Move the column left"
            #:emacs "Mod+Alt+b"
            #:sessions '(niri)
            #:niri "move-column-left")
   ;; Sideways the wheel walks the row of columns, and with Ctrl it carries the
   ;; one in front of you: the same two verbs as Mod+f/b and Mod+Alt+f/b, on the
   ;; hand that is already on the mouse.
   (binding 'focus-right-mouse
            #:group 'layout
            #:label "Focus the column to the right with the wheel"
            #:emacs "Mod+WheelScrollRight"
            #:sessions '(niri)
            #:niri "focus-column-right")
   (binding 'focus-left-mouse
            #:group 'layout
            #:label "Focus the column to the left with the wheel"
            #:emacs "Mod+WheelScrollLeft"
            #:sessions '(niri)
            #:niri "focus-column-left")
   (binding 'move-window-right-mouse
            #:group 'layout
            #:label "Move the column right with the wheel"
            #:emacs "Mod+Ctrl+WheelScrollRight"
            #:sessions '(niri)
            #:niri "move-column-right")
   (binding 'move-window-left-mouse
            #:group 'layout
            #:label "Move the column left with the wheel"
            #:emacs "Mod+Ctrl+WheelScrollLeft"
            #:sessions '(niri)
            #:niri "move-column-left")
   ;; The same two keys with Alt: the focus stays where it is and the column goes.
   (binding 'move-first-column
            #:group 'layout
            #:label "Move the column to the first place"
            #:emacs "Mod+Alt+comma"
            #:sessions '(niri)
            #:niri "move-column-to-first")
   (binding 'move-last-column
            #:group 'layout
            #:label "Move the column to the last place"
            #:emacs "Mod+Alt+period"
            #:sessions '(niri)
            #:niri "move-column-to-last")
   (binding 'maximize-column
            #:group 'layout
            #:label "Maximize the column's width"
            #:emacs "Mod+m"
            #:sessions '(niri)
            #:niri "maximize-column")
   (binding 'center-column
            #:group 'layout
            #:label "Center the column"
            #:emacs "Mod+c"
            #:sessions '(niri)
            #:niri "center-column")
   (binding 'cycle-width
            #:group 'layout
            #:label "Cycle the column's width presets"
            #:emacs "Mod+r"
            #:sessions '(niri)
            #:niri "switch-preset-column-width")
   (binding 'float
            #:group 'layout
            #:label "Toggle the window's floating"
            #:emacs "Mod+Shift+space"
            #:sessions '(niri)
            #:niri "toggle-window-floating")
   (binding 'consume
            #:group 'layout
            #:label "Pull the next window into the column"
            #:emacs "Mod+comma"
            #:sessions '(niri)
            #:niri "consume-window-into-column")
   (binding 'expel
            #:group 'layout
            #:label "Push the window out of the column"
            #:emacs "Mod+period"
            #:sessions '(niri)
            #:niri "expel-window-from-column")

   ;; ---- Capture -------------------------------------------------------------
   (binding 'capture-menu
            #:group 'capture
            #:label "Choose what to capture: a screenshot, a GIF or a video"
            #:emacs "Mod+a"
            #:cua "Mod+a"
            #:run "heks-capture choose")
   (binding 'capture-region
            #:group 'capture
            #:label "Screenshot a region"
            #:emacs "Mod+s"
            #:cua "Mod+s"
            #:run "heks-capture shot region")
   (binding 'capture-output
            #:group 'capture
            #:label "Screenshot the active monitor"
            #:emacs "Mod+Shift+S"
            #:cua "Mod+Shift+s"
            #:run "heks-capture shot output")
   (binding 'capture-window
            #:group 'capture
            #:label "Screenshot the focused window"
            #:emacs "Ctrl+Alt+s"
            #:cua "Ctrl+Alt+s"
            #:run "heks-capture shot window")
   (binding 'capture-annotate
            #:group 'capture
            #:label "Annotate the newest screenshot"
            #:emacs "Mod+x"
            #:cua "Mod+x"
            #:run "heks-capture annotate")
   (binding 'capture-studio
            #:group 'capture
            #:label "Open the screenshot and GIF editor menu"
            #:emacs "Mod+Shift+X"
            #:cua "Mod+Shift+x"
            #:run "heks-capture studio")
   (binding 'capture-gif
            #:group 'capture
            #:label "Record a region as a GIF"
            #:emacs "Mod+Shift+G"
            #:cua "Mod+Shift+g"
            #:run "heks-capture gif region")
   (binding 'capture-gif-low
            #:group 'capture
            #:label "Record a small region as a GIF"
            #:emacs "Mod+Alt+g"
            #:cua "Mod+Alt+g"
            #:run "heks-capture gif region --low")
   (binding 'capture-video
            #:group 'capture
            #:label "Record the screen as a video"
            #:emacs "Mod+Shift+R"
            #:cua "Mod+Shift+r"
            #:run "heks-capture video output")
   (binding 'capture-video-region
            #:group 'capture
            #:label "Record a region as a video"
            #:emacs "Mod+Alt+r"
            #:cua "Mod+Alt+r"
            #:run "heks-capture video region")

   ;; ---- The overlays --------------------------------------------------------
   ;; AugaLens's three one-shot verbs.  Its key HUD and its volume card are the
   ;; daemon the session starts, so they need no key: these are the three a
   ;; person asks for and the program leaves when the surface is gone.
   (binding 'lens
            #:group 'overlays
            #:label "Put a magnifying lens on the pointer"
            #:emacs "Mod+Shift+L"
            #:cua "Mod+Shift+l"
            #:run "auga-lens --lens")
   (binding 'zoom
            #:group 'overlays
            #:label "Zoom the whole screen around the pointer"
            #:emacs "Mod+Shift+Z"
            #:cua "Mod+Shift+z"
            #:run "auga-lens --zoom")
   ;; The picker yanks the colour under the pointer to the clipboard, which is
   ;; what `Mod+y' does to text in this session: the same verb, one pixel big.
   (binding 'colour-picker
            #:group 'overlays
            #:label "Pick the colour under the pointer"
            #:emacs "Mod+Shift+Y"
            #:cua "Mod+Shift+y"
            #:run "auga-lens --pick")

   ;; ---- Sound, light and the player ----------------------------------------
   (binding 'volume-up
            #:group 'media
            #:label "Turn the volume up by five percent"
            #:emacs "XF86AudioRaiseVolume"
            #:cua "XF86AudioRaiseVolume"
            #:locked? #t
            #:run "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%+")
   (binding 'volume-down
            #:group 'media
            #:label "Turn the volume down by five percent"
            #:emacs "XF86AudioLowerVolume"
            #:cua "XF86AudioLowerVolume"
            #:locked? #t
            #:run "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-")
   (binding 'mute
            #:group 'media
            #:label "Mute or unmute the sound"
            #:emacs "XF86AudioMute"
            #:cua "XF86AudioMute"
            #:locked? #t
            #:run "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle")
   (binding 'play-pause
            #:group 'media
            #:label "Play or pause the player"
            #:emacs "XF86AudioPlay"
            #:cua "XF86AudioPlay"
            #:locked? #t
            #:run "playerctl play-pause")
   (binding 'player-stop
            #:group 'media
            #:label "Stop the player"
            #:emacs "XF86AudioStop"
            #:cua "XF86AudioStop"
            #:locked? #t
            #:run "playerctl stop")
   (binding 'player-previous
            #:group 'media
            #:label "The previous track"
            #:emacs "XF86AudioPrev"
            #:cua "XF86AudioPrev"
            #:locked? #t
            #:run "playerctl previous")
   (binding 'player-next
            #:group 'media
            #:label "The next track"
            #:emacs "XF86AudioNext"
            #:cua "XF86AudioNext"
            #:locked? #t
            #:run "playerctl next")
   (binding 'brightness-up
            #:group 'media
            #:label "Brighten the screen by five percent"
            #:emacs "XF86MonBrightnessUp"
            #:cua "XF86MonBrightnessUp"
            #:locked? #t
            #:run "brightnessctl set +5%")
   (binding 'brightness-down
            #:group 'media
            #:label "Dim the screen by five percent"
            #:emacs "XF86MonBrightnessDown"
            #:cua "XF86MonBrightnessDown"
            #:locked? #t
            #:run "brightnessctl set 5%-")

   ;; ---- The session ---------------------------------------------------------
   (binding 'lock
            #:group 'system
            #:label "Lock the session"
            #:emacs "Mod+l"
            #:cua "Mod+l"
            #:run (session-lock-command))
   (binding 'quit
            #:group 'system
            #:label "Leave the session"
            #:emacs "Mod+Shift+Q"
            #:emacs-also '("Ctrl+Alt+Delete")
            #:cua "Mod+Shift+q"
            #:niri "quit"
            #:labwc '(action (@ (name "Exit")) ""))
   (binding 'cheat-sheet
            #:group 'system
            #:label "Show the keys this session binds"
            #:emacs "Mod+question"
            #:emacs-also '("Mod+Shift+slash")
            #:sessions '(niri)
            #:niri "show-hotkey-overlay")
   (binding 'inhibit-shortcuts
            #:group 'system
            #:label "Let the focused window take the keyboard"
            #:emacs "Ctrl+Alt+Escape"
            #:cua "Mod+Escape"
            #:inhibiting? #f
            #:niri "toggle-keyboard-shortcuts-inhibit"
            #:labwc '(action (@ (name "ToggleKeybinds")) ""))
   (binding 'restart-shell
            #:group 'system
            #:label "Restart the desktop's own programs"
            #:emacs "Mod+Ctrl+w"
            #:cua "Mod+Ctrl+w"
            ;; A program in both sessions, and a different one: the floating
            ;; session's bar is started with the file that keeps its window list,
            ;; and the restart brings it back with that file.
            #:niri (cons 'run (desktop-restart-command))
            #:labwc (desktop-restart-command
                     #:bar-config (balkr-stacking-config-filename)))
   (binding 'restart-emacs
            #:group 'system
            #:label "Restart the Emacs daemon"
            #:emacs "Mod+Ctrl+e"
            #:cua "Mod+Ctrl+e"
            #:run (emacs-daemon-restart-command))
   ;; The welcome screen is a session's own greeting, and a greeting that can
   ;; only be seen once is a page nobody finds again.  The chord shows it now,
   ;; dismissed or not, which is the one thing the session's startup cannot do:
   ;; `heill --reset' brings it back for every login, this one for a minute.
   ;; `Mod+h' rather than a shifted key: the card is the help screen, and the
   ;; shifted `Mod+Shift+h' is labwc's shade, which is a window, not this.
   (binding 'welcome
            #:group 'system
            #:label "Show the welcome screen"
            #:emacs "Mod+h"
            #:cua "Mod+h"
            #:run (welcome-show-command))))

;;; ====== Reading the table ======

(define (keybinding-chords keybinding layout)
  "Return the chords @var{layout} gives @var{keybinding}, in the order they read.

The first is the layout's own choice; the ones after it are the second chords a
hand already knows."
  (let ((main (case layout
                [(emacs) (keybinding-emacs keybinding)]
                [(cua) (keybinding-cua keybinding)]
                [else (error "keybinding-chords: unknown layout:" layout)]))
        (also (case layout
                [(emacs) (keybinding-emacs-also keybinding)]
                [(cua) (keybinding-cua-also keybinding)]
                [else '()])))
    (if main (cons main also) '())))

(define (keybinding-chord keybinding layout)
  "Return the chord @var{layout} gives @var{keybinding}, or @code{#f}."
  (let ((chords (keybinding-chords keybinding layout)))
    (and (pair? chords) (car chords))))

(define (keybinding-action keybinding session)
  "Return what @var{session} runs for @var{keybinding}: @code{(run . PROGRAM)}
or @code{(action . WHAT)}.

A session's own field wins over the shared command, because that is what it is
for.  What it holds decides what it is: @code{(run . COMMAND)} is a program, a
string in the floating session is one too - a labwc binding that is not an action
element is an @code{Execute} - and anything else is the compositor's own action."
  (let ((specific (case session
                    [(niri) (keybinding-niri keybinding)]
                    [(labwc) (keybinding-labwc keybinding)]
                    [else #f]))
        (run (keybinding-run keybinding)))
    (cond
      [(not specific) (and run (cons 'run run))]
      [(and (pair? specific) (eq? (car specific) 'run)) specific]
      [(and (eq? session 'labwc) (string? specific)) (cons 'run specific)]
      [else (cons 'action specific)])))

(define (keybindings-for session)
  "Return the rows @var{session} binds, as alists.

Each row is @code{((id . SYMBOL) (group . SYMBOL) (label . STRING) (chord .
STRING) (action . PAIR) (locked? . BOOLEAN) (inhibiting? . BOOLEAN))}, where the
chord is written in the notation of the session's layout and the action is
@code{(run . PROGRAM)} for a program or @code{(action . WHAT)} for what only this
compositor can do.  A binding the session does not carry is not in the list, and
neither is a binding whose layout gave it no chord - which is what makes a
Niri-only verb stay out of the floating session without a filter of its own."
  (let ((layout (keybinding-layout session)))
    (append-map
     (lambda (keybinding)
       (if (memq session (keybinding-sessions keybinding))
         (let ((action (keybinding-action keybinding session)))
           (map (lambda (chord)
                  (list (cons 'id (keybinding-id keybinding))
                        (cons 'group (keybinding-group keybinding))
                        (cons 'label (keybinding-label keybinding))
                        (cons 'chord chord)
                        (cons 'action action)
                        (cons 'locked? (keybinding-locked? keybinding))
                        (cons 'inhibiting? (keybinding-inhibiting? keybinding))
                        (cons 'cooldown (keybinding-cooldown keybinding))))
                (keybinding-chords keybinding layout)))
         '()))
     keybindings)))

;;; ====== What the compositors can be asked to do ======
;;
;; A chord is half a binding; the other half is a name the compositor has to know.
;; Neither session refuses politely: Niri fails `niri validate` and keeps the
;; running configuration, and LabWC logs an unknown action and binds nothing, so a
;; misspelt verb is a key that does nothing on the machine it was installed on and
;; looks correct in the tree.  The two lists below are the vocabularies, so the
;; same mistake is a finding in the commit that writes it.
;;
;; Both were taken from the compositors themselves rather than from the table:
;; every name here is one `niri validate` accepted from Niri 26.04, and the LabWC
;; names are the actions in labwc-actions(5) of LabWC 0.20.  A version that adds
;; an action is a line added here, which is the one place that says what this tree
;; is allowed to ask for.
(define niri-actions
  '("center-column" "center-window" "close-window"
    "consume-or-expel-window-left" "consume-or-expel-window-right"
    "consume-window-into-column" "do-screen-transition"
    "expand-column-to-available-width" "expel-window-from-column"
    "focus-column-first" "focus-column-last" "focus-column-left"
    "focus-column-or-monitor-left" "focus-column-or-monitor-right"
    "focus-column-right" "focus-monitor-down" "focus-monitor-left"
    "focus-monitor-next" "focus-monitor-previous" "focus-monitor-right"
    "focus-monitor-up" "focus-window-bottom" "focus-window-down"
    "focus-window-previous" "focus-window-top" "focus-window-up"
    "focus-workspace" "focus-workspace-down" "focus-workspace-previous"
    "focus-workspace-up" "fullscreen-window" "maximize-column"
    "move-column-left" "move-column-right" "move-column-to-first"
    "move-column-to-last" "move-column-to-monitor-down"
    "move-column-to-monitor-left" "move-column-to-monitor-next"
    "move-column-to-monitor-previous" "move-column-to-monitor-right"
    "move-column-to-monitor-up" "move-column-to-workspace"
    "move-column-to-workspace-down" "move-column-to-workspace-up"
    "move-window-down" "move-window-to-floating" "move-window-to-tiling"
    "move-window-to-workspace-down" "move-window-up"
    "move-workspace-to-monitor-down" "move-workspace-to-monitor-left"
    "move-workspace-to-monitor-next" "move-workspace-to-monitor-previous"
    "move-workspace-to-monitor-right" "move-workspace-to-monitor-up"
    "power-off-monitors" "quit" "reset-window-height" "screenshot"
    "screenshot-screen" "screenshot-window" "set-column-width"
    "set-window-height" "set-window-width" "show-hotkey-overlay" "spawn"
    "spawn-sh" "swap-window-left" "swap-window-right"
    "switch-preset-column-width" "switch-preset-column-width-back"
    "switch-preset-window-height" "switch-preset-window-height-back"
    "toggle-column-tabbed-display" "toggle-debug-tint"
    "toggle-keyboard-shortcuts-inhibit" "toggle-overview"
    "toggle-window-floating" "toggle-window-rule-opacity"
    "toggle-windowed-fullscreen"))

(define labwc-actions
  '("AutoPlace" "Close" "DebugToggleKeyStateIndicator"
    "DisableScrollWheelEmulation" "DisableTabletMouseEmulation"
    "EnableScrollWheelEmulation" "EnableTabletMouseEmulation" "Execute" "Exit"
    "FitToOutput" "Focus" "FocusOutput" "ForEach" "GoToDesktop" "GrowToEdge"
    "HideCursor" "Iconify" "If" "Kill" "Lower" "Maximize" "Move" "MoveRelative"
    "MoveTo" "MoveToCursor" "MoveToEdge" "MoveToOutput" "NextWindow"
    "NextWindowImmediate" "None" "PreviousWindow" "PreviousWindowImmediate"
    "Raise" "Reconfigure" "Resize" "ResizeRelative" "ResizeTo" "SendToDesktop"
    "SetDecorations" "Shade" "ShowMenu" "ShrinkToEdge" "SnapToEdge"
    "SnapToRegion" "ToggleAlwaysOnBottom" "ToggleAlwaysOnTop" "ToggleDecorations"
    "ToggleFullscreen" "ToggleKeybinds" "ToggleMagnify" "ToggleMaximize"
    "ToggleOmnipresent" "ToggleScrollWheelEmulation" "ToggleShade"
    "ToggleShowDesktop" "ToggleSnapToEdge" "ToggleSnapToRegion"
    "ToggleTabletMouseEmulation" "ToggleTearing" "UnMaximize" "UnSnap" "Unfocus"
    "Unshade" "VirtualOutputAdd" "VirtualOutputRemove" "WarpCursor" "ZoomIn"
    "ZoomOut"))

(define (niri-action-name action)
  "Return the name of the Niri action @var{action}, or @code{#f}.

An action is its name and its arguments - @code{set-column-width \"+10%\"},
@code{focus-workspace 2} - so the name is what precedes the first space."
  (and (string? action)
    (not (string-null? action))
    (car (string-split action #\space))))

(define (labwc-action-name action)
  "Return the name of the LabWC action element @var{action}, or @code{#f}.

A LabWC action is SXML - @code{(action (@@ (name \"SnapToEdge\")
(direction \"left\")) \"\")} - because the serializer is what escapes it, so the
name is an attribute of the element rather than its first word."
  (let ((attributes (and (pair? action)
                      (eq? (car action) 'action)
                      (find (lambda (part)
                              (and (pair? part) (eq? (car part) '@)))
                            (cdr action)))))
    (and attributes
      (let ((name (assq 'name (cdr attributes))))
        (and name (cadr name))))))

(define (action-name session action)
  "Return the name @var{session} has to know for @var{action}, or @code{#f}."
  (if (eq? session 'niri)
    (niri-action-name action)
    (labwc-action-name action)))

(define (action-vocabulary session)
  "Return the action names @var{session} answers to."
  (if (eq? session 'niri) niri-actions labwc-actions))

;;; ====== What the table has to be ======

(define (duplicate-id-problems)
  "Return a sentence for every id the table uses twice."
  (let loop ((rest keybindings) (seen '()) (problems '()))
    (if (null? rest)
      (reverse problems)
      (let ((id (keybinding-id (car rest))))
        (loop (cdr rest)
              (cons id seen)
              (if (memq id seen)
                (cons (format #f "~a: the id is used twice" id) problems)
                problems))))))

(define (chord-reading-problems keybinding session layout)
  "Return a sentence for every chord @var{layout} gives @var{keybinding} that
cannot be read, in @var{session}."
  (filter-map (lambda (chord)
                (if (or (not (string? chord))
                      (string-null? chord)
                      (any string-null? (chord-parts chord)))
                  (format #f "~a: ~a, the ~a chord, is not a chord this table can read"
                          (keybinding-id keybinding) session chord)
                  #f))
              (keybinding-chords keybinding layout)))

(define (chord-order-problems keybinding session layout)
  "Return a sentence for every chord @var{keybinding} writes out of order.

A chord is printed as the table writes it and rendered in the compositor's own
order, so @code{Shift+Mod+k} would print one chord and bind another.  The order
is the one the four modifiers are named in: Mod, Ctrl, Alt, Shift."
  (filter-map (lambda (chord)
                (let* ((modifiers (map canonical-modifier (chord-modifiers chord)))
                       (sorted (sort modifiers
                                     (lambda (a b) (< (modifier-rank a)
                                                      (modifier-rank b))))))
                  (and (not (equal? modifiers sorted))
                    (format #f "~a: ~a writes its modifiers in another order; the table's is ~a"
                            (keybinding-id keybinding) chord (string-join sorted "+")))))
              (keybinding-chords keybinding layout)))

(define (repeated-chord-problems keybinding session layout)
  "Return a sentence for every chord @var{layout} gives @var{keybinding} twice.

The second chord of a binding is a hand's own habit kept beside the layout's
choice; keeping the choice twice is a habit that was never one."
  (let ((chords (keybinding-chords keybinding layout)))
    (filter-map (lambda (chord)
                  (and (> (count (lambda (other) (equal? chord other)) chords) 1)
                    (format #f "~a: ~a keeps ~a twice in the ~a layout"
                            (keybinding-id keybinding) session chord layout)))
                (delete-duplicates chords))))

(define (action-problems keybinding session action)
  "Return a sentence for every way @var{action} asks @var{session} for nothing.

A command has to be a command, and an action has to be one of the names the
compositor answers to: a verb it does not have is a binding that is silently
nothing on the machine it was installed on."
  (let ((id (keybinding-id keybinding)))
    (case (car action)
      [(run)
       (if (and (string? (cdr action)) (not (string-null? (cdr action))))
         '()
         (list (format #f "~a: ~a has no command to run" id session)))]
      [(action)
       (let ((name (action-name session (cdr action))))
         (cond
           [(not name)
            (list (format #f "~a: ~a's action is not a ~a action" id session session))]
           [(not (member name (action-vocabulary session)))
            (list (format #f "~a: ~a has no action called ~a" id session name))]
           [else '()]))]
      [else
        (list (format #f "~a: ~a does not know how to run ~a" id session action))])))

(define (session-problems keybinding session)
  "Return what @var{session} is missing for @var{keybinding}, or what it has twice."
  (let ((id (keybinding-id keybinding))
        (layout (keybinding-layout session))
        (chords (keybinding-chords keybinding (keybinding-layout session))))
    (append
     ;; A chord in a session the binding says it is not in is a key nobody reads.
     (if (memq session (keybinding-sessions keybinding))
       '()
       (if (null? chords)
         '()
         (list (format #f "~a: ~a does not bind it, yet the table gives it a ~a chord"
                       id session layout))))
     ;; A session it does name has to have both halves: a chord and an action.
     (if (memq session (keybinding-sessions keybinding))
       (let ((action (keybinding-action keybinding session)))
         (append
          (if (null? chords)
            (list (format #f "~a: ~a binds it but its layout gives it no chord"
                          id session))
            '())
          (if action
            (action-problems keybinding session action)
            (list (format #f "~a: ~a has no action to run" id session)))
          (chord-reading-problems keybinding session layout)
          (chord-order-problems keybinding session layout)
          (repeated-chord-problems keybinding session layout)))
       '()))))

(define (unreachable-command-problems keybinding)
  "Return a sentence for every session that names an action the shared command loses to.

@code{run} is what both sessions launch; a session field is for a command that has
to differ there.  A binding that writes both is a command the table promises and
one session quietly drops, which is the kind of promise this table exists to stop
making."
  (let ((id (keybinding-id keybinding))
        (run (keybinding-run keybinding)))
    (filter-map (lambda (session)
                  (and run
                    (case session
                      [(niri) (keybinding-niri keybinding)]
                      [(labwc) (keybinding-labwc keybinding)]
                      [else #f])
                    (format #f
                            "~a: ~a names its own action, so the shared command ~s never runs"
                            id session run)))
                '(niri labwc))))

(define (keybinding-problems-of keybinding)
  "Return every way @var{keybinding} contradicts the schema."
  (let ((id (keybinding-id keybinding))
        (label (keybinding-label keybinding))
        (group (keybinding-group keybinding))
        (sessions (keybinding-sessions keybinding)))
    (append
     (if (keybinding-group-label group)
       '()
       (list (format #f "~a: no group is called ~a" id group)))
     (if (or (not (string? label)) (string-null? label))
       (list (format #f "~a: a binding with no label" id))
       '())
     (if (null? sessions)
       (list (format #f "~a: no session binds it" id))
       '())
     (append-map (lambda (session)
                   (if (memq session '(niri labwc))
                     (session-problems keybinding session)
                     (list (format #f "~a: ~a is not a session" id session))))
                 sessions)
     (append-map (lambda (session)
                   (if (memq session sessions)
                     '()
                     (session-problems keybinding session)))
                 '(niri labwc))
     (unreachable-command-problems keybinding))))

(define (chord-collision-problems session)
  "Return a sentence for every chord @var{session} binds twice."
  (let loop ((rows (keybindings-for session)) (seen '()) (problems '()))
    (if (null? rows)
      (reverse problems)
      (let* ((row (car rows))
             (chord (assoc-ref row 'chord))
             (id (assoc-ref row 'id))
             (same (filter (lambda (other)
                             (equal? chord (assoc-ref other 'chord)))
                           seen)))
        (loop (cdr rows)
              (cons row seen)
              (if (null? same)
                problems
                (cons (format #f "~a: ~a is bound twice (also by ~a)"
                              id (chord-label chord)
                              (assoc-ref (car same) 'id))
                      problems)))))))

(define (keybinding-problems)
  "Return every way the table contradicts itself, one sentence each.

The checks are the ones a person editing the table forgets: a chord bound twice
in one session (the second one never fires), a binding whose session has no chord
for it (the verb is unreachable), a chord in a session the binding says it is not
in (a key nobody reads), a chord written in another modifier order (the page and
the compositor then print two chords), the same chord kept twice under one layout,
an action the compositor does not have, a shared command a session's own action
makes unreachable, a group the manual has no heading for, an empty label, a
repeated id.  An empty answer is the only good one, and the spec says so."
  (append (duplicate-id-problems)
          (append-map keybinding-problems-of keybindings)
          (append-map chord-collision-problems '(niri labwc))))

;;; ====== The page ======

(define (keybinding-section session group)
  "Return the bindings of @var{group} that @var{session} binds.

Each entry is @code{(ID LABEL CHORDS)}: the binding's name, the sentence the
compositor's hotkey overlay shows, and every chord the session's layout gives it -
the layout's own first, then the habits it kept."
  (filter-map (lambda (keybinding)
                (and (eq? group (keybinding-group keybinding))
                  (memq session (keybinding-sessions keybinding))
                  (let ((chords (keybinding-chords keybinding
                                                   (keybinding-layout session))))
                    (and (pair? chords)
                      (list (keybinding-id keybinding)
                            (keybinding-label keybinding)
                            chords)))))
              keybindings))

(define (keybindings-org)
  "Return the whole keybinding reference as an Org document.

The page is written from the table rather than beside it, so a chord that exists
here exists in the manual and in the session: the two tables it prints are the
tables the compositors were rendered from, grouped the way the table groups them,
and the sentence beside each chord is the one the compositor's hotkey overlay
shows."
  (call-with-output-string
    (lambda (port)
      (display "#+title: Keybindings
#+author: Josep Bigorra
#+email: jjbigorra@gmail.com
#+options: toc:nil num:nil
#+language: en

[[file:../README.org][← Back to the README]]

Generated by ~maak docs-keybindings~ from ~src/heks-linux/keybindings.scm~, do
not edit by hand.  Every key the desktop binds is one row of that table, with the
chord each session's layout gives it and the sentence the compositor's own
hotkey overlay shows; ~heks-surfaces --keys~ prints the same chords beside the
surface each one reaches.

* Two layouts, one desktop

The same verbs, remembered two ways.  The tiling session wears the *Emacs*
layout, because its people live in Emacs; the floating session wears the *CUA*
layout, because a window that behaves like a window of the nineties should be
told so with its keys.  A verb a session cannot have - a tiling column, a
snapping edge - is simply not bound there, and the table says which sessions
carry what.

" port)
      (for-each
       (lambda (session)
         (format port "* ~a~%~%~a~%~%"
                 (if (eq? session 'niri)
                   "The tiling session, in the Emacs layout"
                   "The floating session, in the CUA layout")
                 (keybinding-layout-description session))
         ;; The rules come before the tables: a chord is looked up once, a rule is
         ;; what a hand uses when the page is closed.
         (format port "How to remember it:~%~%")
         (for-each (lambda (rule)
                     (format port "- *~a* ~a~%" (car rule) (cadr rule)))
                   (keybinding-layout-mnemonics session))
         (format port "~%")
         (for-each
          (lambda (group)
            (let ((rows (keybinding-section session (car group))))
              (when (pair? rows)
                (format port "** ~a~%~%~a~%~%| Key | Does |~%|-----+------|~%"
                        (keybinding-group-label (car group))
                        (keybinding-group-description (car group)))
                (for-each (lambda (row)
                            (format port "| ~a | ~a |~%"
                                    (string-join
                                     (map chord-org-label (list-ref row 2))
                                     ", ")
                                    (list-ref row 1)))
                          rows)
                (format port "~%"))))
          keybinding-groups))
       '(niri labwc))
      (display "* How a chord is written

~Mod~ is the session's own modifier key - Super in a session - and the other
modifiers are ~Ctrl~, ~Alt~ and ~Shift~, in that order.  A key is named the way
XKB names it (~Page_Down~, ~Left~, ~space~) and printed here the way it is typed,
so ~Mod+slash~ is ~Mod+~ and ~Mod+question~ is ~Mod+Shift+~.  A second chord
beside the first is a hand's own habit kept on purpose: both do the same thing.

The table is checked rather than trusted: a chord bound twice in one session, a
verb a session has no chord for, a chord in a session that does not bind it, a
chord written in the wrong order, a command that a session's own action makes
unreachable, an action the compositor does not have, a group with no heading and
a repeated id are all findings of ~keybinding-problems~, which the spec runs on
every commit.  The two lists of actions behind that last check were read off the
compositors themselves - ~niri validate~ on Niri 26.04, labwc-actions(5) on LabWC
0.20 - because an action the compositor does not know is a key that is bound,
looks right in the tree, and does nothing on the machine." port))))

(define* (write-keybindings-doc #:key (path "docs/keybindings.org"))
  "Write the keybinding reference to @var{path}."
  (call-with-output-file path
                         (lambda (port)
                           (display (keybindings-org) port)))
  path)

;;; keybindings.scm ends here
