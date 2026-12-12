;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux agents): the one table the assistant is declared
;; in, the menu the key opens, and the flag the `ai' wrapper used to pass by
;; hand.
;;
;; The menu was a rendered Bash script, so the cases ran it and asserted what it
;; printed.  Now the rows and the argument vector are the module's, so a case
;; asks them directly - and the runs are kept for the part a function cannot
;; answer: which terminal a chat is opened in, which work tree it is opened in,
;; and what a menu somebody closed does.
;;
;; The break these catch is a table written down once and a menu that disagrees
;; with it: every case declares its own agents, so a row that stopped being the
;; record's is red.

;;; Code:

(define-module (veritas unit agents-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux agents)
  #:use-module (heks-linux keybindings)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (declaration name label command config workspace?)
  "Return the Scheme that declares one agent called @var{name}."
  (format #f "(ai-agent '~a #:label ~s #:command ~s #:config-file ~s~a)"
          name
          label
          command
          config
          (if workspace? " #:workspace? #t" "")))

(define (agent-driver machine declarations terminal)
  "Return the program that runs the agent menu on @var{machine}.

@var{declarations} is the Scheme of the agents the machine declares and
@var{terminal} the name it looks for - both are rendered into the program, the
way the launcher renders them, so a case plays a machine of its own instead of
the one running the suite.
  "
  (render-script! machine "heks-agent"
                  (format #f "exec guile --no-auto-compile -L ~a -c ~s \"$@\""
                          (source-tree "heks-linux/agents")
                          (format #f
                                  "(use-modules (heks-linux agents)) ~
((@ (heks-linux agents) agent-menu-main) (command-line) ~
#:terminal ~s #:agents ~a)"
                                  terminal
                                  declarations))))

(define (printed output)
  "Return the lines @var{output} holds that a menu would read.

The suite merges a program's standard error into its output, and a module logs
while it loads, so a case about rows drops the log lines and the interpreter's
own warning about the locale.
  "
  (remove (lambda (line)
            (or (string-null? line)
              (string-prefix? "guile:" line)
              (string-prefix? "[" line)))
          (string-split output #\newline)))

(define (calls-to machine program)
  "Return every call @var{machine} recorded to @var{program}."
  (filter (lambda (call) (equal? (car call) program))
          (machine-calls machine)))

(define (table-suite)
  (suite "The Agent Table"
    (test "One Place Names The Assistant"
      (let ((eca (find (lambda (agent)
                         (eq? 'eca (ai-agent-name agent)))
                       (ai-agents))))
        (assert-true (not (eq? #f eca))
          #:name "ECA is declared in the table")
        (assert-equal #:expect "eca-cli"
          #:got (ai-agent-command eca)
          #:name "The command the key starts is named once")
        (assert-equal #:expect 'install-eca
          #:got (ai-agent-installer eca)
          #:name "The installer that configures it is named once")
        (assert-equal #:expect #t
          #:got (ai-agent-workspace? eca)
          #:name "A chat belongs to a work tree, so the record says so")))

    (test "A Declared Agent Is Asked For By Name"
      (assert-equal #:expect #t
        #:got (agent-declared? 'eca)
        #:name "The declared agent answers")
      (parameterize ((ai-agents '()))
        (assert-equal #:expect #f
          #:got (agent-declared? 'eca)
          #:name "A machine that declares none has no assistant")))))

(define (rows-suite)
  (suite "The Rows The Table Makes"
    (test "A Row Is The Record, In The Menu's Encoding"
      (let ((row (agent-menu-line (ai-agent 'spec
                                            #:label "Spec chat"
                                            #:command "spec-chat"
                                            #:config-file "~/.config/spec/config.json"))))
        (assert-equal #:expect
          (format #f "spec~cdisplay~cSpec chat~cicon~cutilities-terminal"
                  (integer->char 0)
                  (integer->char 31)
                  (integer->char 0)
                  (integer->char 31))
          #:got row
          #:name "The name, the label and the icon, separated the way hittir reads")
        (assert-equal #:expect
          '("spec\tSpec chat\t~/.config/spec/config.json")
          #:got (list (agent-name-line (ai-agent 'spec
                                                 #:label "Spec chat"
                                                 #:command "spec-chat"
                                                 #:config-file
                                                 "~/.config/spec/config.json")))
          #:name "The listing is the id, the label and the file, tab-separated")))

    (test "A Menu Of One Row Is The Row"
      (parameterize ((ai-agents (list (ai-agent 'a #:label "A" #:command "a"))))
        (assert-equal #:expect 1
          #:got (length (agent-menu-rows))
          #:name "Every declared agent is a row"))
      (parameterize ((ai-agents '()))
        (assert-equal #:expect '()
          #:got (agent-menu-rows)
          #:name "A machine that declares none has no rows")))))

(define (script-suite)
  (suite "The Menu Program"
    (test "What The Table Declares Is What The Menu Lists"
      ;; The list is one line per agent: id, label and the file the agent reads.
      ;; A label that stopped being the table's is a red case, which is the
      ;; whole point of a single table.
      (let* ((machine (test-machine "agents-list"))
             (script (agent-driver
                      machine
                      (format #f
                              "(list ~a)"
                              (declaration 'spec "Spec chat" "spec-chat"
                                           "~/.config/spec/config.json" #f))
                      "kitty"))
             (run (machine-run machine script '("--list"))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "Listing is a question the program answers")
        (assert-equal #:expect
          (list "spec\tSpec chat\t~/.config/spec/config.json")
          #:got (printed (cdr run))
          #:name "The label and the file come from the record")))

    (test "The Chat Opens In The Terminal The Script Finds"
      ;; The key is not a terminal and the chat is a terminal program: started
      ;; bare it reads EOF and exits without drawing anything.  The stub is what
      ;; the program finds when it looks for kitty, and the assertion is the
      ;; argv kitty is handed - including the work tree `git' answered with.
      (let* ((machine (test-machine "agents-terminal"))
             (chat (format #f "~a/spec-chat" (machine-bin machine)))
             (script (agent-driver
                      machine
                      (format #f
                              "(list ~a)"
                              (declaration 'spec "Spec chat" chat
                                           "~/.config/spec/config.json" #t))
                      "kitty"))
             (run (machine-run machine script '()
                               #:stubs (list (list "kitty" "exit 0")
                                             (list "spec-chat" "exit 0")
                                             (list "git"
                                                   "printf '%s\\n' /work/tree")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The key starts the chat")
        (assert-equal #:expect
          (list (list "kitty" "--class" "heks-agent" "--" chat
                      "--workspace" "/work/tree"))
          #:got (calls-to machine "kitty")
          #:name "kitty is handed the chat and the work tree root")))

    (test "One Declared Agent Is Started Where There Is No Terminal"
      ;; A machine without kitty still runs the agent: what a headless session
      ;; gets is the program, and the workspace flag `ai' passed by hand.
      (let* ((machine (test-machine "agents-single"))
             (chat (format #f "~a/spec-chat" (machine-bin machine)))
             (script (agent-driver
                      machine
                      (format #f
                              "(list ~a)"
                              (declaration 'spec "Spec chat" chat
                                           "~/.config/spec/config.json" #t))
                      "a-terminal-nothing-installs"))
             (run (machine-run machine script '()
                               #:stubs (list (list "spec-chat" "exit 0")
                                             (list "git"
                                                   "printf '%s\\n' /work/tree")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The agent is what a bare call starts")
        (assert-equal #:expect
          (list (list "spec-chat" "--workspace" "/work/tree"))
          #:got (calls-to machine "spec-chat")
          #:name "The work tree root is passed the way the ai wrapper passed it")
        (assert-equal #:expect #f
          #:got (any (lambda (line) (string-contains line "display"))
                     (printed (cdr run)))
          #:name "And no menu row is drawn: there is nothing to choose")))

    (test "A Machine With No Agents Opens No Menu"
      ;; Nothing is declared, so nothing is listed and the key says so instead
      ;; of drawing an empty menu over the desktop.
      (let* ((machine (test-machine "agents-none"))
             (script (agent-driver machine "'()" "kitty"))
             (listed (machine-run machine script '("--list")))
             (bare (machine-run machine script '()
                                #:stubs '(("fyi" "exit 0")))))
        (assert-equal #:expect '()
          #:got (printed (cdr listed))
          #:name "The list is empty")
        (assert-equal #:expect #t
          #:got (not (zero? (car bare)))
          #:name "A bare call says there is no assistant and fails")))

    (test "The Menu Hands Back The Name It Was Given"
      (let* ((machine (test-machine "agents-pick"))
             (chat (format #f "~a/spec-chat" (machine-bin machine)))
             (script (agent-driver
                      machine
                      (format #f
                              "(list ~a ~a)"
                              (declaration 'spec "Spec chat" chat
                                           "~/.config/spec/config.json" #f)
                              (declaration 'other "Other chat" "other-chat"
                                           "~/.config/other/config.json" #f))
                      "a-terminal-nothing-installs")))
        (let ((menu (machine-run machine script '())))
          (assert-equal #:expect 0
            #:got (car menu)
            #:name "A menu of two rows is printed")
          (assert-equal #:expect
            (list (format #f "spec~cdisplay~cSpec chat~cicon~c~a"
                          (integer->char 0) (integer->char 31)
                          (integer->char 0) (integer->char 31)
                          "utilities-terminal")
                  (format #f "other~cdisplay~cOther chat~cicon~c~a"
                          (integer->char 0) (integer->char 31)
                          (integer->char 0) (integer->char 31)
                          "utilities-terminal"))
            #:got (printed (cdr menu))
            #:name "Each row is the agent's own, in the protocol's encoding"))
        (let ((taken (machine-run machine script '("spec")
                                  #:env '("WHELK_RETV=1")
                                  #:stubs '(("spec-chat" "exit 0")))))
          (assert-equal #:expect 0
            #:got (car taken)
            #:name "The accepted entry is started"))
        (assert-equal #:expect (list (list "spec-chat"))
          #:got (calls-to machine "spec-chat")
          #:name "The row that was taken is the program that ran")
        (let ((closed (machine-run machine script '("")
                                   #:env '("WHELK_RETV=1"))))
          (assert-equal #:expect 0
            #:got (car closed)
            #:name "An empty name is a menu somebody closed"))
        (let ((unknown (machine-run machine script '("nobody")
                                    #:env '("WHELK_RETV=1"))))
          (assert-equal #:expect #t
            #:got (not (zero? (car unknown)))
            #:name "A name no record carries is refused")
          (assert-equal #:expect #t
            #:got (not (eq? #f (string-contains (cdr unknown)
                                                "no agent called nobody")))
            #:name "And says which name it was"))))))

(define (binding-suite)
  (suite "The Key The Table Is Reached By"
    (test "One Row Opens The Assistant"
      (let ((row (find (lambda (binding)
                         (eq? 'agent (keybinding-id binding)))
                       keybindings)))
        (assert-true (not (eq? #f row))
          #:name "The table has an agent row")
        (assert-equal #:expect "heks-agent"
          #:got (keybinding-run row)
          #:name "The row runs the program this module renders")
        (assert-equal #:expect 'apps
          #:got (keybinding-group row)
          #:name "It is printed with the applications, where a person looks")))))

(define (spec)
  (veritas-run (table-suite)
    (rows-suite)
    (script-suite)
    (binding-suite)))
