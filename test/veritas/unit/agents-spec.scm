;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux agents): the one table the assistant is declared
;; in, the menu the key opens, and the flag the `ai' wrapper used to pass by
;; hand.
;;
;; The menu is a shell script, so the cases run it: `heks-agent --list' is asked
;; what this machine declares, a declared agent is started with the argument
;; vector the record promises - the work tree root as `--workspace' - and a
;; machine that declares none is asked not to open a menu.  What is asserted is
;; what the program did, not the text it contains; the break these catch is a
;; table written down once and a script that disagrees with it.

;;; Code:

(define-module (veritas unit agents-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux agents)
  #:use-module (heks-linux keybindings)
  #:use-module (heks-linux prelude)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define scratch-counter 0)

(define (scratch-directory name)
  "Return a fresh directory no other case renders into."
  (set! scratch-counter (+ scratch-counter 1))
  (let ((root (format #f "/tmp/heks-agents-spec-~a/~a-~a"
                      (getpid) name scratch-counter)))
    (ensure-directory-tree! root)
    root))

(define (write-executable path contents)
  "Write @var{contents} to @var{path}, executable."
  (call-with-output-file path (lambda (port) (display contents port)))
  (chmod path #o755))

(define (read-file path)
  "Return the text of @var{path}."
  (call-with-input-file path get-string-all))

(define (contains? text fragment)
  "Return @code{#t} when @var{fragment} is in @var{text}."
  (and (string-contains text fragment) #t))

(define (write-script directory)
  "Write the menu the table declares into @var{directory} and return its path."
  (let ((path (format #f "~a/heks-agent" directory)))
    (write-executable path (heks-agent-script))
    path))

(define* (run-script path #:key (arguments '()) (in #f))
  "Run the menu at @var{path} and return (STATUS . OUTPUT).

@var{in} is the directory the child starts in, and it is passed as
@command{env -C} rather than by a @code{chdir} here: the suite runs its cases as
concurrent fibers, and a working directory changed in one is a path another case
is about to resolve.  The output is read from a pipe, because that is the only
way a child's standard output is the port this reads."
  (let* ((port (apply open-pipe*
                      OPEN_READ
                      (append (if in (list "env" "-C" in) '())
                              (list "bash" path)
                              arguments)))
         (output (get-string-all port)))
    (cons (status:exit-val (close-pipe port)) output)))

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

(define (script-suite)
  (suite "The Menu Script"
    (test "What The Table Declares Is What The Menu Lists"
      ;; The list is one line per agent: id, label and the file the agent reads.
      ;; A label that stopped being the table's is a red case, which is the
      ;; whole point of a single table.
      (let* ((directory (scratch-directory "list"))
             (path (format #f "~a/heks-agent" directory)))
        (parameterize ((ai-agents (list (ai-agent 'spec
                                                  #:label "Spec chat"
                                                  #:command "spec-chat"
                                                  #:config-file "~/.config/spec/config.json"
                                                  #:installer 'install-spec))))
          (write-executable path (heks-agent-script))
          (let ((run (run-script path #:arguments '("--list"))))
            (assert-equal #:expect 0
              #:got (car run)
              #:name "Listing is a question the script answers")
            (assert-equal #:expect
              (list "spec\tSpec chat\t~/.config/spec/config.json")
              #:got (remove string-null?
                            (string-split (cdr run) #\newline))
              #:name "The label and the file come from the record")))))

    (test "One Declared Agent Is Started, Not The Menu"
      ;; The key is one key: with a single agent installed it runs it, the way
      ;; the theme picker refuses to draw a menu with one entry.  What the agent
      ;; is told is the workspace, because that is the flag `ai' passed by hand.
      (let* ((directory (scratch-directory "single"))
             (log (format #f "~a/argv" directory))
             (chat (format #f "~a/spec-chat" directory))
             (path #f))
        (write-executable chat
                          (format #f "#!/bin/sh
printf '%s\\n' \"$*\" > ~a
" log))
        (parameterize ((ai-agents (list (ai-agent 'spec
                                                  #:label "Spec chat"
                                                  #:command chat
                                                  #:config-file "~/.config/spec/config.json"
                                                  #:installer 'install-spec
                                                  #:workspace? #t))))
          (set! path (write-script directory))
          (assert-equal #:expect 0
            #:got (car (run-script path #:in directory))
            #:name "The agent is what a bare call starts"))
        (assert-equal #:expect
          (format #f "--workspace ~a" directory)
          #:got (string-trim-both (read-file log))
          #:name "The work tree root is passed the way the ai wrapper passed it")))

    (test "A Machine With No Agents Opens No Menu"
      ;; Nothing is declared, so nothing is listed and the key says so instead
      ;; of drawing an empty menu over the desktop.
      (let ((path #f))
        (parameterize ((ai-agents '()))
          (set! path (write-script (scratch-directory "none"))))
        (let ((listed (run-script path #:arguments '("--list")))
              (bare (run-script path)))
          (assert-equal #:expect ""
            #:got (cdr listed)
            #:name "The list is empty")
          (assert-equal #:expect #t
            #:got (not (zero? (car bare)))
            #:name "A bare call says there is no assistant and fails"))))

    (test "The Menu Speaks The Protocol The Picker Speaks"
      (let ((script (heks-agent-script)))
        (assert-true (contains? script "WHELK_RETV")
          #:name "hittir hands the accepted entry back under the same variable")
        (assert-true (contains? script "display\\x1f")
          #:name "An entry is an id, a label and an icon, as hittir reads them")
        (assert-true (contains? script "\"${1:-}\"")
          #:name "An empty accepted entry is a cancelled menu, not an agent called nothing")))))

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
    (script-suite)
    (binding-suite)))
