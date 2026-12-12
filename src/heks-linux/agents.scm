;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright ?? Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The assistant, named once: one table behind the key, the menu, the
;; configuration and the installer.
;;
;; The assistant used to exist on four axes and every place knew a different
;; subset of it: @code{eca.scm} rendered its configuration and downloaded its
;; client, a surface row named the file, a Flatpak row named the desktop chats,
;; and the key the desktop bound ran nothing at all - @file{docs/surfaces.org}
;; printed a dash in that column.  Adding a second assistant meant editing six
;; files that did not know about each other.
;;
;; A machine now declares its assistants here, as records:
;;
;; @example
;; (ai-agent 'eca
;;           #:label \"Chat with ECA\"
;;           #:command \"eca-cli\"
;;           #:config-file \"~/.config/eca/config.json\"
;;           #:installer 'install-eca
;;           #:workspace? #t)
;; @end example
;;
;; The list is the answer to "does this machine have an assistant": nothing is
;; configured for an agent that is not in it, and the menu opens nothing when it
;; is empty.  The key stays bound on such a machine and says so, because a
;; binding that disappears with a parameter would have to be read by the
;; compositor render, and that is a change to the binding table rather than to
;; this one.
;;
;; @heading The menu
;;
;; @code{agent-menu-main} speaks the protocol the palette picker speaks: with
;; @env{WHELK_RETV} unset it prints one entry per declared agent for hittir, and
;; with @env{WHELK_RETV}=1 the accepted entry arrives as the first argument and is
;; started.  One declared agent is started without a menu at all, the way a picker
;; with one entry would be a menu that asks nothing.
;;
;; It was a rendered Bash script: the table became a @code{printf} and two
;; @code{case} blocks, and the only test that could ask what the menu offers read
;; the text back.  The rows are @code{agent-menu-rows}'s now, and the record's
;; answers are the functions beside it - so the table and the menu cannot drift
;; apart, because there is one table.
;;
;; @heading The alternatives that lost
;;
;; A boolean per module - @code{eca-enabled?}, then @code{codebuff-enabled?} -
;; which is two places to keep in step and no answer to "what is installed
;; here".  A second list in @code{user-settings.scm}: that file is a machine's
;; overrides, and an assistant is a module the tree configures.

;;; Code:

(define-module (heks-linux agents)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux command)
  #:use-module (heks-linux launcher)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-9)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (ai-agent
            ai-agent?
            ai-agent-name
            ai-agent-label
            ai-agent-command
            ai-agent-config-file
            ai-agent-installer
            ai-agent-workspace?
            ai-agents
            agent-declared?
            agent-menu-line
            agent-name-line
            agent-menu-rows
            agent-workspace-root
            agent-start-argv
            agent-absent-argv
            agent-declaration-expression
            agent-menu-main
            agent-menu-port
            heks-agent-script
            heks-agent-terminal
            heks-agent-filename
            heks-agent-dir
            install-heks-agent-config
            install-agents))

(define s
  (scriba-auto-logger))

;; --- Declaring an agent ---

(define-record-type <ai-agent>
  (%ai-agent name label command config-file installer workspace?)
  ai-agent?
  (name ai-agent-name)
  (label ai-agent-label)
  (command ai-agent-command)
  (config-file ai-agent-config-file)
  (installer ai-agent-installer)
  (workspace? ai-agent-workspace?))

(define* (ai-agent name
                   #:key label command config-file installer (workspace? #f))
  "Declare one assistant the desktop can open.

@var{name} is a symbol naming the agent, and also the module that installs it -
@code{'eca} is @code{(heks-linux eca)}.  @var{label} is the sentence the menu
shows.  @var{command} is the program the key starts.  @var{config-file} is the
file the agent reads, which is what a menu entry and a page can name.
@var{installer} is the procedure in that module that configures it and downloads
it, and @var{workspace?} says whether the command takes a work tree as
@code{--workspace}, which is the flag the shell's @command{ai} wrapper passed by
hand.

@example
(ai-agent 'eca
          #:label \"Chat with ECA\"
          #:command \"eca-cli\"
          #:config-file \"~/.config/eca/config.json\"
          #:installer 'install-eca
          #:workspace? #t)
@result{} #<ai-agent>
@end example"
  (unless (and (symbol? name) (string? command))
    (error "ai-agent: an agent needs a name and a command:" name))
  (%ai-agent name label command config-file installer workspace?))

;; The assistants this machine configures.  An empty list is a machine with no
;; assistant: nothing is written for one, and the menu opens nothing.
;;
;; The desktop chats - Jan, Cherry Studio - are not here on purpose: they are
;; Flatpak applications with their own provider lists and their own settings,
;; and this table is about the assistant the desktop's keys open.
(define ai-agents
  (make-parameter
   (list (ai-agent 'eca
                   #:label "Chat with ECA"
                   #:command "eca-cli"
                   #:config-file "~/.config/eca/config.json"
                   #:installer 'install-eca
                   #:workspace? #t))))

(define (agent-declared? name)
  "Return @code{#t} when @var{name} is one of @code{ai-agents}.

A module whose settings are rendered on every reconfigure asks this first, so a
machine that declares no agents writes no file for one.

@example
(agent-declared? 'eca)
@result{} #t
@end example"
  (and (find (lambda (agent)
               (eq? name (ai-agent-name agent)))
             (ai-agents))
    #t))

;; --- The menu ---

;; The terminal a chat opens in.  It is a parameter rather than a name written in
;; the program, so a machine can say which terminal it starts and a case can say
;; which one to look for without depending on what the machine has installed.
(define heks-agent-terminal
  (make-parameter "kitty"))

(define heks-agent-filename
  (make-parameter "heks-agent"))

(define heks-agent-dir
  (make-parameter (format #f "~a/.local/bin" (or (getenv "HOME") "/tmp"))))

;; The character that separates a row's own words from the keys a menu reads: NUL
;; ends a field and 0x1f, the unit separator, ends a key.  Rofi's and hittir's
;; menus are the same encoding, which is why this module and the system menu
;; spell it and nothing else does.
(define agent-field-separator (integer->char 0))
(define agent-key-separator (integer->char 31))

(define agent-menu-port
  (make-parameter (current-output-port)))

(define (agent-name-line agent)
  "Return @var{agent} as the line @option{--list} prints: id, label and its file.

The three fields are tab-separated, because that is what a menu, a page and a
person reading the output all want.

@example
(agent-name-line (ai-agent 'eca #:label \"Chat with ECA\" #:command \"eca-cli\"))
@result{} \"eca\\tChat with ECA\\t~/.config/eca/config.json\"
@end example"
  (format #f "~a\t~a\t~a"
          (ai-agent-name agent)
          (ai-agent-label agent)
          (ai-agent-config-file agent)))

(define (agent-menu-line agent)
  "Return @var{agent} as the row a menu reads.

The row is the agent's name, then @code{display} and its label, then @code{icon}
and the terminal's icon, each key and value separated the way hittir's menu
protocol separates them.

@example
(agent-menu-line (ai-agent 'eca #:label \"Chat with ECA\" #:command \"eca-cli\"))
@end example"
  (format #f "~a~cdisplay~c~a~cicon~cutilities-terminal"
          (ai-agent-name agent)
          agent-field-separator
          agent-key-separator
          (ai-agent-label agent)
          agent-field-separator
          agent-key-separator))

(define* (agent-menu-rows #:key (agents (ai-agents)))
  "Return the rows of the agent menu, one per declared agent.

A machine that declares none has no rows, which is what makes the key say so
instead of opening a menu with nothing in it.

@example
(agent-menu-rows)
@end example"
  (map agent-menu-line agents))

(define (agent-workspace-root)
  "Return the work tree root a chat belongs to.

Started from a subdirectory, the chat is the project's and not the
subdirectory's - the flag the shell's @command{ai} wrapper passed by hand.  A
directory that is not in a work tree is its own answer.

@example
(agent-workspace-root)
@result{} \"/home/me/Hacking/heks-linux\"
@end example"
  (or (command-output '("git" "rev-parse" "--show-toplevel"))
    (getcwd)))

(define* (agent-start-argv agent #:key (terminal (heks-agent-terminal)) root)
  "Return the command that starts @var{agent}, as an argument vector.

A chat is a terminal program and the key that opens it is not a terminal: started
bare, the client reads EOF and exits without drawing anything.  So the terminal is
asked for by name, and a machine without it still starts the program - which is
what a headless session gets.  @var{root} is the work tree a chat that belongs to
one is opened in, and it defaults to @code{agent-workspace-root}'s answer.

@example
(agent-start-argv (ai-agent 'eca #:command \"eca-cli\" #:workspace? #t))
@result{} (\"kitty\" \"--class\" \"heks-agent\" \"--\" \"eca-cli\" \"--workspace\"
             \"/home/me/Hacking/heks-linux\")
@end example"
  (let* ((command (if (ai-agent-workspace? agent)
                    (list (ai-agent-command agent)
                          "--workspace"
                          (or root (agent-workspace-root)))
                    (list (ai-agent-command agent)))))
    (if (command-on-path? terminal)
      (cons* terminal "--class" "heks-agent" "--" command)
      command)))

(define (agent-absent-argv)
  "Return the notification that says this machine declares no assistant.

The key is still bound on such a machine, and a sentence is better than a menu
that opens with no entries in it.

@example
(agent-absent-argv)
@result{} (\"fyi\" \"-i\" \"dialog-information\" \"-a\" \"Heks Linux\"
             \"No assistant is declared\"
             \"This machine configures none, so nothing was opened.\")
@end example"
  (list "fyi" "-i" "dialog-information" "-a" "Heks Linux"
        "No assistant is declared"
        "This machine configures none, so nothing was opened."))

(define* (agent-start agent #:key (terminal (heks-agent-terminal)) root)
  "Start @var{agent} and return its exit status."
  (command-run (agent-start-argv agent #:terminal terminal #:root root)))

(define* (agent-menu-main args #:key (agents (ai-agents))
                          (terminal (heks-agent-terminal))
                          (port (agent-menu-port)) root)
  "Answer the three questions the agent menu is asked, and exit.

@var{args} is @code{(command-line)}.

- @option{--list}: print one line per declared agent, for a page or a person.
- @env{WHELK_RETV} set to @code{1}: a row was taken, and its name is the first
  argument - an empty name being a menu somebody closed;
- otherwise the key was pressed: one declared agent is started without a menu,
  because a menu with one entry asks nothing, and a machine that declares none
  says so.

@var{terminal} and @var{agents} are rendered into the launcher, because the
program that runs on the machine cannot read this module's settings; @var{root}
is the work tree a chat is opened in, which a case names instead of asking
@command{git}.

@example
(agent-menu-main '(\"heks-agent\" \"--list\"))
@end example"
  (if (and (pair? (cdr args)) (string=? "--list" (cadr args)))
    (begin
      (for-each (lambda (agent)
                  (format port "~a~%" (agent-name-line agent)))
                agents)
      (exit 0)))
  (when (null? agents)
    (when (command-on-path? "fyi")
      (command-capture (agent-absent-argv)))
    (exit 1))
  (let ((name (and (pair? (cdr args)) (cadr args))))
    (cond
      [(string=? "1" (or (getenv "WHELK_RETV") "0"))
       (if (or (not name) (string-null? name))
         (exit 0)
         (let ((agent (find (lambda (candidate)
                              (string=? name
                                        (symbol->string
                                         (ai-agent-name candidate))))
                            agents)))
           (unless agent
             (format (current-error-port) "heks-agent: no agent called ~a~%" name)
             (exit 1))
           (exit (agent-start agent #:terminal terminal #:root root))))]
      [(null? (cdr agents))
       (exit (agent-start (car agents) #:terminal terminal #:root root))]
      [else
        (for-each (lambda (row) (format port "~a~%" row))
                  (agent-menu-rows #:agents agents))
        (exit 0)])))

(define (agent-declaration-expression agents)
  "Return @var{agents} as the Scheme that declares them again in a launcher.

The records are the renderer's, and the program that runs on the machine cannot
read them, so they travel in the launcher expression as the calls that made them.
A machine that declares none gets the empty list.

@example
(agent-declaration-expression (ai-agents))
@end example"
  (if (null? agents)
    "'()"
    (format #f "(list ~a)"
            (string-join
             (map (lambda (agent)
                    (format #f
                            "(ai-agent '~a #:label ~s #:command ~s ~
#:config-file ~s~a)"
                            (ai-agent-name agent)
                            (ai-agent-label agent)
                            (ai-agent-command agent)
                            (ai-agent-config-file agent)
                            (if (ai-agent-workspace? agent)
                              " #:workspace? #t"
                              "")))
                  agents)
             " "))))

(define (heks-agent-script)
  "Return @file{heks-agent}: the launcher of the agent menu.

The program is @code{agent-menu-main}'s, and the table travels in the launcher
expression: the terminal and the declared agents are settings of this module, and
the program that runs on the machine cannot read them for itself.

@example
(heks-agent-script)
@end example"
  (machine-launcher (heks-agent-filename) "heks-linux agents"
                    #:form (format #f
                                   "(agent-menu-main (command-line) ~
#:terminal ~s #:agents ~a)"
                                   (heks-agent-terminal)
                                   (agent-declaration-expression (ai-agents)))))

(define (install-heks-agent-config)
  "Write the agent menu to @code{heks-agent-dir}.

Local overrides come from
@file{$XDG_CONFIG_HOME/heks-linux/agents-settings.scm} first, because the table
is what the script is rendered from: a machine that declares no agents gets a
menu that opens nothing."
  (log-info s "Installing the agent menu")
  (load-local-overrides '(heks-linux agents) 'agents-settings)
  (install-config-file! #:name (heks-agent-filename)
                        #:dir (heks-agent-dir)
                        #:contents (heks-agent-script)
                        #:perms 493)
  (log-success s "Installed the agent menu"))

(define (install-agents)
  "Configure and install every declared agent, through its own installer.

@code{maak install-agents} is the task: each record names the procedure that
configures it and downloads it, and the module is the agent's own name, so a
second agent is a record plus the settings module it needs and nothing here
changes.

@example
(install-agents)
@end example"
  (load-local-overrides '(heks-linux agents) 'agents-settings)
  (for-each (lambda (agent)
              (let* ((name (ai-agent-name agent))
                     (module (resolve-interface (list 'heks-linux name)))
                     (install (module-ref module (ai-agent-installer agent))))
                (install)))
            (ai-agents)))
