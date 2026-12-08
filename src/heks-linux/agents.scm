;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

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
;; @file{~/.local/bin/heks-agent} speaks the protocol the palette picker speaks:
;; with @env{WHELK_RETV} unset it prints one entry per declared agent for hittir,
;; and with @env{WHELK_RETV}=1 the accepted entry arrives as @code{$1} and is
;; started.  One declared agent is started without a menu at all, the way a
;; picker with one entry would be a menu that asks nothing.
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

;; The menu is a table, not a program: the records are rendered into a
;; `case' and a `printf', and the shell around them only knows the protocol.
(define (agent-list-body)
  "Return the shell that prints the declared agents, one per line.

The line is the id, the label and the configuration file, tab-separated, because
that is what a menu, a page and a person reading the output all want.  A machine
that declares none gets the shell's own do-nothing command, not a @code{printf}
with no arguments - bash would read the format and print one empty line."
  (if (null? (ai-agents))
    "\t:"
    (format #f "\tprintf '%s\\t%s\\t%s\\n' \\\n~a"
            (string-join
             (map (lambda (agent)
                    (format #f "\t\t~a ~a ~a"
                            (shell-single-quote
                             (symbol->string (ai-agent-name agent)))
                            (shell-single-quote (ai-agent-label agent))
                            (shell-single-quote (ai-agent-config-file agent))))
                  (ai-agents))
             " \\\n"))))

(define (agent-command-rows)
  "Return the shell @code{case} rows that name each agent's command."
  (string-join (map (lambda (agent)
                      (format #f "\t\t~a) printf '%s' ~a ;;"
                              (symbol->string (ai-agent-name agent))
                              (shell-single-quote (ai-agent-command agent))))
                    (ai-agents))
               "\n"))

(define (agent-workspace-rows)
  "Return the shell @code{case} rows that say which agents take a workspace."
  (string-join (map (lambda (agent)
                      (format #f "\t\t~a) return ~a ;;"
                              (symbol->string (ai-agent-name agent))
                              (if (ai-agent-workspace? agent) 0 1)))
                    (ai-agents))
               "\n"))

(define (heks-agent-script)
  "Return the whole @file{heks-agent} program as text.

The protocol is the palette picker's, because hittir is what opens both: with
@env{WHELK_RETV} unset the program prints one entry per agent as
@code{id NUL display US label NUL icon US name}, and with @env{WHELK_RETV}=1 the
accepted entry arrives as @code{$1} and is started - an empty @code{$1} being a
menu somebody closed.  A single declared agent is started directly: a menu with
one entry asks nothing.

@example
(heks-agent-script)
@end example"
  (format #f "#!/usr/bin/env bash

# ====== Heks-Linux agent menu ======
#
# auto-generated file, DO NOT EDIT!
#
# The assistants this machine declares, one per line as id, label and the file
# the agent reads.  hittir's menu protocol: no argument prints them, WHELK_RETV=1
# hands the accepted entry back as $1 and starts it.

set -u

# The terminal a chat opens in.  It is a parameter rather than a name written
# here so a machine can say which terminal it starts, and so a test can say
# which one to look for without depending on what the machine has installed.
terminal=~a

agent_list() {
~a
}

agent_command() {
    case \"$1\" in
~a
        *) return 1 ;;
    esac
}

agent_workspace() {
    case \"$1\" in
~a
        *) return 1 ;;
    esac
}

# The work tree root, which is the workspace a chat belongs to: started from a
# subdirectory, the chat is the project's and not the subdirectory's - the flag
# the `ai' wrapper passes by hand.
workspace_root() {
    git rev-parse --show-toplevel 2>/dev/null || pwd
}

# A chat is a terminal program and the key that opens it is not a terminal:
# started bare, the client reads EOF and exits without drawing anything.  A
# machine without the terminal still tries the program, which is what a
# headless session gets.
run_in_terminal() {
    if command -v \"$terminal\" >/dev/null 2>&1; then
        exec \"$terminal\" --class heks-agent -- \"$@\"
    fi
    exec \"$@\"
}

start_agent() {
    local id=\"$1\" command
    shift
    command=$(agent_command \"$id\") || {
        printf 'heks-agent: no agent called %s\\n' \"$id\" >&2
        return 1
    }
    if agent_workspace \"$id\"; then
        run_in_terminal \"$command\" --workspace \"$(workspace_root)\" \"$@\"
    fi
    run_in_terminal \"$command\" \"$@\"
}

case \"${1:-}\" in
    --list)
        agent_list
        exit 0
        ;;
esac

# Nothing declared: the key is still bound, and saying so is better than opening
# a menu with no entries in it.
if [ -z \"$(agent_list)\" ]; then
    fyi -i dialog-information -a 'Heks Linux' \\
        'No assistant is declared' \\
        'This machine configures none, so nothing was opened.' 2>/dev/null || true
    exit 1
fi

if [ \"${WHELK_RETV:-0}\" = 1 ]; then
    case \"${1:-}\" in
        '') exit 0 ;;
        *) start_agent \"$@\" ;;
    esac
fi

if [ \"$(agent_list | wc -l)\" -eq 1 ]; then
    start_agent \"$(agent_list | cut -f1)\"
fi

agent_list | while IFS=$'\\t' read -r id label config; do
    printf '%s\\0display\\x1f%s\\0icon\\x1futilities-terminal\\n' \"$id\" \"$label\"
done
"
          (shell-single-quote (heks-agent-terminal))
          (agent-list-body)
          (agent-command-rows)
          (agent-workspace-rows)))

(define heks-agent-terminal
  (make-parameter "kitty"))

(define heks-agent-filename
  (make-parameter "heks-agent"))

(define heks-agent-dir
  (make-parameter (format #f "~a/.local/bin" (or (getenv "HOME") "/tmp"))))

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
