;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; How a program of this project is started.
;;
;; Two situations, and the difference is where the modules are.
;;
;; On a machine this tree has set up, the modules are in a checkout - the account's
;; @file{~/Hacking/heks-linux}, or whatever @code{heks-linux-clone-dir} says - and
;; the machine's own @command{guile} may not have them compiled or may not be there
;; at all.  @code{module-launcher} is the shell that finds the tree, asks the plain
;; @command{guile} whether it can load the module, and falls back to the pinned
;; manifest shell when it cannot.  It is the launcher the @code{heks-*} commands
;; and @code{heks-power} are started through.
;;
;; On the medium and in the payload the modules are installed at a path that does
;; not move - @file{/usr/local/lib/heks-linux/src} - so @code{payload-launcher} is
;; the shorter answer: a @command{guile} whose load path is that path, and the
;; module's @code{main} with the launcher's own arguments.
;;
;; Both are glue, and they are shell for one reason: the launcher is the program
;; that runs when nothing else works - a machine whose @command{guile} is missing
;; has to be able to say so - so it may not itself be Scheme.  Its only job is to
;; find an interpreter, and it hands over with @code{exec}.

;;; Code:

(define-module (heks-linux launcher)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:export (module-launcher
            machine-launcher
            module-guarded-expression
            module-load-expression
            payload-launcher
            module-main-expression))

(define (module-load-expression module)
  "Return the Scheme that loads @var{module} and nothing else.

A launcher's expression is evaluated by @command{guile -c}, which starts in
@code{(guile-user)}: nothing is loaded, so the first thing every expression does is
load the module it is about.

@example
(module-load-expression (symbol->string 'heks-linux/power))
@end example"
  (format #f "(use-modules (~a))" module))

(define (module-main-expression module)
  "Return the Scheme that loads @var{module} and calls its @code{main}.

@var{module} is a module's name as the imports spell it, without brackets:
@code{\"heks-linux audit\"} or @code{\"heks-linux power\"}.

The @code{use-modules} is not decoration.  @code{(@@ (heks-linux power) main)} is
an interface lookup on a module, and a module nobody has loaded has no
@code{main} to look up: @command{guile -c} starts in @code{(guile-user)}, so the
lookup failed with @code{Unbound variable: main} and every @code{heks-*} command
answered that instead of running.  Loading it first is the difference between a
launcher and a launcher that launches.

@example
(module-main-expression \"heks-power\")
@result{} \"(use-modules (heks-linux power)) ((@@ (heks-linux power) main) (command-line))\"
@end example"
  (format #f "~a ((@ (~a) main) (command-line))"
          (module-load-expression module) module))

(define (module-launcher name module)
  "Return the shell that runs @var{module}'s @code{main} from the checkout.

The launcher probes the plain @command{guile} once and falls back to the pinned
render shell: a machine that has the collection installed should start in a
fifth of a second, and a machine that does not should still start.  The probe is a
module load and nothing else - running the command twice to find out whether it
works is how an update becomes two updates.  Neither path writes anything:
@command{guix time-machine} on a realized manifest is a lookup, and
@option{--no-auto-compile} keeps Guile from writing a cache.

The fallback reads the tree's own @file{channels.scm} and
@file{manifest-render.scm} rather than asking @command{guix} to evaluate
@file{manifest.scm} against its current channels: an installer's @command{guix}
carries only the default channels, so the development manifest failed with
@samp{guile-dokgen: unknown package} on the machine this launcher exists to
help, and a plain @command{guile} from a profile does not have the tree's
libraries on its load path either.

This is the launcher of the @code{heks-*} commands, whose whole purpose is to work
from a checkout.  A program the project installs into a machine - rather than one
a contributor runs against the tree - wants @code{machine-launcher}.

A @code{~} at the front of the clone path is expanded here, because it reaches the
script as a literal: @code{src=\"$clone/src\"} does not expand a tilde inside a
variable, and every command then looked for a directory called @code{~}.

The expression is one single-quoted shell word and not a double-quoted one.  It is
built from this tree's settings - a startup command, a sandbox grant, a path - and
inside double quotes the launcher's own shell would read every @code{$}, backtick
and lone backslash in it before Guile ever saw it: the value the program was
configured with is not the value it would get.

@example
(module-launcher \"heks-audit\" \"heks-linux audit\")
@end example"
  (string-append
   (launcher-head name)
   (format #f "expr=~a
"
           (shell-single-quote
            (module-guarded-expression
             module
             (format #f "((@ (~a) main) (command-line))" module))))
   ;; The load and the command are one interpreter start, for the reason
   ;; `machine-launcher' says: 28 ms of the 84 ms a screenshot cost, and a probe
   ;; that asked the question the command was about to ask itself.  78 is the
   ;; guard's answer to a tree this interpreter cannot load, and 127 an
   ;; interpreter this machine does not have; either one is the manifest shell's
   ;; turn.  The command's own status is final, so an audit that fails is an audit
   ;; that failed rather than one that runs twice.
   (format #f "status=0
guile --no-auto-compile -L \"$src\" -c \"$expr\" \"$@\" || status=$?
case \"$status\" in
    78|127) ;;
    *) exit \"$status\" ;;
esac
exec guix time-machine --channels=\"$clone/channels.scm\" -- \\
    shell -m \"$clone/manifest-render.scm\" -- guile --no-auto-compile \\
    -L \"$src\" -c \"$expr\" \"$@\"
")))

(define* (machine-launcher name module
                           #:key (payload "/usr/local/lib/heks-linux/src")
                           (form #f)
                           (before #f))
  "Return the shell that runs @var{module}'s @code{main}, wherever its tree is.

Two places a machine can have the modules, and it tries both before it gives up:

- @var{payload}, which the medium and the system installed from it carry.  This is
  what makes the program work on a machine that has just been installed and has no
  network yet - the checkout is cloned by @command{heks-setup}, and a menu whose
  power button waited for that is a menu that does not work when it matters.
- the checkout, for a machine where this tree rendered the program with
  @command{maak install-...} and there is no payload to read.

Then the manifest shell, and then a sentence that says which tree was looked for.

@var{form} is what to call, and it defaults to the module's @code{main} with the
launcher's arguments.  A program that takes a setting of its own - the bar's
keyboard label is told which XKB codes are configured, because the module that runs
on the machine cannot read the renderer's settings - passes the call it wants, with
the value rendered from the module that owns it.

@var{before} is shell that runs after the tree is found and before the interpreter
is started, which is where a program puts the one step a person is waiting for.  A
screenshot's selection overlay is the case: @command{slurp} needs nothing this tree
has, so starting it here is the difference between a crosshair that waits sixty
milliseconds for Guile and one that does not.

Both strings are single-quoted shell words.  @var{form} carries settings, and a
double-quoted word hands every @code{$} and backtick in them to the launcher's own
shell: the program then receives what the shell made of the value rather than the
value itself.

The tree and the program are one @command{guile} start and not two.  A launcher
used to load the module once to ask whether the interpreter could and then again to
run the command - the same module graph twice, and 28 ms of the 84 ms a screenshot
cost on the machine this was measured on.  The load is part of the expression now
(see @code{module-guarded-expression}), and its one status says \"this interpreter
cannot load this tree\" to the shell rather than to the terminal.
  "
  (string-append
   (launcher-head name)
   (or before "")
   (format #f "expr=~a
"
           (shell-single-quote
            (module-guarded-expression
             module
             (or form (format #f "((@ (~a) main) (command-line))" module)))))
   (format #f "for src in ~a \"$clone/src\"; do
    [ -d \"$src/heks-linux\" ] || continue
    # 78 is the guard's answer to a module this interpreter cannot load, and 127
    # is an interpreter this machine does not have: either one means try the next
    # tree.  The command's own status is the command's, and it is final.
    status=0
    guile --no-auto-compile -L \"$src\" -c \"$expr\" \"$@\" || status=$?
    case \"$status\" in
        78|127) ;;
        *) exit \"$status\" ;;
    esac
done
if [ -d \"$clone/src/heks-linux\" ]; then
    exec guix time-machine --channels=\"$clone/channels.scm\" -- \\
        shell -m \"$clone/manifest-render.scm\" -- guile --no-auto-compile \\
        -L \"$clone/src\" -c \"$expr\" \"$@\"
fi
echo \"~a: no source tree at $clone/src and no payload at ~a\" >&2
echo 'Set HEKS_LINUX_CLONE to the checkout.' >&2
exit 2
"
           payload name payload)))

(define (module-guarded-expression module form)
  "Return the Scheme a launcher runs: load @var{module}, and @var{form} after it.

The load is inside a @code{catch} that leaves with @code{78} - @code{EX_CONFIG} -
because that is how a launcher learns that this interpreter cannot load this tree:
it tries the next tree, and the pinned manifest shell last.  Loading the module and
running the command in one process is what keeps a keypress fast; loading it twice
answered a question the command was about to ask itself.

@code{78} is also the one status no program of this tree exits with, and it matters:
a launcher that read a command's own failure as \"wrong interpreter\" would run an
@command{xbps-install} or a screenshot a second time.  The guard is the module load
and nothing else, so the status answers only that question.

@example
(module-guarded-expression \"heks-linux power\" \"(power-main (command-line))\")
@end example"
  (format #f "(catch #t (lambda () ~a) (lambda args (exit 78))) ~a"
          (module-load-expression module) form))

(define (launcher-head name)
  "Return the first half of a launcher: the shebang, the clone and the tree check."
  (let ((clone (heks-linux-clone-dir)))
    (string-append
     "#!/usr/bin/env bash"
     (format #f "
# ====== ~a ======
# auto-generated by heks-linux, DO NOT EDIT!
#
# The command is a module of this project; this file is what finds an interpreter
# for it.  Nothing is written on either path.
set -eu
" name)
     (format #f "clone=\"${HEKS_LINUX_CLONE:-~a}\"
" clone)
     ;; A `~' in the default is not expanded once it is inside a variable: tilde
     ;; expansion happens before the variable does, so `$clone/src' would stay a
     ;; path with a tilde in it and every command would answer "no source tree".
     "case \"$clone\" in
  '~/'*) clone=\"$HOME/${clone#'~/'}\" ;;
esac
src=\"$clone/src\"
# The checkout this launcher found, for the program it starts: a command typed
# in a home directory still reads the tree it belongs to.
export HEKS_LINUX_CLONE=\"$clone\"
")))

(define* (payload-launcher module #:key (load-path "/usr/local/lib/heks-linux/src")
                           (form #f))
  "Return the launcher for @var{module} on a machine that carries it in its payload.

@var{load-path} is where the modules are installed, and it is in the
@code{#!} line as a @command{guile} option: nothing has to be found at startup,
because the payload is at a path the image build put there.  @var{form} is what to
call, and it defaults to the module's @code{main} with the launcher's arguments;
a program whose entry point is not @code{main} - or which takes a setting of its
own, like the medium's window and its version - passes the call it wants.

The @code{!#} line after the shebang is what ends the shebang block for Guile's
reader, and @code{env -S} is what lets a shebang carry more than one word.

@example
(payload-launcher \"heks-linux live-menu\")
@end example"
  (format #f "#!/usr/bin/env -S guile --no-auto-compile -L ~a -s
!#
;; auto-generated by heks-linux, DO NOT EDIT!

(use-modules (~a))

~a
"
          load-path module
          (or form (format #f "((@ (~a) main) (command-line))" module))))

;;; launcher.scm ends here
