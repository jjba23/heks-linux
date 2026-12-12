;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux dconf)
  #:declarative? #t
  #:use-module (heks-linux launcher)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (flatten-dconf-settings
            dconf-config-filename
            dconf-config-dir
            heks-linux-dconf-settings
            dconf-writer-launcher
            dconf-writer-script
            install-dconf-config))

(define s
  (scriba-auto-logger))

(define (flatten-dconf-settings xs)
  "Flatten a two-level dconf settings tree into @code{(path . value)} pairs.
The input is a list of @code{(path (key . value) ...)} groups; the result pairs
each nested key with a fully qualified dconf path such as
@code{/heks-linux/lang}."
  (apply append
         (map (lambda (group)
                (map (lambda (entry)
                       (cons (format #f "~a/~a"
                                     (car group)
                                     (car entry))
                             (cdr entry)))
                     (cdr group)))
              xs)))

(define* (heks-linux-dconf-settings)
  "Return the Heks Linux dconf settings as a two-level tree.
Values are pre-quoted for dconf where its typing expects it, and the tree is
keyed by the @code{/heks-linux} schema path so it can also be read back with
@code{dconf dump}."
  `(("/heks-linux" (lang unquote
                         (format #f "'~a'"
                                 (heks-linux-language)))
     (timezone unquote
               (format #f "'~a'"
                       (heks-linux-timezone)))
     (caps-to-ctrl unquote
                   (if (heks-linux-caps-to-ctrl?)
                     "true"
                     "false"))
     (hostname unquote
               (format #f "'~a'"
                       (heks-linux-hostname)))
     (clone-dir unquote
                (format #f "'~a'"
                        (heks-linux-clone-dir)))
     (palette unquote
              (format #f "'~a'"
                      (heks-linux-palette)))
     (sans-font unquote
                (format #f "'~a'"
                        (heks-linux-sans-font)))
     (serif-font unquote
                 (format #f "'~a'"
                         (heks-linux-serif-font)))
     (mono-font unquote
                (format #f "'~a'"
                        (heks-linux-mono-font))))))

(define dconf-config-dir
  (make-parameter (format #f "~a/.local/bin"
                          (or (getenv "HOME") "/tmp"))))

(define dconf-config-filename
  (make-parameter "write-heks-linux-dconf-settings"))

(define (dconf-writer-launcher name settings)
  "Return the launcher of a program that writes @var{settings} with @command{dconf}.

@var{name} is the file a machine runs and @var{settings} is a two-level tree, or
the flat pairs of one.  The pairs travel in the launcher expression because the
program runs on the machine, where this module's parameters cannot be read - and
each value is written as one argument, which is the thing the generated shell
lines could not promise.

@example
(dconf-writer-launcher \"write-heks-linux-dconf-settings\"
                       (heks-linux-dconf-settings))
@end example"
  (machine-launcher name "heks-linux dconf-writer"
                    #:form (format #f
                                   "(dconf-writer-main (command-line) #:settings '~s)"
                                   (map (lambda (setting)
                                          (cons (car setting)
                                                (format #f "~a" (cdr setting))))
                                        (flatten-dconf-settings settings)))))

(define (dconf-writer-script)
  "Return @file{write-heks-linux-dconf-settings}: the writer of this tree's keys.

One @command{dconf write} per key, in the order the settings tree declares them,
and a line naming the key on the way past - which is what makes the program
readable when a person runs it by hand to see what a machine is set to.  The
values arrive already quoted, because a dconf value has a type of its own:
@code{'en'} is a string, @code{true} a boolean, and @code{24} an integer.
"
  (dconf-writer-launcher (dconf-config-filename) (heks-linux-dconf-settings)))

(define (install-dconf-config)
  "Write the dconf writer script to @code{dconf-config-dir} with mode #o755.
Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/dconf-settings.scm} first.  The script is run
from the session startup so these settings survive on machines where no desktop
environment manages them."
  (log-info s "Installing DConf configuration")
  (load-local-overrides '(heks-linux dconf)
                        'dconf-settings)
  (install-config-file! #:name (dconf-config-filename)
                        #:dir (dconf-config-dir)
                        #:contents (dconf-writer-script)
                        #:perms 493)
  (log-success s "Installed DConf configuration"))
