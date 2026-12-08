;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

(define-module (heks-linux dconf)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (mk-dconf-writer-commands flatten-dconf-settings
                                     mk-nested-dconf-writer-commands
                                     dconf-config-filename
                                     dconf-config-dir
                                     heks-linux-dconf-settings
                                     dconf-writer-script
                                     install-dconf-config))

(define s
  (scriba-auto-logger))

(define (mk-dconf-writer-commands x)
  "Render one @code{(path . value)} pair as a shell line that sets it with
@code{dconf write}.
The line echoes the path before writing it, which is what makes the generated
script readable when it is run by hand."
  (format #f
          "echo \"~a --> ~a\" && dconf write \"~a\" \"~a\""
          (car x)
          (cdr x)
          (car x)
          (cdr x)))

(define (flatten-dconf-settings xs)
  "Flatten a two-level dconf settings tree into @code{(path . value)} pairs.
The input is a list of @code{(path (key . value) ...)} groups; the result pairs
each nested key with a fully qualified dconf path such as
@code{/heks-linux/lang}."
  (map (lambda (p)
         (append (map (lambda (pp)
                        (cons (format #f "~a/~a"
                                      (car p)
                                      (car pp))
                              (cdr pp)))
                      (cdr p)))) xs))

(define (mk-nested-dconf-writer-commands xs)
  "Flatten a nested dconf settings tree and render every entry as a
@code{dconf write} shell line.
This is the entire body of the generated writer script, minus its header."
  (map mk-dconf-writer-commands
       (apply append
              (flatten-dconf-settings xs))))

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

(define (dconf-writer-script)
  "Return the whole @file{write-heks-linux-dconf-settings} program as text.

One @code{dconf write} per key, in the order the settings tree declares them, and
an @code{echo} of the path before each one - which is what makes the program
readable when a person runs it by hand to see what a machine is set to.  The
values are written already quoted, because a dconf value has a type of its own:
@code{'en'} is a string, @code{true} a boolean, and @code{24} an integer.
"
  (string-join (append (list "#!/usr/bin/env bash"
                             ""
                             "# ====== HEKS-LINUX settings dconf writer ======"
                             "#"
                             "# auto-generated file, DO NOT EDIT!"
                             "")
                       (mk-nested-dconf-writer-commands
                        (heks-linux-dconf-settings)))
               "\n"))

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
