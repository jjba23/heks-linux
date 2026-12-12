;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders the Git configuration ecosystem in your home directory:
;;
;; - @file{~/.gitconfig} - shared settings plus the @code{includeIf} rules that
;;   switch identity based on the directory a repository lives in.
;; - @file{~/.gitconfig-personal.ini} and @file{~/.gitconfig-work.ini} - the two
;;   identities (name, e-mail, signing key).
;; - @file{~/.gitignore-global} - editor and build artefacts ignored everywhere.
;;
;; The interesting part is the @code{includeIf} mechanism: rather than guessing
;; who you are, Git picks the identity from the path.  Add a clause here when you
;; start keeping repositories somewhere new, e.g. a @file{~/Fork/} checkout.
;;
;; Note that the generated @file{.gitconfig} uses ~a = ~a~ formatting so the
;; @code{includeIf "gitdir:..."} keys can carry their leading whitespace, which
;; is what Git expects.

;;; Code:

(define-module (heks-linux git)
  #:declarative? #t
  #:use-module (heks-linux prelude)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (gitignore-global gitconfig-personal
                             gitconfig-work
                             gitconfig
                             install-git-config
                             git-config-dir
                             gitconfig-filename
                             gitconfig-personal-filename
                             gitconfig-work-filename
                             gitignore-global-filename))

(define s
  (scriba-auto-logger))

;; Patterns ignored in every repository on the machine, regardless of the
;; repository's own @file{.gitignore}.  Mostly editor droppings and build output
;; from the languages used here (Scala/Metals, Haskell, Rust, devenv).
(define gitignore-global
  `("bloop" ".bloop"
    ".metals"
    ".stack-work"
    "target"
    "metals.sbt"
    ".direnv"
    "dist-newstyle"))

;; Identity used for every repository under @file{~/Hacking/}, @file{~/Fork/}
;; and @file{~/Scratch/}.
;;
;; The shipped identity is a placeholder, and it is a placeholder on purpose:
;; this file ships to every machine that installs the distribution, and a name,
;; an address and a signing key in it are one person's - the address is where
;; their mail goes, and the key is the one that says a commit is theirs.  Yours
;; goes in @code{$XDG_CONFIG_HOME/heks-linux/git-settings.scm}, which is read
;; before either identity is written:
;;
;; @example
;; (gitconfig-personal
;;  '((user (name . "Your Name")
;;          (email . "you@example.com")
;;          (signingkey . "0123456789ABCDEF"))))
;; @end example
;;
;; @code{signingkey} is absent rather than empty here.  @code{commit.gpgsign}
;; is on for every repository, so a machine that has not set an identity yet is
;; told so at install time - @code{warn-about-missing-signing-key} names the line
;; to write - rather than at the first commit, where the same absence reads as
;; "gpg failed to sign the data" and says nothing about which key it wanted.
(define gitconfig-personal
  (make-parameter
   `((user (name . "Your Name")
           (email . "you@example.com")))))

;; Identity used for repositories under @file{~/Work/}.  A placeholder for the
;; same reason, and empty of a real employer: the work address of the person who
;; wrote this tree is not a default anybody else should be handed.
(define gitconfig-work
  (make-parameter
   `((user (name . "Your Name")
           (email . "you@work.example.com")))))

;; A parameter rather than a value: a machine's git configuration is the one the
;; tools on that machine write to themselves - `gh auth setup-git' appends its
;; credential helper, and an editor that installs a merge driver does the same -
;; and a global file the renderer owns but cannot describe is a file `heks-audit'
;; reports as drift for ever.  A machine declares those rows in
;; @file{$XDG_CONFIG_HOME/heks-linux/git-settings.scm} instead, and the tree
;; stays the only writer.
(define gitconfig
  (make-parameter
   `((core (editor . "emacsclient")
           (excludesfile . "~/.gitignore-global")
           ;; Every diff - `git diff', `git log -p', `git show' - is paged
           ;; through delta, which this tree does not install: it is the
           ;; machine's own package.
           (pager . "delta"))
     (interactive
      ;; `git add -p' hands delta a patch, not a pager's input: without this it
      ;; pages a stream that is already formatted and the hunks come out plain.
      (diffFilter . "delta --color-only"))
     ;; n and N move between the sections of a diff instead of scrolling a
     ;; screen at a time.
     (delta (navigate . "true"))
     ;; zdiff3 keeps the common ancestor in view, which is what makes a
     ;; conflict readable rather than a wall of two versions.
     (merge (conflictStyle . "zdiff3"))
     (commit (gpgsign . "true"))
     (format (thread . "shallow"))
     (sendemail (thread . "no"))
     (pull (rebase . "false"))
     ("includeIf \"gitdir:~/Work/\"" ("  path" . "~/.gitconfig-work.ini"))
     ("includeIf \"gitdir:~/Hacking/\""
      ("  path" . "~/.gitconfig-personal.ini"))
     ("includeIf \"gitdir:~/Fork/\"" ("  path" . "~/.gitconfig-personal.ini"))
     ("includeIf \"gitdir:~/Scratch/\""
      ("  path" . "~/.gitconfig-personal.ini")))))

;; Git looks for these files in @file{$HOME}, so this defaults to your home
;; directory rather than to @file{~/.config}.
(define git-config-dir
  (make-parameter (format #f "~a"
                          (or (getenv "HOME") "/tmp"))))

;; Main configuration file; Git only reads this exact name.
(define gitconfig-filename
  (make-parameter ".gitconfig"))

;; Personal identity, pulled in by the @code{includeIf} rule for ~~/Hacking/~ etc.
(define gitconfig-personal-filename
  (make-parameter ".gitconfig-personal.ini"))

;; Work identity, pulled in by the @code{includeIf} rule for ~~/Work/~.
(define gitconfig-work-filename
  (make-parameter ".gitconfig-work.ini"))

;; Machine-wide ignore list, referenced by @code{core.excludesFile}.
(define gitignore-global-filename
  (make-parameter ".gitignore-global"))

(define (identity-signing-key identity)
  "Return the signing key @var{identity} names, or @code{#f} when it names none.

An identity is the @code{((user (name . ...) (email . ...) (signingkey . ...)))}
shape @file{.gitconfig-personal.ini} holds, so the key is two lookups down."
  (let ((user (assoc-ref identity 'user)))
    (and user (assoc-ref user 'signingkey))))

(define (warn-about-missing-signing-key)
  "Report an identity that signs commits without naming a key.

@code{commit.gpgsign} is on for every repository, so an identity with no
@code{signingkey} is a @command{git commit} that stops at gpg and says
@code{gpg failed to sign the data} - which names neither the identity nor the
key.  The warning names the file the answer goes in, because that is the next
thing to open."
  (for-each
   (lambda (named)
     (let ((label (car named))
           (identity (cdr named)))
       (unless (identity-signing-key identity)
         (log-warning s "~a names no signing key" label)
         (log-info s "  add (signingkey . \"<fingerprint>\") to its user block in ~a"
                   "~/.config/heks-linux/git-settings.scm"))))
   (list (cons "The personal identity" (gitconfig-personal))
         (cons "The work identity" (gitconfig-work)))))

(define (install-git-config)
  "Write the whole Git configuration ecosystem into @code{git-config-dir}.

Four files are written from one call.  Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/git-settings.scm} first."
  (log-info s "Installing Git configuration ecosystem")
  (load-local-overrides '(heks-linux git) 'git-settings)
  (install-config-file! #:name (gitconfig-filename)
                        #:dir (git-config-dir)
                        #:contents (mk-rec-kv-conf-lines (gitconfig)
                                                         #:template spaced-equal-conf-pair))

  (install-config-file! #:name (gitconfig-personal-filename)
                        #:dir (git-config-dir)
                        #:contents (mk-rec-kv-conf-lines (gitconfig-personal)
                                                         #:template spaced-equal-conf-pair))

  (install-config-file! #:name (gitconfig-work-filename)
                        #:dir (git-config-dir)
                        #:contents (mk-rec-kv-conf-lines (gitconfig-work)
                                                         #:template spaced-equal-conf-pair))

  (install-config-file! #:name (gitignore-global-filename)
                        #:dir (git-config-dir)
                        #:contents (mk-lines gitignore-global))

  (warn-about-missing-signing-key)
  (log-success s "Installed Git configuration ecosystem"))
