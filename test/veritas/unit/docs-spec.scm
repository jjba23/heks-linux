;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the documentation itself.
;;
;; The manual is a directory of Org pages, and a page rots in ways nobody reads a
;; diff for: a link to a file that was renamed, a page that no table ever grows an
;; entry for, a title that was a heading and left the page starting at two stars.
;; Each of those is mechanical, so each is a test rather than a habit.
;;
;; The last suite is the one that keeps the instructions honest: Void is the
;; distribution this tree is written for, and a paragraph that tells a reader to
;; enable a unit or refresh a package manager this machine does not run is a
;; paragraph that sends them somewhere the tree has never been.

;;; Code:

(define-module (veritas unit docs-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux image)
  #:use-module (heks-linux installer)
  #:use-module (heks-linux keybindings)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux surface)
  #:use-module (heks-linux system)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; The pages that sit beside the manual, not in it.
(define manual-pages
  '("README.org" "HACKING.org"))

;; The words that describe a machine this tree does not run on: another init
;; system, another package manager, and the policy modules that go with them.
;; They are foreign in a page about Void, which is the path, and native in a page
;; about another target.  `target-pages' is every page that may legitimately name
;; them - the two Debian pages and the pages that map the targets - and the list
;; is written out rather than derived, so adding a page is a decision somebody
;; makes here.
(define foreign-words
  '("systemd" "systemctl" "openSUSE" "zypper" "SELinux" "Fedora"))

(define target-pages
  '("README.org"
    "docs/index.org"
    "docs/commands.org"
    "docs/installation.org"
    "docs/install-debian.org"
    "docs/debian-image.org"
    ;; The page that maps the two targets' snapshots: one program, one layout,
    ;; and two schedules - the runit loop and the systemd timer - which is the
    ;; question that page exists to answer.
    "docs/snapshots.org"
    ;; The upgrade page maps both targets for the same reason the snapshot one
    ;; does: one program, two schedules - the runit loop and the systemd timer -
    ;; and the difference is the question the page exists to answer.
    "docs/upgrades.org"
    ;; The sandbox page compares its backends, and one of them is another
    ;; target's: `systemd-run' hardens what systemd runs, which is Debian, and it
    ;; is named there to say why it lost rather than to instruct a Void machine to
    ;; run it.
    "docs/sandbox.org"))

;; What the page that installs Heks on Void may not tell a reader to run: the
;; other target's package manager and init tool.  A Void instruction that names
;; either is an instruction that stops at "command not found".
(define wrong-on-void-words
  '("apt-get" "apt install" "systemctl"))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path get-string-all))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in @var{haystack}, case folded."
  (not (eq? #f (string-contains-ci haystack needle))))

(define (pages)
  "Return every Org page under @file{docs/}, sorted."
  (map (lambda (name) (string-append "docs/" name))
       (scandir "docs/"
                (lambda (name) (string-suffix? ".org" name)))))

(define (file-links text)
  "Return the @code{file:} targets in @var{text}, without anchors or brackets.

A link is written @code{[[file:docs/x.org::#anchor][what a reader sees]]}, and
the part before @code{::} is the file.  A target ending in a slash is the
directory @code{[[file:docs/]]} means."
  (let ((pattern (make-regexp "\\[\\[file:([^]]+)\\]")))
    (let loop ((start 0) (found '()))
      (let ((match (regexp-exec pattern text start)))
        (if match
          (loop (match:end match)
                (cons (car (string-split (match:substring match 1) #\:))
                      found))
          (reverse found))))))

(define (dangling-links page)
  "Return the links in @var{page} that point at nothing, as PAGE LINK pairs.

Org resolves a link against the directory of the page that holds it, which is
what lets a page under @file{docs/} say @code{file:void-image.org}."
  (let ((directory (dirname page)))
    (filter-map (lambda (path)
                  (let ((resolved (if (string-prefix? "/" path)
                                    path
                                    (string-append directory "/" path))))
                    (and (not (file-exists? resolved))
                      (cons page path))))
                (file-links (slurp page)))))

(define (unlinked-pages)
  "Return the pages under @file{docs/} that the README never points at.

The README's table is how a page is found; a page nothing links to is a page only
its author knows about."
  (let ((readme (slurp "README.org")))
    (remove (lambda (page) (contains? readme (basename page))) (pages))))

(define (first-heading text)
  "Return the first line of @var{text} that starts a heading, or @code{#f}."
  (find (lambda (line) (string-prefix? "*" line))
        (string-split text #\newline)))

;; The tasks the instructions name that are not this repository's: heks-emacs
;; carries its own maak.scm, and the medium's wizard runs that task in that
;; checkout rather than this one.
(define foreign-tasks
  '("emacs-update"))

(define (maak-forms)
  "Return the top-level forms of @file{maak.scm}, as data.

The file is read rather than matched line by line: a docstring sits after an
argument list that may wrap over five lines, and the export list is a clause of
@code{define-module}, so the question is about the form and not the text."
  (call-with-input-file "maak.scm"
                        (lambda (port)
                          (let loop ((form (read port)) (found '()))
                            (if (eof-object? form)
                              (reverse found)
                              (loop (read port) (cons form found)))))))

(define (maak-exported-names)
  "Return every name @code{(maak)} exports, as a list of symbols.

This, and not the file's @code{define} forms, is what a reader's
@code{maak COMMAND} reaches: maak collects the exported procedures of the
module, so a name that is defined and not exported answers \"Unknown task\"
however many pages name it."
  (let ((clause (and=> (find (lambda (form)
                               (and (pair? form) (eq? (car form) 'define-module)))
                             (maak-forms))
                       (lambda (form) (member #:export (cdr form))))))
    (if clause
      (cadr clause)
      (error "docs-spec: maak.scm exports nothing, so no page can name a task"))))

(define (task-names)
  "Return every task a page may name, as a list of names."
  (map symbol->string (maak-exported-names)))

(define (procedure-docstrings)
  "Return @code{(NAME . DOCSTRING)} for every procedure @file{maak.scm} defines.

A name whose value is not a procedure is not a task - @code{elevation-refresh-seconds}
is a number the elevation tasks read - so it is not asked for a sentence."
  (filter-map (lambda (form)
                (and (memq (car form) '(define define*))
                  (pair? (cadr form))
                  (cons (car (cadr form))
                        (and (string? (caddr form)) (caddr form)))))
              (maak-forms)))

(define (undocumented-tasks)
  "Return the exported procedures that carry no docstring, as names.

A task without one is a blank row in @code{maak --list}: the listing is the
manual's index, and a row with no sentence is a command nobody can choose."
  (let ((docstrings (procedure-docstrings)))
    (filter-map (lambda (name)
                  (let ((entry (assq name docstrings)))
                    (and entry (not (cdr entry)) (symbol->string name))))
                (maak-exported-names))))

(define (named-tasks text)
  "Return the @code{maak COMMAND} names in @var{text}, in its own markup.

Only the names a page writes as a command count: @code{~maak x~} and
@code{=maak x=}.  The same words in prose - @code{guix install maak guile} - are
not a task and are not asked about."
  (let ((pattern (make-regexp "[~=]maak ([a-z][a-z0-9-]*)")))
    (let loop ((start 0) (found '()))
      (let ((match (regexp-exec pattern text start)))
        (if match
          (loop (match:end match) (cons (match:substring match 1) found))
          (reverse found))))))

(define (shape-cases)
  "Return the cases for the shape every page shares.

@code{#+title:} is what Org exports as the document title, @code{toc:nil} is
what keeps a long page from repeating its own headings at the top, and the back
link is what makes the manual a graph rather than eighteen dead ends."
  (list (assert-equal #:expect '()
          #:got (remove (lambda (page) (contains? (slurp page) "#+title:"))
                        (pages))
          #:name "Every page names itself with #+title")
        (assert-equal #:expect '()
          #:got (remove (lambda (page)
                          (string-prefix? "#+title:" (slurp page)))
                        (pages))
          #:name "And the title is the first thing in the file")
        (assert-equal #:expect '()
          #:got (remove (lambda (page) (contains? (slurp page) "#+options: toc:nil"))
                        (pages))
          #:name "Every page leaves the table of contents out")
        (assert-equal #:expect '()
          #:got (remove (lambda (page) (contains? (slurp page) "file:../README.org"))
                        (pages))
          #:name "Every page leads back to the README")
        (assert-equal #:expect '()
          #:got (filter (lambda (page)
                          (let ((heading (first-heading (slurp page))))
                            (and heading (string-prefix? "**" heading))))
                        (pages))
          #:name "No page starts its headings at two stars")))

(define (link-cases)
  "Return the cases for the links between the pages.

A moved page is a link that lies, and the lie is invisible until a reader follows
it.  The check runs over the README, the contributor's guide and every page under
@file{docs/}, and reports the page and the target, so the fix is one edit."
  (list (assert-equal #:expect '()
          #:got (append-map dangling-links (append manual-pages (pages)))
          #:name "Every file: link points at a file that is there")
        (assert-equal #:expect '()
          #:got (unlinked-pages)
          #:name "Every page is reachable from the README")))

(define (void-cases)
  "Return the cases for the distribution the instructions are written for.

Void is the path: runit for services, xbps for packages.  Three rules, and each
one is about a reader following an instruction rather than about a word:

- no page but the mapping ones names another distribution's init system or
  policy modules;
- the page that installs Heks on Void names neither apt nor systemctl, because
  either one is a command that stops at \"command not found\" on the machine that
  page is for;
- and every target is named where a reader chooses between them."
  (list (assert-equal #:expect '()
          #:got (filter-map (lambda (page)
                              (let ((text (slurp page)))
                                (and (not (member page target-pages))
                                  (any (lambda (word) (contains? text word))
                                       foreign-words)
                                  page)))
                            (append manual-pages (pages)))
          #:name "No page about Void names an init system or package manager Void does not use")
        (assert-equal #:expect '()
          #:got (filter (lambda (word)
                          (contains? (slurp "docs/install-void.org") word))
                        wrong-on-void-words)
          #:name "The Void install page tells a reader to run what Void runs")
        (assert-true (contains? (slurp "docs/install-void.org") "xbps-install")
          #:name "Its package manager is Void's own")
        (assert-true (contains? (slurp "README.org") "Void")
          #:name "And the README says which distribution that is")
        (assert-true (contains? (slurp "README.org") "Debian")
          #:name "And which one it runs on second")))

(define (command-cases)
  "Return the cases for the commands the manual hands a reader.

A page that says @code{maak something} and a task that no longer exists is the
worst kind of instruction: it reads as an answer and ends in \"Unknown task\".
The names are compared against the exported tasks of @file{maak.scm} - the ones
maak collects - and the ones that belong to another checkout are named above
rather than guessed at."
  (let ((known (append (task-names) foreign-tasks)))
    (list (assert-equal #:expect '()
            #:got (remove (lambda (name) (member name known))
                          (delete-duplicates
                           (append-map (compose named-tasks slurp)
                                       (append manual-pages (pages)))))
            #:name "Every maak command a page names is a task this tree exports")
          (assert-equal #:expect '()
            #:got (undocumented-tasks)
            #:name "And every task it exports says in one line what it does"))))

(define (heredoc page marker)
  "Return the body of the @code{tee MARKER ... <<'EOF'} block in @var{page}."
  (let* ((text (slurp page))
         (opening (string-append "tee " marker " >/dev/null <<'EOF'\n"))
         (start (string-contains text opening)))
    (and start
      (let* ((body-start (+ start (string-length opening)))
             (end (string-contains text "\nEOF" body-start)))
        (and end (string-append (substring text body-start end) "\n"))))))

(define (copy-cases)
  "Return the cases for the files a page tells a reader to type by hand.

@file{docs/install-void.org} writes the sysctl drop-in and the firewall as
heredocs, and the medium writes the same two from the modules.  A rule added to
one and not the other is a machine installed by hand that is missing it - which
is how the guest's DHCP rule could have been missing from the manual.
  "
  (list (assert-equal #:expect (image-hardening-conf)
          #:got (heredoc "docs/install-void.org"
                         "/etc/sysctl.d/60-heks-hardening.conf")
          #:name "The sysctl drop-in the page types is the module's text")
        (assert-equal #:expect (system-firewall-conf)
          #:got (heredoc "docs/install-void.org" "/etc/nftables.conf")
          #:name "And the firewall is the text the medium writes")))

(define (scheme-files dir)
  "Return every @file{.scm} file under @var{dir}, sorted."
  (append-map (lambda (name)
                (let ((path (format #f "~a/~a" dir name)))
                  (cond
                    [(file-is-directory? path) (scheme-files path)]
                    [(string-suffix? ".scm" name) (list path)]
                    [else '()])))
              (scandir dir (lambda (name) (not (string-prefix? "." name))))))

(define (file-forms path)
  "Return the top-level forms of @var{path}, as data."
  (call-with-input-file path
                        (lambda (port)
                          (let loop ((form (read port)) (found '()))
                            (if (eof-object? form)
                              (reverse found)
                              (loop (read port) (cons form found)))))))

(define (exported-procedures-without-docstring path)
  "Return the exported procedures of @var{path} that carry no docstring.

Only the exported ones: a helper inside a module is the module's own business,
and what a reader of the manual and a caller of the module can see is what has
to say in one line what it does.  A parameter and a record type are values and
not procedures, so they are not asked for a sentence.
  "
  (let* ((forms (file-forms path))
         (mod (find (lambda (form)
                      (and (pair? form) (eq? (car form) 'define-module)))
                    forms))
         (clause (and mod (member #:export (cdr mod))))
         (exports (if clause (cadr clause) '())))
    (filter-map (lambda (name)
                  (let ((definition
                          (find (lambda (form)
                                  (and (pair? form)
                                    (memq (car form) '(define define*))
                                    (pair? (cadr form))
                                    (eq? (car (cadr form)) name)))
                                forms)))
                    (and definition
                      (not (and (pair? (cddr definition))
                             (string? (car (cddr definition)))))
                      name)))
                exports)))

(define (docstring-cases)
  "Return the case for the sentences the modules' own callers read.

The manual's promise is that a procedure says in its first line what it does.
A module's docstring is that line for the program that calls it, so an export
with no docstring is a name nobody can choose without reading the body.
  "
  (assert-equal #:expect '()
    #:got (append-map (lambda (path)
                        (map (lambda (name)
                               (format #f "~a: ~a" path name))
                             (exported-procedures-without-docstring path)))
                      (scheme-files "src/heks-linux"))
    #:name "Every exported procedure of every module carries a docstring"))

(define (count-cases)
  "Return the case for the numbers the prose states about the tree.

A count in a paragraph is a claim like any other: the installer's screens were
called fourteen things in one place and eleven in another, and the wizard has
nineteen - so the number the page states is the number the code has, or the
suite says so.
  "
  (let ((steps (length (@@ (heks-linux installer) installer-screen-steps)))
        (text (call-with-input-file "docs/installation.org" get-string-all)))
    (assert-equal #:expect 19
      #:got steps
      #:name "installation.org says nineteen screens, so there are nineteen")
    (assert-true (not (eq? #f (string-contains text "it is nineteen screens")))
      #:name "And the page says so where it introduces the wizard")))

(define (files-suffixed directory suffix)
  "Return the names in @var{directory} that end in @var{suffix}."
  (scandir directory (lambda (name) (string-suffix? suffix name))))

(define (keybinding-reference-rows)
  "Return the rows the keyboard reference prints, its headers aside.

The reference is a page of tables - one per group, in two sessions - and a row
of it is a chord a person reads, which is not the number of verbs the table
declares: one binding carries a chord per layout and a second one for the
session it was also given to."
  (length (filter (lambda (line)
                    (and (string-prefix? "| " line)
                      (not (string-prefix? "| Key " line))))
                  (string-split (keybindings-org) #\newline))))

(define (vision-count-cases)
  "Return the case for the counts VISION.md states about the tree.

The page is the one a reader reaches before running anything, and none of its
numbers is printed by a command the way `docs/surfaces.org` is: a count in a
paragraph is a claim like any other, so the sentence the page writes is built
here from the count the tree has and asserted to be there.

The suite's own totals are deliberately not among them.  `maak test` prints
those on its last line (`global totals: ...`), and they differ by one suite
between a host with @command{gjs} and the container that runs the gate, because
@code{polkit-spec} runs its JavaScript only where gjs is on @env{PATH}."
  (let* ((vision (call-with-input-file "VISION.md" get-string-all))
         (modules (length (scheme-files "src/heks-linux")))
         (packages (length (scheme-files "src/heks-linux/packages")))
         (media (length (scheme-files "src/heks-linux/image")))
         (specs (length (files-suffixed "test/veritas/unit" "-spec.scm")))
         (pages (length (files-suffixed "docs" ".org")))
         (catalogues (length (files-suffixed "po" ".po")))
         (surfaces-count (length surfaces))
         (bindings (keybinding-reference-rows))
         (palettes (length (palette-names))))
    (for-each
     (lambda (phrase)
       (assert-true (not (eq? #f (string-contains vision phrase)))
         #:name (format #f "VISION.md states ~s, which is what the tree has"
                        phrase)))
     (list (format #f "~a module files" modules)
           (format #f "~a in `packages/`" packages)
           (format #f "~a in `image/`" media)
           (format #f "~a Veritas spec files" specs)
           (format #f "~a pages under `docs/`" pages)
           (format #f "~a message catalogues" catalogues)
           (format #f "~a palettes" palettes)
           (format #f "~a rows, each naming" surfaces-count)
           (format #f "~a rows, rendered" bindings)))))

(define docs-suite
  (suite "Documentation Suite"
    (test "The Numbers The Prose States Are The Tree's" (count-cases))
    (test "The Counts VISION States Are The Counts The Tree Has"
      (vision-count-cases))
    (test "Every Page Has The Shape Of A Page" (shape-cases))
    (test "The Pages Link To Things That Exist" (link-cases))
    (test "The Instructions Are Void's" (void-cases))
    (test "The Commands The Manual Names Exist" (command-cases))
    (test "The Files The Page Types Are The Tree's" (copy-cases))
    (test "Every Exported Procedure Says What It Does" (docstring-cases))))

(define (spec)
  (veritas-run docs-suite))
