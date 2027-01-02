;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; The manual as a website.
;;;
;;; The tree already has one projection of itself onto a screen: the pages under
;;; @file{docs/}, checked by @file{docs-spec.scm} for links, titles and task
;;; names.  This is the second one - those same Org files rendered to HTML - and
;;; it is a projection rather than another manuscript for the reason the surface
;;; table is one: a page written twice is a page that disagrees with itself.
;;;
;;; OrgWebAlchemy does the Org: it parses a real AST and renders it to HTML.
;;; What it cannot know is the six things that turn a directory of pages into a
;;; site, and they are all this module's:
;;;
;;; - *The wrap.* The manual is written for a 72-column reader, so a paragraph is
;;;   a run of lines and that is what Org means by a paragraph.  OrgWebAlchemy
;;;   reads one line as one paragraph, which is right for the line-oriented text
;;;   it was written against and wrong for a document - a sentence would become
;;;   six paragraphs and a link broken across two lines would become two
;;;   brackets nobody can click.  `website-unwrap' joins a paragraph's lines
;;;   back into the one line it was written as, dedents a block marker written
;;;   inside a list item, and leaves a src block exactly as it was typed.
;;;
;;; - *The quotes.* A quote block's body is one string to OrgWebAlchemy, which
;;;   renders what stands before the first blank line; a quote that argues in
;;;   two paragraphs would arrive as one sentence.  `website-split-quotes'
;;;   writes each paragraph as a block of its own, so the reader gets all of it.
;;;
;;; - *The links.* A link in the manual names a file: `file:docs/x.org', or
;;;   `file:../README.org' from a page under @file{docs/}.  On the site those are
;;;   pages, so a link becomes the page it points at and an anchor survives the
;;;   move - the source is resolved against the page it is written in and mapped
;;;   through the page table.  An image is served at the path it already has.
;;;
;;; - *The anchors Org wrote down.* A heading that carries a `:CUSTOM_ID:' is
;;;   anchored by that id, which is what every link into the section points at;
;;;   the drawer itself is read for the id and is not rendered as a paragraph of
;;;   colons.
;;;
;;; - *The backticks.* The manual writes inline code with a backtick where Org's
;;;   own are `~code~' and `=verbatim='; a backticked span becomes the Org code
;;;   Org means, and one holding a tilde is written verbatim because that tilde
;;;   is a path.
;;;
;;; - *The frame, the outline and the ink.* A `<title>`, a sidebar built from
;;;   the page table, a header that reaches the front door and a footer that
;;;   names the licence - hygguile components painted with Olive CSS utilities,
;;;   so the site is built the way the desktop's own screens are.  The page's
;;;   title is its one first-level heading: a page whose own first heading
;;;   already says those words keeps it, and every other one has its headings
;;;   moved a level down by `website-demote-headings'.  The stylesheet is that
;;;   framework's sheet pruned to the classes the built pages name, with the
;;;   ink in @file{resources/site/style.css} written after it for the prose,
;;;   which OrgWebAlchemy renders as bare tags with no class to paint.
;;;
;;; The site is written into @file{dist/site} by `maak website', and `maak
;;; deploy' puts it beside the API reference on the machine that serves the
;;; site.  Nothing here is installed on a machine: it is the documentation's own
;;; build, like `maak docs'.

;;; Code:

(define-module (heks-linux website)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (orgwebalchemy html)
  #:use-module (orgwebalchemy peg)
  #:use-module (hygguile hygguile)
  #:use-module (hygguile sxml)
  ;; The stylesheet: Olive's own generator and its pruner.  Selected name by
  ;; name - `(olive-css main)' exports the whole framework's vocabulary, and a
  ;; module that took all of it would shadow half the tree's.
  #:use-module ((olive-css main) #:select (write-css-to-file))
  #:use-module ((olive-css builds) #:select (build-css))
  #:use-module ((olive-css tree-shaking) #:select (tree-shake))
  #:use-module (heks-linux prelude)
  #:export (website-groups
            website-links
            website-assets
            website-releases
            website-release-heading
            website-feed
            website-output
            website-title
            website-metadata
            website-unwrap
            website-code-spans
            website-rewrite-links
            website-link-target
            website-page-html
            website-build
            main))

;; ===========================================
;; What the site is made of
;; ===========================================

;;; The pages, grouped the way @file{docs/index.org} groups them.  The group is
;;; the sidebar's heading and the pair is `(SOURCE . OUTPUT)': the Org file that
;;; is read and the HTML file that is written.  Every page sits at the site's
;;; root, so a link between two pages is a file name and an anchor is never more
;;; than a page away.
;;;
;;; The list is data rather than a walk of @file{docs/} for one reason: the order
;;; of a manual is an editorial decision and a directory listing has no opinion.
;;; A page under @file{docs/} that nobody wrote a row for fails the suite, which
;;; is what stops the table drifting from the directory.
(define website-groups
  '(("The manual"
     ("README.org" . "index.html")
     ("docs/download.org" . "download.html")
     ("docs/index.org" . "manual.html")
     ("NEWS.org" . "news.html"))
    ("Start here"
     ("docs/installation.org" . "installation.html")
     ("docs/install-void.org" . "install-void.html")
     ("docs/install-debian.org" . "install-debian.html")
     ("docs/portable.org" . "portable.html")
     ("docs/snapshots.org" . "snapshots.html")
     ("docs/upgrades.org" . "upgrades.html")
     ("docs/commands.org" . "commands.html")
     ("docs/how-it-works.org" . "how-it-works.html")
     ("docs/configuration.org" . "configuration.html")
     ("docs/troubleshooting.org" . "troubleshooting.html"))
    ("The desktop"
     ("docs/desktop.org" . "desktop.html")
     ("docs/welcome.org" . "welcome.html")
     ("docs/bar.org" . "bar.html")
     ("docs/capture.org" . "capture.html")
     ("docs/media.org" . "media.html")
     ("docs/keybindings.org" . "keybindings.html")
     ("docs/kitty.org" . "kitty.html")
     ("docs/mime-types.org" . "mime-types.html")
     ("docs/palettes.org" . "palettes.html")
     ("docs/eca.org" . "eca.html")
     ("docs/model.org" . "model.html")
     ("docs/guides.org" . "guides.html"))
    ("The machine"
     ("docs/void-image.org" . "void-image.html")
     ("docs/debian-image.org" . "debian-image.html")
     ("docs/users.org" . "users.html")
     ("docs/surfaces.org" . "surfaces.html")
     ("docs/distrobox.org" . "distrobox.html")
     ("docs/sandbox.org" . "sandbox.html")
     ("docs/about-ssh.org" . "about-ssh.html"))
    ("What it is for"
     ("docs/philosophy.org" . "philosophy.html")
     ("docs/contributing.org" . "contributing.html")
     ("docs/website.org" . "website.html")
     ("HACKING.org" . "hacking.html")
     ("packaging/README.org" . "packaging.html"))))

;;; The things the pages point at that are not pages.  A directory is copied
;;; whole.
;;;
;;; The three files at the end are the ones the manual links to by name and that
;;; are not prose it renders: the licence a page points at for the full text, the
;;; AI policy the README quotes a line of, and the vision the philosophy page
;;; argues from.  They are served as they are rather than written twice.
(define website-assets
  '("logo.svg"
    "badges"
    "resources/img"
    "resources/diagrams"
    "LICENSE"
    "AI_POLICY.md"
    "VISION.md"))

(define (website-links)
  "Return every page of the site as a @code{(SOURCE . OUTPUT)} pair."
  (append-map (lambda (group) (cdr group)) website-groups))

(define (website-output source)
  "Return the HTML file SOURCE is written as, or @code{#f} when it is no page."
  (let ((found (assoc source (website-links))))
    (and found (cdr found))))

;; ===========================================
;; Reading a page
;; ===========================================

(define (website-slurp path)
  "Return the whole of PATH as a string."
  (call-with-input-file path get-string-all))

(define (website-basename path)
  "Return PATH's last segment: the file's own name, without its directory."
  (let ((segments (string-split path #\/)))
    (list-ref segments (- (length segments) 1))))

(define (website-keyword-line line)
  "Return @code{(KEY . VALUE)} when LINE is an Org keyword line, or @code{#f}."
  (let ((match (string-match "^[ \t]*#\\+([A-Za-z0-9_-]+):[ \t]*(.*)$" line)))
    (and match
      (cons (string-downcase (match:substring match 1))
            (string-trim-both (match:substring match 2))))))

(define website-instruction-keys
  '("title" "subtitle" "author" "email" "options" "language" "description"
    "keywords" "attr_html" "html_head"))

(define (website-metadata text)
  "Return the keyword alist at the head of TEXT, as @code{(KEY . VALUE)} pairs.

The keywords before a page begins are instructions - its title, its options -
and the alist is what the frame reads; the rest of the file is its body."
  (let loop ((lines (string-split text #\newline)) (found '()))
    (if (null? lines)
      (reverse found)
      (let ((keyword (website-keyword-line (car lines))))
        (cond
          [(and keyword
             (not (string-prefix? "begin_" (car keyword)))
             (not (string-prefix? "end_" (car keyword))))
           (loop (cdr lines) (cons keyword found))]
          [(string-null? (string-trim-both (car lines)))
           (loop (cdr lines) found)]
          [else (reverse found)])))))

(define (website-strip-instructions text)
  "Return TEXT without the @code{#+title:}-shaped lines HTML does not show."
  (string-join
   (remove (lambda (line)
             (let ((keyword (website-keyword-line line)))
               (and keyword (member (car keyword) website-instruction-keys))))
           (string-split text #\newline))
   "\n"))

(define (website-strip-drawers text)
  "Return TEXT without its @code{:PROPERTIES:} ... @code{:END:} drawers.

A drawer is Org's bookkeeping: the manual uses it for the @code{:CUSTOM_ID:} that
anchors a heading, and OrgWebAlchemy - which parses the document rather than a
drawer - would render it as a paragraph of colons.  The ids are read out by
`website-custom-ids' before the drawer goes."
  (let loop ((lines (string-split text #\newline)) (drawer? #f) (out '()))
    (cond
      [(null? lines) (string-join (reverse out) "\n")]
      [drawer?
        (loop (cdr lines)
              (not (string=? (string-trim-both (car lines)) ":END:"))
              out)]
      [(string=? (string-trim-both (car lines)) ":PROPERTIES:")
       (loop (cdr lines) #t out)]
      [else (loop (cdr lines) #f (cons (car lines) out))])))

(define (website-custom-ids text)
  "Return the @code{(ANCHOR . CUSTOM-ID)} pairs TEXT's headings declare.

ANCHOR is the id the renderer would give the heading's own text; the custom id is
what the author wrote, which is what every link to that heading already points
at.  Renaming the heading is then one edit rather than a hunt through the
manual, which is the whole reason Org has the keyword."
  (let ((heading-pattern "^\\*+[ \t]+(.*)$")
        (custom-pattern "^[ \t]*:CUSTOM_ID:[ \t]*(.+)$"))
    (let loop ((lines (string-split text #\newline)) (heading #f) (found '()))
      (if (null? lines)
        (reverse found)
        (let* ((line (car lines))
               (heading-match (string-match heading-pattern line))
               (custom-match (string-match custom-pattern line)))
          (cond
            [heading-match
              (loop (cdr lines)
                    (org-anchor (string-trim-both
                                 (match:substring heading-match 1)))
                    found)]
            [(and custom-match heading)
             (loop (cdr lines)
                   #f
                   (cons (cons heading
                               (string-trim-both (match:substring custom-match 1)))
                         found))]
            [else (loop (cdr lines) heading found)]))))))

(define (website-remap-anchor html pair)
  "Return HTML with the heading anchored by PAIR's custom id instead."
  (regexp-substitute/global
   #f
   (format #f "id=\"~a\"" (regexp-quote (car pair)))
   html
   'pre
   (format #f "id=\"~a\"" (cdr pair))
   'post))

(define (website-title source)
  "Return the title SOURCE's own @code{#+title:} gives it.

A page with no title is named after its file, which is a name the sidebar can
still print; a missing file is an error rather than an empty title."
  (let* ((text (website-slurp source))
         (metadata (website-metadata text)))
    (or (assoc-ref metadata "title")
      (website-basename source))))

;; ===========================================
;; The wrap
;; ===========================================

;;; Blocks whose content is what it is: a shell command, a table drawn in text,
;;; a verse.  A quote is not one of them - its content is prose and is wrapped
;;; like every other paragraph.
(define website-literal-blocks '("src" "example" "export" "verse" "comment"))

(define (website-block-marker line)
  "Return @code{(BEGIN? . NAME)} when LINE opens or closes a block, or #f."
  (let ((match (string-match
                "^[ \t]*#\\+(begin|end)_([A-Za-z0-9_-]+)"
                line)))
    (and match
      (cons (string=? (match:substring match 1) "begin")
            (string-downcase (match:substring match 2))))))

(define (website-line-kind trimmed)
  "Return what kind of Org line TRIMMED is, as a symbol.

The kinds are what the wrap has to tell apart: a blank line ends a paragraph, a
bullet can be continued by the next line, and everything else - a heading, a
table row, a keyword, a fixed-width line, a separator - begins something of its
own and is never a continuation."
  (cond
    [(string-null? trimmed) 'blank]
    [(string-match "^\\*+ " trimmed) 'heading]
    [(string-prefix? "#" trimmed) 'keyword]
    [(string-prefix? "|" trimmed) 'table]
    [(or (string-prefix? ": " trimmed) (string=? trimmed ":")) 'fixed]
    [(string-match "^[-+] " trimmed) 'bullet]
    [(string-match "^\\* " trimmed) 'bullet]
    [(string-match "^[0-9]+[.)] " trimmed) 'bullet]
    [(string-match "^-----" trimmed) 'separator]
    [(string-prefix? "[fn:" trimmed) 'footnote]
    [else 'text]))

(define (website-unwrap text)
  "Return TEXT with the hard-wrapped lines of its prose joined.

The manual is written for a reader with a 72-column window, and Org says a run of
lines is one paragraph.  OrgWebAlchemy parses a line at a time, so the wrap is
undone here: a paragraph becomes one line, a bullet and its indented
continuations become one bullet, and a src, example, verse or export block is
left exactly as it was typed.

A block marker is dedented.  Org ends a list item at a block that is indented
inside it and OrgWebAlchemy never sees an indented marker at all, so a command
the manual shows inside a numbered step would otherwise arrive as the text
`#+begin_src shell' - the one thing a reader cannot paste."
  (let loop ((lines (string-split text #\newline))
             (block #f)
             (joinable? #f)
             (out '()))
    (if (null? lines)
      (string-join (reverse out) "\n")
      (let* ((line (car lines))
             (trimmed (string-trim-both line))
             (marker (website-block-marker line)))
        (cond
          [block
            (loop (cdr lines)
                  (if (and marker
                        (not (car marker))
                        (string=? (cdr marker) block))
                    #f
                    block)
                  #f
                  (cons (if marker trimmed line) out))]
          [(or (and marker (car marker)) #f)
           ;; A block is only literal when its name says so; a quote's content
           ;; is prose and is wrapped like any other paragraph.
           (loop (cdr lines)
                 (if (member (cdr marker) website-literal-blocks)
                   (cdr marker)
                   #f)
                 #f
                 (cons trimmed out))]
          [else
            (let ((kind (website-line-kind trimmed)))
              (cond
                [(eq? kind 'blank) (loop (cdr lines) #f #f (cons "" out))]
                [(eq? kind 'text)
                 (if joinable?
                   (loop (cdr lines)
                         #f
                         #t
                         (cons (string-append (car out) " " trimmed)
                               (cdr out)))
                   (loop (cdr lines) #f #t (cons trimmed out)))]
                [else
                  (loop (cdr lines) #f (eq? kind 'bullet) (cons line out))]))])))))

(define (website-paragraphs lines)
  "Return LINES split into paragraphs: a list of lists of lines."
  (let loop ((rest lines) (current '()) (out '()))
    (cond
      [(null? rest) (reverse (if (pair? current) (cons (reverse current) out) out))]
      [(string-null? (string-trim-both (car rest)))
       (loop (cdr rest) '() (if (pair? current) (cons (reverse current) out) out))]
      [else (loop (cdr rest) (cons (car rest) current) out)])))

(define (website-split-quotes text)
  "Return TEXT with every quote of several paragraphs written as one quote each.

OrgWebAlchemy takes a quote block's body as one string and renders what comes
before its first blank line, so a quote that argues in two paragraphs arrives as
one sentence and the reader is never told what the other said.  Each paragraph
becomes a block of its own here: two quotes in a row read as one quote, and no
word of the author's is dropped on the way to the page.

A paragraph that carries a block marker - a command shown inside a quote - is
left outside the quotation.  A quote's body is inline text to the renderer, so a
source block written inside one is a command the reader would be handed as
prose."
  (let loop ((lines (string-split text #\newline)) (body #f) (out '()))
    (if (null? lines)
      (string-join (reverse (if body (append (reverse body) out) out)) "\n")
      (let* ((line (car lines))
             (marker (website-block-marker line)))
        (cond
          [(and marker (string=? (cdr marker) "quote"))
           (if (car marker)
             (loop (cdr lines) '() out)
             (loop (cdr lines)
                   #f
                   (append (reverse
                            (append-map
                             (lambda (paragraph)
                               (if (any website-block-marker paragraph)
                                 (append paragraph (list ""))
                                 (append (list "#+begin_quote")
                                         paragraph
                                         (list "#+end_quote" ""))))
                             (website-paragraphs (reverse body))))
                           out)))]
          [body (loop (cdr lines) (cons line body) out)]
          [else (loop (cdr lines) #f (cons line out))])))))

;; ===========================================
;; The links
;; ===========================================

(define (website-normalize-path path)
  "Return PATH with its @file{.} and @file{..} segments resolved.

The result has no leading slash: it is a path from the site's root, which is
where every page is written."
  (let loop ((parts (string-split path #\/)) (out '()))
    (cond
      [(null? parts) (string-join (reverse out) "/")]
      [(member (car parts) '("" ".")) (loop (cdr parts) out)]
      [(string=? (car parts) "..")
       (loop (cdr parts) (if (pair? out) (cdr out) out))]
      [else (loop (cdr parts) (cons (car parts) out))])))

(define (website-relative-directory source)
  "Return the directory SOURCE's links are resolved against."
  (let ((directory (dirname source)))
    (if (string=? directory ".") "" directory)))

(define (website-search-fragment search page)
  "Return the fragment a @code{::} search asks for, or the empty string.

An Org link names a place inside a page in one of two ways: @code{::#id}, which
is the id already, and @code{::*Heading}, which is the anchor the heading is
rendered with - the same @code{org-anchor} the renderer gives it, so the link
and the heading cannot disagree.  PAGE is the file the link points at: when the
heading there declares a @code{:CUSTOM_ID:}, that id is the anchor the heading is
written with, so the link goes to it rather than to the one its title implies."
  (cond
    [(not search) ""]
    [(string-prefix? "#" search) search]
    [(string-prefix? "*" search)
     (let* ((anchor (org-anchor (string-trim-both (substring search 1))))
            (declared (and (file-exists? page)
                        (assoc-ref (website-custom-ids (website-slurp page))
                                   anchor))))
       (format #f "#~a" (or declared anchor)))]
    [else ""]))

(define (website-link-target target source)
  "Return what the Org link TARGET becomes when SOURCE is rendered into the site.

A URL, a link into the same page and a heading inside it are already what the
reader wants and are given back untouched.  A file is resolved against the page
that names it, mapped through the page table when it is a page, and left at the
path it has when it is an image or a diagram - which is where the site serves
it.  A link to a directory is the link to that directory's @file{index.org}
page, which is what @code{[[file:docs/][docs/]]} means on a site whose pages all
sit at the root."
  (let* ((split (string-contains target "::"))
         (path (if split (substring target 0 split) target))
         (search (if split (substring target (+ split 2)) #f)))
    (cond
      [(string-contains path "://") target]
      [(string-prefix? "#" path) target]
      [(string-prefix? "*" path) target]
      [else
        (let* ((bare (if (string-prefix? "file:" path) (substring path 5) path))
               (resolved (website-normalize-path
                          (if (string-prefix? "/" bare)
                            bare
                            (format #f "~a/~a"
                                    (website-relative-directory source)
                                    bare))))
               (page (or (website-output resolved)
                       (and (file-exists? resolved)
                         (website-output (format #f "~a/index.org" resolved))))))
          (format #f "file:~a~a" (or page resolved)
                  (website-search-fragment search resolved)))])))

(define (website-rewrite-line line source)
  "Return LINE with every local Org link mapped to the site's own target."
  (regexp-substitute/global
   #f
   "\\[\\[([^][]+)\\](\\[[^]]*\\])?\\]"
   line
   'pre
   (lambda (match)
     (let ((target (match:substring match 1))
           (description (match:substring match 2)))
       (format #f "[[~a]~a]"
               (website-link-target target source)
               (or description ""))))
   'post))

(define (website-map-prose text line-fn)
  "Return TEXT with LINE-FN applied to every line that is not inside a block.

A src, example, verse, export or comment block holds what was typed, so what a
line in one means is the program's business and not the site's: a link in a
shell example is an example of a link, and a backtick in a command is the
command's own quoting."
  (let loop ((lines (string-split text #\newline))
             (block #f)
             (out '()))
    (if (null? lines)
      (string-join (reverse out) "\n")
      (let* ((line (car lines))
             (marker (website-block-marker line)))
        (cond
          [block
            (loop (cdr lines)
                  (if (and marker
                        (not (car marker))
                        (string=? (cdr marker) block))
                    #f
                    block)
                  (cons line out))]
          [(and marker (car marker) (member (cdr marker) website-literal-blocks))
           (loop (cdr lines) (cdr marker) (cons line out))]
          [else
            (loop (cdr lines) #f (cons (line-fn line) out))])))))

(define (website-rewrite-links text source)
  "Return TEXT with its local links pointing at the pages the site serves."
  (website-map-prose text (lambda (line) (website-rewrite-line line source))))

(define (website-backtick-code line)
  "Return LINE with its backticked spans written as the Org code Org means.

The manual, and the notes above all, write inline code with the backtick - the
convention every other repository in the collection uses - and Org's own is
@code{~...~} or @code{=...=}.  OrgWebAlchemy reads the two Org ones and not the
backtick, so a paragraph about @command{dnsmasq} arrived with the backticks
printed around the word.  A span that holds a tilde is written verbatim, because
a tilde inside code is a path - @file{~/.config/x} - and not the delimiter
Org would read it as."
  (regexp-substitute/global
   #f
   "`([^`]+)`"
   line
   'pre
   (lambda (match)
     (let ((text (match:substring match 1)))
       (cond
         [(not (string-contains text "~")) (format #f "~a~a~a" "~" text "~")]
         [(not (string-contains text "=")) (format #f "=~a=" text)]
         [else (match:substring match 0)])))
   'post))

(define (website-code-spans text)
  "Return TEXT with the backticks the manual writes inline code with converted."
  (website-map-prose text website-backtick-code))

;; ===========================================
;; The releases, as a feed
;; ===========================================

(define website-base-url
  "https://jointhefreeworld.org/heks-linux/")

(define (website-release-heading line)
  "Return @code{(VERSION . TITLE)} when LINE heads a release, or @code{#f}.

A release in the notes is a heading at column zero: `* 11.22.0 — what it is
about'.  The version and the dash are what tell it from a heading inside a
release."
  (let ((match (string-match "^\\* ([0-9]+\\.[0-9]+\\.[0-9]+) — (.+)$" line)))
    (and match
      (cons (match:substring match 1) (string-trim-both (match:substring match 2))))))

(define (website-releases text)
  "Return the releases in the notes TEXT, newest first.

Each release is @code{(VERSION TITLE DATE SECTION)}: DATE is what the
@code{Released ...} line under the heading says, or @code{#f} when the notes
have none, and SECTION is everything under the heading up to the next one."
  (let loop ((lines (string-split text #\newline))
             (version #f)
             (title #f)
             (date #f)
             (section '())
             (out '()))
    (define (finished)
      (if version
        (cons (list version title date
                    (string-trim-both (string-join (reverse section) "\n")))
              out)
        out))
    (if (null? lines)
      (reverse (finished))
      (let* ((line (car lines))
             (heading (website-release-heading line)))
        (cond
          [heading
            (loop (cdr lines) (car heading) (cdr heading) #f '() (finished))]
          [(and version (string-prefix? "Released " line))
           ;; The line ends in a full stop - "Released 2026-12-16." - and a date
           ;; with a full stop on it is not a date an Atom entry can carry.
           (loop (cdr lines) version title
                 (string-trim-both (substring line 9) (char-set #\. #\space))
                 section out)]
          [(and version (string-prefix? "* " line))
           ;; A top-level heading that is not a release ends the one before it.
           (loop (cdr lines) #f #f #f '() (finished))]
          [version (loop (cdr lines) version title date (cons line section) out)]
          [else (loop (cdr lines) version title date section out)])))))

(define (website-feed-date date fallback)
  "Return DATE as the timestamp an Atom entry wants, or FALLBACK when it has none.

An entry that cannot say when it was written says when the newest one was: an
Atom reader sorts by that timestamp, and filing this year's notes under the
start of time would put them below a release from 2027."
  (let ((day (if (and date (string-match "^[0-9]+-[0-9]+-[0-9]+$" date))
               date
               fallback)))
    (if day (format #f "~aT00:00:00Z" day) "1970-01-01T00:00:00Z")))

(define (website-feed-entry release fallback)
  "Return RELEASE as one Atom @code{<entry>, dated FALLBACK when it has no date.

The content is the section NEWS.org writes, rendered the way the page renders
it - so a feed reader and `news.html` show the same prose, and a link in one is
a link in the other."
  (let ((version (first release))
        (title (second release))
        (date (third release))
        (section (fourth release)))
    (string-append
     "  <entry>\n"
     (format #f "    <title>~a — ~a</title>\n" version (website-escape title))
     (format #f "    <link rel=\"alternate\" type=\"text/html\" href=\"~anews.html\"/>\n"
             website-base-url)
     (format #f "    <id>tag:jointhefreeworld.org,2026:heks-linux/release-~a</id>\n"
             version)
     (format #f "    <updated>~a</updated>\n" (website-feed-date date fallback))
     (format #f "    <content type=\"html\">~a</content>\n"
             (website-escape (website-org-html section "NEWS.org")))
     "  </entry>\n")))

(define (website-feed)
  "Return the release notes as an Atom feed: one entry per release, newest first.

A distro is read by people who follow it rather than visit it, and a feed of
the same sections `news.html` prints costs nothing to serve: `NEWS.org` is
already the list."
  (let* ((releases (website-releases (website-slurp "NEWS.org")))
         (newest (if (pair? releases) (third (car releases)) #f)))
    (string-append
     "<?xml version=\"1.0\" encoding=\"utf-8\"?>\n"
     "<feed xmlns=\"http://www.w3.org/2005/Atom\">\n"
     "  <title>Heks GNU/Linux — release notes</title>\n"
     (format #f "  <link rel=\"alternate\" type=\"text/html\" href=\"~anews.html\"/>\n"
             website-base-url)
     (format #f "  <link rel=\"self\" type=\"application/atom+xml\" href=\"~anews.xml\"/>\n"
             website-base-url)
     "  <id>tag:jointhefreeworld.org,2026:heks-linux/news</id>\n"
     (format #f "  <updated>~a</updated>\n" (website-feed-date newest newest))
     "  <author><name>Josep Bigorra</name><email>jjbigorra@gmail.com</email></author>\n"
     (string-join (map (lambda (release)
                         (website-feed-entry release newest))
                       releases)
                  "")
     "</feed>\n")))

;; ===========================================
;; The frame
;; ===========================================

(define (website-escape text)
  "Return TEXT with the characters HTML reserves replaced by entities."
  (string-concatenate
   (map (lambda (character)
          (case character
            [(#\&) "&amp;"]
            [(#\<) "&lt;"]
            [(#\>) "&gt;"]
            [(#\") "&quot;"]
            [else (string character)]))
        (string->list text))))

;; ===========================================
;; The pictures
;; ===========================================

(define (website-attr-pairs line)
  "Return the attribute alist an @code{#+attr_html:} LINE asks for.

@code{:width 900 :alt the installer's screens} is two pairs, and a value runs
to the next key, so an alt text holds the spaces the author wrote."
  (let ((text (or (cdr (website-keyword-line line)) "")))
    (let loop ((offset 0) (out '()))
      (let ((match (string-match ":([A-Za-z0-9_-]+)[ \t]+" text offset)))
        (if match
          (let* ((key (string-downcase (match:substring match 1)))
                 (start (match:end match))
                 (next (string-match ":[A-Za-z0-9_-]+[ \t]+" text start))
                 (end (if next (match:start next) (string-length text))))
            (loop end
                  (cons (cons key (string-trim-both (substring text start end)))
                        out)))
          (reverse out))))))

(define (website-image-link line)
  "Return the picture LINE links, or @code{#f} when it links something else.

An Org image is a link of its own on a line with nothing beside it: a badge, a
screenshot, a diagram.  Its target ends in the suffix of a format a browser
draws, which is what tells it from the page links between the prose."
  (let ((match (string-match "^[ \t]*\\[\\[([^][]+)\\]\\][ \t]*$" line)))
    (and match
      (let ((target (match:substring match 1)))
        (and (string-match "\\.(svg|png|jpe?g|gif|webp)$" target) target)))))

(define (website-image-source target source)
  "Return the @code{src} the site writes for the picture TARGET in SOURCE."
  (let ((resolved (website-link-target target source)))
    (if (string-prefix? "file:" resolved) (substring resolved 5) resolved)))

(define (website-image-attributes text source)
  "Return the @code{(SRC . ATTRIBUTES)} pairs TEXT asks its pictures for.

Each @code{#+attr_html:} line describes the picture below it - the next line
that is one names which - and the pair is keyed by the @code{src} the site
writes for it, which is what the HTML can be matched on afterwards.  A line
that is neither blank nor a picture ends the wait: the keyword belonged to
what stands in its place, and that was not a picture."
  (let loop ((lines (string-split text #\newline)) (pending #f) (out '()))
    (if (null? lines)
      (reverse out)
      (let* ((line (car lines))
             (keyword (website-keyword-line line))
             (picture (and pending (website-image-link line))))
        (cond
          [(and keyword (string=? (car keyword) "attr_html"))
           (loop (cdr lines) (website-attr-pairs line) out)]
          [picture
            (loop (cdr lines) #f
                  (cons (cons (website-image-source picture source) pending) out))]
          [(string-null? (string-trim-both line))
           (loop (cdr lines) pending out)]
          [else (loop (cdr lines) #f out)])))))

(define (website-image-tag tag attributes)
  "Return the @code{<img>} TAG with ATTRIBUTES written into it.

An attribute the tag carries already is replaced - the renderer's alt is the
file name - and one it does not is written before the tag closes."
  (let* ((empty? (string-suffix? "/>" tag))
         (close (if empty? " />" ">"))
         (open (string-trim-right
                (substring tag 0 (- (string-length tag) (string-length close)))
                #\space)))
    (string-append
     (fold (lambda (pair html)
             (let* ((name (car pair))
                    (written (format #f " ~a=\"~a\"" name
                                     (website-escape (cdr pair))))
                    (match (string-match
                            (format #f " ~a=\"[^\"]*\"" (regexp-quote name))
                            html)))
               (if match
                 (regexp-substitute #f match 'pre written 'post)
                 (string-append html written))))
           open
           attributes)
     close)))

(define (website-apply-image-attributes html pictures)
  "Return HTML with the width and the alt PICTURES asks its images for."
  (regexp-substitute/global
   #f
   "<img[ \t]+src=\"([^\"]*)\"[^>]*>"
   html
   'pre
   (lambda (match)
     (let* ((tag (match:substring match 0))
            (attributes (assoc-ref pictures (match:substring match 1))))
       (if attributes (website-image-tag tag attributes) tag)))
   'post))

(define (website-org-html text source)
  "Return TEXT, an Org page, as the HTML fragment that sits in the site."
  (let ((pictures (website-image-attributes text source)))
    (website-apply-image-attributes
     (fold (lambda (pair html) (website-remap-anchor html pair))
           (org->html (website-code-spans
                       (website-rewrite-links
                        (website-split-quotes
                         (website-unwrap
                          (website-strip-drawers
                           (website-strip-instructions text))))
                        source)))
           (website-custom-ids text))
     pictures)))

;;; The page around the page: a bar across the top, the manual's groups down the
;;; side, the licence at the bottom.  It is built from hygguile components and
;;; painted with Olive CSS utilities - the same framework the desktop's own
;;; screens are built from - so the site is one more surface drawn in the tree's
;;; ink rather than a second stylesheet with a second set of class names.
;;;
;;; What Olive cannot paint is the prose: OrgWebAlchemy renders a page as bare
;;; tags, with no class for a rule to hang on, so `resources/site/style.css'
;;; dresses that half in the terminal the site is read in.

(define (website-render tree)
  "Return TREE, an SXML node, as the HTML string a page carries."
  (with-output-to-string (lambda () (sxml->xml tree))))

;;; The doors out of every page, as `(LABEL . PAGE)' pairs.  The source is a URL
;;; and the rest are pages of the site beside this one.
(define website-sections
  '(("Download" . "download.html")
    ("Install" . "installation.html")
    ("Manual" . "manual.html")
    ("Releases" . "news.html")
    ("Contributing" . "contributing.html")
    ("Source" . "https://github.com/jjba23/heks-linux")))

;;; The ink a link of the bar or of the sidebar is painted in.
(define website-link-classes
  '(no-underline px-2 py-1 rounded-lg font-mono text-md
                 text-mantis-300 hover:bg-onyx-700 hover:text-mantis-100))

(define (website-header)
  "Return the site's header: the mark, the name and the doors out."
  (website-render
   `(header (@ (class ,(mk-class '(hg-site-header
                                   flex flex-wrap items-center justify-between
                                   gap-3 w-full px-4 py-3
                                   sticky top-0 z-20
                                   border-b border-mantis-900
                                   bg-onyx-900))))
            (a (@ (href "index.html")
                  (class ,(mk-class '(flex items-center gap-2 no-underline
                                           font-mono font-bold text-lg
                                           text-mantis-100))))
               ,@(img #:src "logo.svg"
                      #:alt ""
                      #:width 36
                      #:height 36
                      #:shadow '()
                      #:rounding '(rounded-lg))
               ;; The name is the prompt of the shell this site pretends to be:
               ;; a `$' in the dim phosphor and the machine's name in the bright
               ;; one, which is the first thing a terminal shows and the one
               ;; place the visitor is told what kind of page this is.
               (span (span (@ (class "hg-prompt")) "$ ")
                     "heks-linux"))
            (nav (@ (class ,(mk-class '(flex flex-wrap items-center gap-2)))
                    (aria-label "The project"))
                 ,@(append-map
                    (lambda (link)
                      (nav-link (car link)
                                #:href (cdr link)
                                #:classes website-link-classes))
                    website-sections)))))

(define (website-nav current)
  "Return the sidebar: every page of the manual, grouped, CURRENT marked."
  (website-render
   `(nav (@ (class ,(mk-class '(hg-site-nav flex flex-col gap-2
                                            w-full md:w-64 shrink-0
                                            md:sticky md:top-20
                                            text-sm)))
            (aria-label "The manual"))
         ,@(append-map
            (lambda (group)
              `((h2 (@ (class ,(mk-class '(font-mono font-bold uppercase
                                                     tracking-wide text-sm
                                                     m-0 mt-2 text-mantis-900))))
                    ,(car group))
                (ol (@ (class ,(mk-class '(list-none p-0 m-0
                                                     flex flex-col gap-1))))
                    ,@(map (lambda (link)
                             `(li (@ (class "m-0"))
                                  ,@(nav-link (website-title (car link))
                                              #:href (cdr link)
                                              #:active (string=? (cdr link) current)
                                              #:classes '(no-underline block
                                                                       px-2 py-1 rounded-lg
                                                                       font-mono text-sm
                                                                       text-mantis-300
                                                                       hover:bg-onyx-700
                                                                       hover:text-mantis-100)
                                              #:active-classes '(bg-onyx-700
                                                                 text-mantis-100
                                                                 font-bold)
                                              #:inactive-classes '())))
                           (cdr group)))))
            website-groups))))

;;; The reference the footer points at: the other half of what `maak deploy'
;;; publishes, and a URL long enough to be a name of its own.
(define website-api-reference
  "https://jointhefreeworld.org/api-docs/heks-linux/index.html")

(define (website-footer)
  "Return the site's footer: the licence, the source and the reference."
  (website-render
   `(footer (@ (class ,(mk-class '(hg-site-footer
                                   w-full px-4 py-6
                                   border-t border-onyx-700
                                   text-sm text-mantis-900))))
            ,@(p (list "Heks GNU/Linux — the witch's Void. Free software under the "
                       (a "MIT licence"
                          #:href "https://opensource.org/license/mit"
                          #:color '(text-mantis-300)
                          #:hover '(hover:text-mantis-100)
                          #:size '(text-sm))
                       ".")
                 #:family '(font-mono)
                 #:color '(text-stone-500)
                 #:size '(text-sm)
                 #:weight '(font-normal)
                 #:leading '(leading-6))
            ,@(p (list (a "Source"
                          #:href "https://github.com/jjba23/heks-linux"
                          #:color '(text-mantis-300)
                          #:hover '(hover:text-mantis-100)
                          #:size '(text-sm))
                       " · "
                       (a "Releases"
                          #:href "news.html"
                          #:color '(text-mantis-300)
                          #:hover '(hover:text-mantis-100)
                          #:size '(text-sm))
                       " · "
                       (a "API reference"
                          #:href website-api-reference
                          #:color '(text-mantis-300)
                          #:hover '(hover:text-mantis-100)
                          #:size '(text-sm)))
                 #:family '(font-mono)
                 #:color '(text-stone-500)
                 #:size '(text-sm)
                 #:weight '(font-normal)
                 #:leading '(leading-6)))))

(define (website-first-heading text)
  "Return the words of TEXT's first Org heading, or @code{#f} when it has none.

The frame prints the page's title as its heading, and half the manual's pages
open with the same words as their own first heading - so a page that does both
arrives with the title twice, one line apart, and the reader spends the first
sentence working out which one to read."
  (let loop ((lines (string-split text #\newline)))
    (and (pair? lines)
      (let ((match (string-match "^\\*+[ \t]+(.+)$" (car lines))))
        (if match
          (string-trim-both (match:substring match 1))
          (loop (cdr lines)))))))

(define (website-demote-headings text)
  "Return TEXT with every heading one level down.

The frame prints the page's title as its first-level heading, so the page's own
sections sit under it: `*' becomes `**', and the outline says what the document
is rather than repeating two headlines a line apart.  A literal block is left
alone - a shell comment or a C bullet that starts with an asterisk is the
program's own text."
  (website-map-prose
   text
   (lambda (line)
     (if (string-match "^\\*+[ \t]+" line) (string-append "*" line) line))))

(define (website-description text title)
  "Return what the page says about itself: its @code{#+description:} or its title.

A search result and the card a chat window draws from a link both need a
sentence; the manual's pages do not carry one each, so the title is the
sentence and a page that has more to say writes the keyword."
  (let ((metadata (website-metadata text)))
    (or (assoc-ref metadata "description")
      (format #f "~a — the Heks GNU/Linux manual" title))))

(define (website-head title description current)
  "Return the head of a page called TITLE, for a reader and for a machine.

The framework hands over its own: `hygguile-recommended-meta' writes the
charset and the viewport, `hygguile-recommended-resources' the design tokens,
the companion sheets and the handful of scripts that make a page nicer without
a round trip.  The rest is what a page of this site says about itself - the
title, the sentence a search result prints, the card a link is drawn as, and
the two files it links: the pruned Olive sheet and the mark."
  (website-render
   `(head
     (title ,(format #f "~a — Heks GNU/Linux" title))
     ,@(hygguile-recommended-meta)
     (meta (@ (name "description") (content ,description)) "")
     (meta (@ (property "og:title")
              (content ,(format #f "~a — Heks GNU/Linux" title)))
           "")
     (meta (@ (property "og:description") (content ,description)) "")
     (meta (@ (property "og:url")
              (content ,(format #f "~a~a" website-base-url current)))
           "")
     (meta (@ (property "og:image")
              (content ,(format #f "~alogo.svg" website-base-url)))
           "")
     (meta (@ (property "og:type") (content "website")) "")
     (link (@ (rel "alternate")
              (type "application/atom+xml")
              (title "Heks GNU/Linux release notes")
              (href "news.xml"))
           "")
     ,@(hygguile-recommended-resources)
     (link (@ (rel "stylesheet") (href "olive.min.css")) "")
     (link (@ (rel "icon") (href "logo.svg")) ""))))

(define* (website-document title description current body #:key (heading? #t))
  "Return the whole HTML document for a page called TITLE with BODY in it.

DESCRIPTION is the sentence a search result prints, and CURRENT is the page's
own file name: it is what the sidebar marks and what the card links to.
HEADING? says whether the frame prints the title as the page's heading: a page
whose own first heading already says those words leaves the job to it, so the
document carries one heading rather than two a line apart.

The document is dark on purpose.  `data-theme' is what Olive's dark utilities and
the hacker ink in `resources/site/style.css' both key on, so a browser that runs
no script still gets the site the manual is written for."
  (string-append
   "<!doctype html>\n"
   "<html lang=\"en\" data-theme=\"dark\">\n"
   (website-head title description current)
   "\n<body class=\"hg-site bg-onyx-900 text-stone-300 font-mono min-h-screen\">\n"
   "<a class=\"hg-skip\" href=\"#content\">skip to the page</a>\n"
   (website-header)
   "<div class=\"hg-site-body mx-auto w-full max-w-6xl px-4 py-6"
   " flex flex-col md:flex-row items-start gap-8\">\n"
   (website-nav current)
   "<main id=\"content\" class=\"hg-site-main min-w-0 flex-1\">\n"
   (if heading?
     (string-append
      (website-render (h1 title
                          #:family '(font-mono)
                          #:color '(text-mantis-100)
                          #:size '(text-3xl)))
      "\n")
     "")
   body
   "\n</main>\n</div>\n"
   (website-footer)
   "</body>\n</html>\n"))

(define (website-page-html source)
  "Return the whole HTML document for the page at SOURCE."
  (let* ((text (website-slurp source))
         (title (website-title source))
         (output (website-output source))
         ;; A page whose first heading already is its title is given the frame's
         ;; heading: the two would otherwise arrive one line apart, saying the
         ;; same words.  Every other page keeps its own outline, one level down.
         (own-heading? (equal? title (website-first-heading text))))
    (website-document title
                      (website-description text title)
                      output
                      (website-org-html (if own-heading?
                                          text
                                          (website-demote-headings text))
                                        source)
                      #:heading? (not own-heading?))))

;; ===========================================
;; Writing the site
;; ===========================================

(define (website-copy-asset path dir)
  "Copy PATH into DIR, at the same path relative to the site's root."
  (let ((target (format #f "~a/~a" dir path)))
    (ensure-directory-tree! (dirname target))
    (unless (zero? (status:exit-val (system* "cp" "-R" "--" path target)))
      (error "website: could not copy" path))))

(define (website-copy-assets dir)
  "Copy every image, badge and stylesheet the pages link into DIR."
  (for-each (lambda (path) (website-copy-asset path dir)) website-assets))

;;; ====== The stylesheet ======
;;;
;;; Two files make the one a page reads.  Olive CSS, pruned to the classes the
;;; built pages name, and the hacker ink in @file{resources/site/style.css} that
;;; dresses the prose - OrgWebAlchemy writes bare tags with no class for a
;;; utility to hang rules on.
;;;
;;; The prune reads the pages rather than the Scheme that wrote them: a class
;;; can be bound to a variable or built with `format', and the built page is the
;;; only statement of what a reader's browser is handed.  So the stylesheet is
;;; written after every page is.
;;;
;;; The whole Olive sheet is nine megabytes of every utility the framework can
;;; generate.  It is built by the library at build time rather than copied into
;;; the tree, so a page never serves a sheet this tree forgot to update, and
;;; what the site serves is the few hundred rules its pages use.
;;;
;;; Both halves are the library's own calls, not its command-line front end:
;;; `olive-css' is not on the PATH of this tree's pinned shells, `(olive-css
;;; builds)' and `(olive-css tree-shaking)' are what guile-olive-css installs.

;;; A counter rather than the process id alone: the suite builds the site in
;;; several cases inside one process, and two builds sharing one temporary sheet
;;; would prune against each other's half-written file.
(define stylesheet-counter 0)

(define (website-temporary-sheet)
  "Return a path no other build of this process is using, for Olive's sheet."
  (set! stylesheet-counter (+ stylesheet-counter 1))
  (format #f "~a/heks-olive-~a-~a.full.css"
          (or (getenv "TMPDIR") "/tmp")
          (getpid)
          stylesheet-counter))

(define (website-class-names text)
  "Return every class HTML TEXT names, as the markup spells them.

The scan is the markup's own: the words of a `class' attribute.  Nothing here
reads the Scheme that wrote the page, so a class a page renders is a class this
finds."
  (append-map
   (lambda (match)
     (string-tokenize (match:substring match 1) char-set:graphic))
   (list-matches "class=\"([^\"]*)\"" text)))

(define (website-defined? sheet class)
  "Return @code{#t} when SHEET has a rule that selects on CLASS.

CSS spells a class with its punctuation escaped - `dark:bg-x' is written
`dark\\:bg-x' - and a name is only that name when nothing longer follows it:
`.p-2' is not `.p-24'."
  (let ((needle (string-append
                 "."
                 (regexp-substitute/global #f "[:/]" class
                                           'pre "\\\\" 0 'post))))
    (let loop ((from 0))
      (let ((at (string-contains sheet needle from)))
        (cond
          [(not at) #f]
          [(let ((after (+ at (string-length needle))))
             (or (>= after (string-length sheet))
               (memv (string-ref sheet after)
                     '(#\{ #\: #\, #\space #\newline #\tab #\> #\~ #\)))))
           #t]
          [else (loop (+ at 1))])))))

(define (website-prune-stylesheet dir full)
  "Write DIR/olive.min.css: the sheet FULL pruned to the classes DIR's pages name.

A class the pages name that Olive defines and the pruned sheet lost is a visual
regression, so the build fails and names it: a page rendered with the whole sheet
and without the rules its classes answered to is a page that silently lost its
layout."
  (tree-shake #:stylesheet full #:directory dir #:target "olive.min.css")
  (let* ((path (format #f "~a/olive.min.css" dir))
         (served (call-with-input-file path get-string-all))
         (named (delete-duplicates
                 (append-map website-class-names
                             (map (lambda (link)
                                    (call-with-input-file
                                     (format #f "~a/~a" dir (cdr link))
                                     get-string-all))
                                  (website-links))))))
    (let ((lost (filter (lambda (class)
                          (and (website-defined? full class)
                            (not (website-defined? served class))))
                        named)))
      (unless (null? lost)
        (error "website: Olive CSS defines these and the prune lost them"
               lost)))
    served))

(define (website-stylesheet dir)
  "Write and return DIR/olive.min.css, the one stylesheet every page links.

@file{resources/site/style.css} is written after the pruned sheet: it is the ink
of the terminal the manual is read in, for the half of a page Olive has no class
to paint.  Neither file is copied on its own - a page that linked the hacker ink
without the utilities would be a page with a frame and no layout."
  (let ((full (website-temporary-sheet)))
    (write-css-to-file #:file full #:css-lines (build-css "full"))
    (let ((pruned (website-prune-stylesheet dir full)))
      (delete-file full)
      (install-config-file! #:dir dir
                            #:name "olive.min.css"
                            #:contents (string-append
                                        pruned
                                        "\n"
                                        (website-slurp
                                         "resources/site/style.css")))
      (format #f "~a/olive.min.css" dir))))

(define* (website-build #:key (dir "dist/site"))
  "Write the site into DIR: a page per source, the stylesheet and the images.

Every page is written through `install-config-file!', so a build that changes
one paragraph rewrites one file and a build that changes nothing writes
nothing - which is what makes the task cheap enough to run on every deploy."
  (for-each (lambda (link)
              (install-config-file! #:dir dir
                                    #:name (cdr link)
                                    #:contents (website-page-html (car link))))
            (website-links))
  (install-config-file! #:dir dir #:name "news.xml" #:contents (website-feed))
  (website-copy-assets dir)
  (website-stylesheet dir)
  dir)

(define (website-usage port)
  "Write the usage of @command{heks-website} to PORT."
  (format port "usage: maak website [--output DIR]

Render the manual as a static site: one page per Org file under docs/, the
README as the front page, the notes and their Atom feed, a shared stylesheet
and the images the pages draw.  DIR defaults to dist/site.
"))

(define (main args)
  "Entry point for @command{maak website}; ARGS is @code{(command-line)}."
  (let loop ((remaining (cdr args)) (dir "dist/site"))
    (cond
      [(null? remaining)
       (website-build #:dir dir)
       (format #t "heks-website: ~a pages and ~a asset(s) into ~a~%"
               (length (website-links))
               (length website-assets)
               dir)
       (exit 0)]
      [(member (car remaining) '("-h" "--help"))
       (website-usage (current-output-port))
       (exit 0)]
      [(string=? (car remaining) "--output")
       (if (null? (cdr remaining))
         (begin
           (format (current-error-port)
                   "heks-website: --output needs a directory~%")
           (exit 2))
         (loop (cddr remaining) (cadr remaining)))]
      [else
        (format (current-error-port) "heks-website: unknown option ~a~%"
                (car remaining))
        (website-usage (current-error-port))
        (exit 2)])))
