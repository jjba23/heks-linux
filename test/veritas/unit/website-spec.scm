;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux website).
;;
;; The site is a projection of the manual: the pages under @file{docs/}, the
;; README and the notes, rendered to HTML by OrgWebAlchemy.  What a case here
;; asks is what a reader of the built site would ask - does the front page
;; exist, does a link between two Org pages reach the other page, does an
;; anchor survive the move, is the diagram the page draws actually served, and
;; is a source block a source block rather than a paragraph somebody rewrapped.
;;
;; The last suite builds the whole site into a scratch directory and walks
;; every href and src in it: a site whose pages render and whose links point at
;; nothing is the failure this is here to prevent.

;;; Code:

(define-module (veritas unit website-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux website)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

;; -------------------------------------------
;; Reading the tree the site is built from
;; -------------------------------------------

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path get-string-all))

(define (manual-pages)
  "Return every Org page under @file{docs/}, as repo-relative paths."
  (map (lambda (name) (string-append "docs/" name))
       (filter (lambda (name) (string-suffix? ".org" name))
               (scandir "docs/"))))

(define (has? haystack needle)
  "Return @code{#t} when NEEDLE occurs in HAYSTACK.

@code{string-contains} answers with an index, which is a true value and not
@code{#t} - and an assertion about a page is about whether the text is there."
  (not (eq? #f (string-contains haystack needle))))

;; -------------------------------------------
;; Cases
;; -------------------------------------------

(define (page-table-cases)
  (suite "The Page Table"
    (test "Every Manual Page Is A Page Of The Site"
      (let ((listed (map car (website-links))))
        (assert-equal #:expect '()
          #:got (remove (lambda (page) (member page listed)) (manual-pages))
          #:name "A page under docs/ the site does not name is a page nobody reads")))
    (test "Every Page Named Is A File That Is There"
      (assert-equal #:expect '()
        #:got (remove file-exists? (map car (website-links)))
        #:name "A source the site names has to exist"))
    (test "Every Output Name Is An Html File"
      (assert-true (every (lambda (link)
                            (string-suffix? ".html" (cdr link)))
                          (website-links))
        #:name "A page is written as .html"))))

(define (unwrap-cases)
  (suite "The Hard Wrapping Of Prose"
    (test "Two Lines Of Paragraph Become One"
      (assert-equal #:expect "one line two line\n"
        #:got (website-unwrap "one line\ntwo line\n")
        #:name "OrgWebAlchemy reads a line as a paragraph, so the wrap has to go first"))
    (test "A Blank Line Still Ends The Paragraph"
      (assert-equal #:expect "one\n\ntwo\n"
        #:got (website-unwrap "one\n\ntwo\n")
        #:name "A paragraph break is still a paragraph break"))
    (test "A Source Block Is Left Exactly As It Was Written"
      (let ((org "#+begin_src shell\none line\ntwo line\n#+end_src\n"))
        (assert-equal #:expect org
          #:got (website-unwrap org)
          #:name "A code block is not prose and its lines are not joined")))
    (test "A List Item Keeps Its Continuation Line"
      (assert-equal #:expect "- first item continues here\n- second\n"
        #:got (website-unwrap "- first item\n  continues here\n- second\n")
        #:name "A wrapped bullet is one bullet, not a bullet and a paragraph"))
    (test "A Table Row Is Not Joined To The Next Row"
      (let ((org "| a | b |\n| c | d |\n"))
        (assert-equal #:expect org
          #:got (website-unwrap org)
          #:name "Two table rows are two rows")))))

(define (link-cases)
  (suite "What A Link Between Two Org Files Becomes"
    (test "A Link To A Page Becomes A Link To That Page"
      (assert-equal #:expect "[[file:installation.html][Install]]"
        #:got (website-rewrite-links "[[file:docs/installation.org][Install]]"
                                     "README.org")
        #:name "The reader of the site does not get a .org file"))
    (test "An Anchor Survives The Move"
      (assert-equal #:expect "[[file:installation.html#full-disk-encryption][disk]]"
        #:got (website-rewrite-links
               "[[file:installation.org::#full-disk-encryption][disk]]"
               "docs/index.org")
        #:name "A link into a section of another page keeps its section"))
    (test "A Heading Link Becomes The Heading's Own Anchor"
      (assert-equal #:expect "[[file:configuration.html#example-ssh-hosts-and-keys][keys]]"
        #:got (website-rewrite-links
               "[[file:configuration.org::*Example: SSH hosts and keys][keys]]"
               "docs/index.org")
        #:name "A link to a heading points at the id the heading is rendered with"))
    (test "The Readme Is The Front Page"
      (assert-equal #:expect "[[file:index.html][back]]"
        #:got (website-rewrite-links "[[file:../README.org][back]]"
                                     "docs/installation.org")
        #:name "Every page leads back to the front door, which is the README"))
    (test "A Diagram Is Served From The Site Root"
      (assert-equal #:expect "[[file:resources/diagrams/two-ways-in.svg]]"
        #:got (website-rewrite-links
               "[[file:../resources/diagrams/two-ways-in.svg]]"
               "docs/installation.org")
        #:name "an image path escapes docs/ the way the site is laid out"))
    (test "An External Link Is Not Touched"
      (let ((org "[[https://guix.gnu.org/][Guix]]"))
        (assert-equal #:expect org
          #:got (website-rewrite-links org "docs/index.org")
          #:name "A URL is not a file")))
    (test "A Heading Link Is Not Touched"
      (let ((org "[[#full-disk-encryption][down there]]"))
        (assert-equal #:expect org
          #:got (website-rewrite-links org "docs/installation.org")
          #:name "A link into the same page is already what the reader wants")))))

(define (code-span-cases)
  (suite "The Backticks The Manual Writes Inline Code With"
    (test "A Backticked Word Becomes Org Code"
      (assert-equal #:expect "run ~maak test~ now"
        #:got (website-code-spans "run `maak test` now")
        #:name "OrgWebAlchemy reads ~ and = as code, and the manual writes `"))
    (test "A Backticked Path Keeps Its Tilde"
      (assert-equal #:expect "in =~/.config/x= here"
        #:got (website-code-spans "in `~/.config/x` here")
        #:name "A tilde inside a code span is a path, not a delimiter"))
    (test "A Backtick Inside A Source Block Is A Backtick"
      (let ((org "#+begin_src shell\necho `date`\n#+end_src\n"))
        (assert-equal #:expect org
          #:got (website-code-spans org)
          #:name "What a command is quoted with is the command's business")))))

(define (html-cases)
  (suite "The Page That Comes Out"
    (test "The Page Is A Whole Document With The Page's Own Title"
      (let ((html (website-page-html "docs/snapshots.org")))
        (assert-true (has? html "<!doctype html>")
          #:name "A page is a document, not a fragment")
        (assert-true (has? html "<title>BTRFS and the snapshots")
          #:name "The title is the page's own #+title:")
        (assert-true (has? html "<h2 id=\"the-layout-three-subvolumes-not-one\">")
          #:name "The first heading is a heading under the page's own title")))
    (test "The Metadata Lines Are Not Rendered As Text"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-false (has? html "options:")
          #:name "`#+options: toc:nil' is an instruction, not a sentence")
        (assert-false (has? html "attr_html:")
          #:name "`#+attr_html:' is an instruction too")))
    (test "The Sidebar Is The Manual"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-true (has? html "aria-current=\"page\"")
          #:name "The page you are reading is marked in the sidebar")
        (assert-true (has? html "href=\"index.html\"")
          #:name "Every page can get back to the front door")))
    (test "No Org Link Syntax Survives Into The Html"
      (let ((html (website-page-html "README.org")))
        (assert-false (has? html "[[file:")
          #:name "A link the renderer did not understand is a bug the reader sees")))
    (test "A Property Drawer Is An Instruction, Not A Paragraph"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-false (has? html ":PROPERTIES:")
          #:name "A drawer is Org's bookkeeping and the reader sees none of it")
        (assert-false (has? html ":CUSTOM_ID:")
          #:name "And the id inside it is an anchor, not a sentence")))
    (test "A Heading Is Anchored By The Id Its Author Wrote"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-true (has? html "id=\"installing-from-the-medium\"")
          #:name "A :CUSTOM_ID: is the anchor, which is what the links point at")
        (assert-true (has? html "href=\"#installing-from-the-medium\"")
          #:name "And the link inside the page reaches it")))
    (test "The Manual's Backticks Are Not Printed As Backticks"
      (let ((html (website-page-html "NEWS.org")))
        (assert-false (has? html "`dnsmasq`")
          #:name "A word the notes quote as code reads as code on the page")))
    (test "A Source Block Written Inside A List Is Still A Source Block"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-false (has? html "#+begin_src")
          #:name "A block marker the renderer did not read is code the reader cannot run")
        (assert-true (has? html "<pre class=\"shell\">")
          #:name "The commands the installer prints are a block, not a paragraph")))
    (test "The Page Carries One First-Level Heading"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-true (has? html "<h2 id=\"requirements\">")
          #:name "A section of the page sits a heading under the page's own title")
        (assert-false (has? html "<h1 id=\"requirements\">")
          #:name "Two first-level headings a line apart make an outline that says nothing"))
      (let ((html (website-page-html "docs/bar.org")))
        (assert-equal #:expect 1
          #:got (length (matches-of (make-regexp "<h1[ >]") html))
          #:name "A page whose first heading is its title says it once")))

    (test "A Quote Of Several Paragraphs Keeps Every One Of Them"
      (let ((html (website-page-html "README.org")))
        (assert-true (has? html "Not the kind of witch that hides her work")
          #:name "The first paragraph of a quote is rendered")
        (assert-true (has? html "No incantation you have to remember")
          #:name "And so is the second: a quote is not a sentence")))

    (test "A Page Describes Itself To A Reader That Never Sees It"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-true (has? html "<meta name=\"description\" content=\"")
          #:name "A search result and a link preview need a description")
        (assert-true (has? html "property=\"og:title\"")
          #:name "And the card a chat window draws needs a title")
        (assert-true (has? html "rel=\"alternate\" type=\"application/atom+xml\"")
          #:name "Every page points at the feed")))

    (test "A Picture Is The Width And The Text The Page Asks For"
      (let ((html (website-page-html "README.org")))
        (assert-true (has? html
                           "<img src=\"logo.svg\" alt=\"Heks GNU/Linux logo\" width=\"160\" />")
          #:name "The logo is drawn at the width the README names, with its alt")
        (assert-true (has? html
                           (string-append "alt=\"Heks GNU/Linux screenshot "
                                          "2026-12-02_12-45-47-63739\""))
          #:name "An :alt with spaces in it is the whole alt")
        (assert-true (has? html
                           (string-append "<img src=\"badges/scheme-guile.svg\""
                                          " alt=\"badges/scheme-guile.svg\" />"))
          #:name "A picture the page names no width for is left at its own")))

    (test "A Narrow Screen Still Wins Over The Width The Page Names"
      (assert-true (has? (slurp "resources/site/style.css")
                         "img { max-width: 100%; height: auto; }")
        #:name "The stylesheet caps every picture at the column it sits in"))
    (test "The Frame Is Built From Hygguile And Painted With Olive"
      (let ((html (website-page-html "docs/installation.org")))
        (assert-true (has? html "rel=\"stylesheet\" href=\"olive.min.css\"")
          #:name "The page reads the stylesheet the build pruned for it")
        (assert-true (has? html "data-theme=\"dark\"")
          #:name "Olive's dark utilities and the hacker ink key on the theme")
        (assert-true (has? html "bg-onyx-900")
          #:name "The page's ink is Olive's own, not a second palette")))))

(define (feed-cases)
  (suite "The Releases As A Feed"
    (test "A Release Heading Is A Version And A Title"
      (assert-equal #:expect '("11.22.0" . "a render is a transaction")
        #:got (website-release-heading "* 11.22.0 — a render is a transaction")
        #:name "The heading NEWS.org already writes is the one the feed reads")
      (assert-false (website-release-heading "* After pulling")
        #:name "A subheading is not a release"))
    (test "The Feed Is Well-Formed Atom With One Entry Per Release"
      (let* ((dir (scratch-directory "feed"))
             (path (format #f "~a/news.xml" dir))
             (headings (filter website-release-heading
                               (string-split (slurp "NEWS.org") #\newline))))
        (website-build #:dir dir)
        (assert-true (file-exists? path)
          #:name "The site carries news.xml")
        (assert-true (zero? (status:exit-val (system* "xmllint" "--noout" path)))
          #:name "A feed a reader cannot parse is not a feed")
        (assert-equal #:expect (length headings)
          #:got (length (matches-of (make-regexp "<entry>") (slurp path)))
          #:name "Every release in the notes is an entry")
        (assert-true (has? (slurp path) "<content type=\"html\">")
          #:name "And each entry carries the notes as HTML")))
    (test "Every Entry Carries The Date The Notes Give It"
      (let* ((dir (scratch-directory "feed-date"))
             (feed (begin (website-build #:dir dir)
                     (slurp (format #f "~a/news.xml" dir)))))
        (assert-false (has? feed "1970-01-01")
          #:name "A dated release is not filed under the start of time")
        (assert-true (has? feed "<updated>20")
          #:name "And the timestamp is the day the notes name")))
    (test "The Newest Release Is The First Entry"
      (let* ((dir (scratch-directory "feed-order"))
             (newest (car (filter website-release-heading
                                  (string-split (slurp "NEWS.org") #\newline))))
             (version (car (website-release-heading newest))))
        (website-build #:dir dir)
        (assert-true (has? (slurp (format #f "~a/news.xml" dir))
                           (format #f "heks-linux/release-~a</id>" version))
          #:name "The first entry is the release the notes put first")))))

(define (scratch-directory name)
  "Return an empty directory for NAME to build a site into."
  (let ((dir (format #f "/tmp/heks-website-~a-~a" name (getpid))))
    (system* "rm" "-rf" dir)
    dir))

(define (matches-of pattern text)
  "Return the captured groups of every match of PATTERN in TEXT.

A list of lists, one per match, so a case can ask what a link pointed at
without writing the same loop three times."
  (map (lambda (match)
         (map (lambda (index) (match:substring match index))
              (cdr (iota (match:count match)))))
       (list-matches pattern text)))

(define (build-cases)
  (suite "The Site On Disk"
    (test "The Front Page, The Manual And The Stylesheet Are Written"
      (let* ((dir (scratch-directory "pages"))
             (index (format #f "~a/index.html" dir))
             (page (format #f "~a/installation.html" dir))
             (stylesheet (format #f "~a/olive.min.css" dir)))
        (website-build #:dir dir)
        (assert-equal #:expect '(#t #t #t #t)
          #:got (list (file-exists? index)
                      (file-exists? page)
                      (file-exists? (format #f "~a/logo.svg" dir))
                      (file-exists? stylesheet))
          #:name "The front page, a page, the logo and the stylesheet are all there")
        (assert-true (has? (slurp index) "<h1")
          #:name "The front page is the README, rendered")
        (assert-true (has? (slurp stylesheet) "/* heks-linux")
          #:name "The hacker ink is written after the pruned Olive sheet")))
    (test "Every Local Link Of Every Page Is A File The Site Serves"
      (let ((dir (scratch-directory "links"))
            (pattern (make-regexp "(href|src)=\"([^\"]+)\"")))
        (website-build #:dir dir)
        (let ((dangling
               (append-map
                (lambda (link)
                  (let ((page (cdr link)))
                    (filter-map
                     (lambda (groups)
                       (let ((target (cadr groups)))
                         (and (not (or (string-prefix? "http" target)
                                     (string-prefix? "mailto:" target)
                                     (string-prefix? "#" target)))
                           (let ((file (car (string-split target #\#))))
                             (and (not (file-exists?
                                        (format #f "~a/~a" dir file)))
                               (format #f "~a -> ~a" page target))))))
                     (matches-of pattern
                                 (slurp (format #f "~a/~a" dir page))))))
                (website-links))))
          (assert-equal #:expect '()
            #:got dangling
            #:name "A link the site does not serve is a 404 with nobody watching"))))
    (test "Every Anchor A Page Links To Is An Id On The Page It Links To"
      (let ((dir (scratch-directory "anchors"))
            (link-pattern (make-regexp "href=\"([^\"]*)#([^\"]+)\""))
            (id-pattern (make-regexp "id=\"([^\"]+)\"")))
        (website-build #:dir dir)
        (let ((missing
               (append-map
                (lambda (link)
                  (let ((page (cdr link)))
                    (filter-map
                     (lambda (groups)
                       (let* ((target (car groups))
                              (anchor (cadr groups))
                              (file (if (string-null? target) page target))
                              (ids (map car
                                        (matches-of id-pattern
                                                    (slurp (format #f "~a/~a"
                                                                   dir file))))))
                         (and (not (member anchor ids))
                           (format #f "~a -> ~a#~a" page file anchor))))
                     (matches-of link-pattern
                                 (slurp (format #f "~a/~a" dir page))))))
                (website-links))))
          (assert-equal #:expect '()
            #:got missing
            #:name "A section link that names no id lands nowhere at all"))))))

(define (spec)
  (veritas-run (page-table-cases)
    (unwrap-cases)
    (link-cases)
    (code-span-cases)
    (html-cases)
    (feed-cases)
    (build-cases)))
