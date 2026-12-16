;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the release ritual: `maak release X.Y.Z'.
;;
;; This tree's version is its tag, so cutting a release is not a number bumped in
;; three files.  What it is, is three questions about the tree that is about to
;; become one - are the notes written, is the gate green, is this the commit the
;; tag should name - and the commands that publish the answer.
;;
;; The cases here are about the two things the ritual derives rather than asks
;; for: the release's title and body come out of NEWS.org, so a release body
;; cannot disagree with the notes a reader of the site reads, and a version the
;; notes do not mention is refused rather than tagged.

;;; Code:

(define-module (veritas unit release-spec)
  #:use-module (veritas veritas)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:export (spec))

;; (maak) is reached through `(@@ (maak) ...)' rather than imported: the module
;; carries tasks called `test', `docs' and `lint', and a wholesale import puts
;; maak's `test' beside the suite's, which is a spec that runs nothing.

(define (has? haystack needle)
  "Return @code{#t} when NEEDLE occurs in HAYSTACK.

@code{string-contains} answers with an index, which is a true value and not
@code{#t}."
  (not (eq? #f (string-contains haystack needle))))

(define notes
  (string-join
   '("Release notes"
     ""
     "What changed."
     ""
     "* 12.0.0 — the one with a plan"
     ""
     "Released 2030-01-02."
     ""
     "** What it does"
     ""
     "A paragraph that names a [thing](https://x.y) and `code`."
     ""
     "** After pulling"
     ""
     "See `docs/x.org`."
     ""
     "* 11.9.0 — the one before"
     ""
     "Released 2029-12-01."
     ""
     "** Old news"
     ""
     "Nothing.")
   "\n"))

(define (version-cases)
  (suite "What Counts As A Version"
    (test "Three Parts Are A Version And Nothing Else Is"
      (assert-true ((@@ (maak) release-version-shape?) "11.22.0")
        #:name "X.Y.Z is the shape of a version")
      (assert-false ((@@ (maak) release-version-shape?) "11.22")
        #:name "Two parts are not")
      (assert-false ((@@ (maak) release-version-shape?) "v11.22.0")
        #:name "The tag carries the v; the version does not"))))

(define (notes-cases)
  (suite "The Notes A Release Is Made Of"
    (test "The Heading Names The Release And Its Section Is The Body"
      (let ((found ((@@ (maak) release-notes-from) notes "12.0.0")))
        (assert-equal #:expect "the one with a plan"
          #:got (car found)
          #:name "The title is what the heading says after the dash")
        (assert-true (has? (cdr found) "A paragraph that names")
          #:name "The section is everything under the heading")
        (assert-false (has? (cdr found) "Old news")
          #:name "And it stops at the next release")))
    (test "A Version The Notes Do Not Mention Is Not A Release"
      (assert-false ((@@ (maak) release-notes-from) notes "12.0.1")
        #:name "A tag nobody can read afterwards is what this refuses"))))

(define (markdown-cases)
  (suite "The Body A Release Reads In"
    (test "A Subheading Is A Markdown Subheading"
      (let ((body ((@@ (maak) release-markdown)
                   (cdr ((@@ (maak) release-notes-from) notes "12.0.0"))
                   "12.0.0")))
        (assert-true (has? body "## What it does")
          #:name "Org's two stars are Markdown's two hashes")
        (assert-false (has? body "** ")
          #:name "And no Org heading survives into the body")))
    (test "The Date Of The Release Is Not Part Of The Body"
      (let ((body ((@@ (maak) release-markdown)
                   (cdr ((@@ (maak) release-notes-from) notes "12.0.0"))
                   "12.0.0")))
        (assert-false (has? body "Released 2030-01-02")
          #:name "GitHub puts the date on the release itself")))
    (test "A Link To A Page Points At The Tagged Tree"
      (assert-equal #:expect
        "See [the page](https://github.com/jjba23/heks-linux/blob/v12.0.0/docs/x.org)."
        #:got ((@@ (maak) release-markdown)
               "See [[file:docs/x.org][the page]].\n" "12.0.0")
        #:name "A file link is a link into the tree the tag names"))
    (test "A Link To The Web Stays A Link To The Web"
      (assert-equal #:expect "Read [the web](https://guix.gnu.org/)."
        #:got ((@@ (maak) release-markdown)
               "Read [[https://guix.gnu.org/][the web]].\n" "12.0.0")
        #:name "And an external link is not re-rooted"))))

(define (body-file-cases)
  (suite "The Notes File The Release Opens With"
    (test "A Body Is Written To A Temporary File"
      ;; `mkstemp!' fills its template in place, so the template has to be a
      ;; mutable string - a literal is read-only, and the first release this task
      ;; cut died here, after the tag had been pushed.
      (let* ((path ((@@ (maak) release-body-file) "a note\n"))
             (text (call-with-input-file path get-string-all)))
        (delete-file path)
        (assert-equal #:expect "a note\n"
          #:got text
          #:name "The file gh is handed holds the notes")))))

(define (artifact-cases)
  (suite "The Media A Release Carries"
    (test "Only This Version's Files Are Its Artefacts"
      ;; A build directory holds last release's ISO beside this one's, and the
      ;; build names each file with the version it carries - so the name is the
      ;; whole of what makes a file this release's.
      (let* ((dir (format #f "/tmp/heks-release-artifacts-~a" (getpid))))
        (system* "rm" "-rf" dir)
        (mkdir dir)
        (for-each (lambda (name)
                    (call-with-output-file (format #f "~a/~a" dir name)
                                           (lambda (port) (display "x" port))))
                  '("heks-linux-12.0.0-live.x86_64.iso"
                    "heks-linux-12.0.0-live.x86_64.iso.sha256"
                    "heks-linux-12.0.0-rootfs.x86_64.tar.xz"
                    "heks-linux-12.0.0-debian-x86_64.iso"
                    "heks-linux-11.9.0-live.x86_64.iso"
                    "heks-linux-12.0.0-notes.txt"
                    "build-iso.sh"))
        (assert-equal #:expect
          (list (format #f "~a/heks-linux-12.0.0-debian-x86_64.iso" dir)
                (format #f "~a/heks-linux-12.0.0-live.x86_64.iso" dir)
                (format #f "~a/heks-linux-12.0.0-live.x86_64.iso.sha256" dir)
                (format #f "~a/heks-linux-12.0.0-rootfs.x86_64.tar.xz" dir))
          #:got ((@@ (maak) release-artifacts) "12.0.0" (list dir))
          #:name "The media and their checksums, and nothing else in the directory")
        (system* "rm" "-rf" dir)))
    (test "A Directory That Was Never Built Is Not An Error"
      (assert-equal #:expect '()
        #:got ((@@ (maak) release-artifacts) "12.0.0"
               (list (format #f "/tmp/heks-no-such-build-~a" (getpid))))
        #:name "A release cut before the medium was built carries the notes"))))

(define (asset-limit-cases)
  (suite "What A Release Can Carry"
    (test "A File Over GitHub's Asset Limit Is Not Attachble"
      ;; GitHub caps one release asset at 2 GiB and this tree's live ISO is
      ;; 7.5 GiB, so "attach the medium" cannot mean the medium.  The limit is
      ;; asked of the file's size, and a sparse file is a size without 3 GB of
      ;; disk.
      (let ((small (format #f "/tmp/heks-release-small-~a" (getpid)))
            (large (format #f "/tmp/heks-release-large-~a" (getpid))))
        (call-with-output-file small (lambda (port) (display "x" port)))
        (call-with-output-file large
                               (lambda (port)
                                 (seek port 3000000000 SEEK_SET)
                                 (display "x" port)))
        (assert-true ((@@ (maak) release-attachable?) small)
          #:name "A checksum, a signature or a small image can be attached")
        (assert-false ((@@ (maak) release-attachable?) large)
          #:name "A medium over 2 GiB cannot")
        (delete-file small)
        (delete-file large)))))

(define (refusal-cases)
  (suite "What The Ritual Refuses Before It Does Anything"
    (test "A Version That Is Not A Version Is Refused"
      (assert-error (lambda () ((@@ (maak) release) "twelve"))
        #:name "Nothing is tagged for a version nobody can compare"))
    (test "A Release Without Notes Is Refused"
      (assert-error (lambda () ((@@ (maak) release) "77.0.0" "--dry-run"))
        #:name "A tag the notes do not mention has no title and no body"))))

(define (spec)
  (veritas-run (version-cases)
    (notes-cases)
    (markdown-cases)
    (body-file-cases)
    (artifact-cases)
    (asset-limit-cases)
    (refusal-cases)))
