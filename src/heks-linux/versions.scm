;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The versions this repository builds against, in one table.
;;
;; A release is named in more than one place: the Void template's @code{version=}
;; and @code{checksum=}, the Debian changelog's first line, the archive URL a
;; recipe fetches, and - for the programs the tree downloads itself rather than
;; through a recipe - the module that installs them.  They are copies of one fact
;; and copies drift: a package bumped in one recipe and not the other is a
;; machine that gets two releases depending on which distribution installed it.
;;
;; So the fact is written once, here, and the copies are checked against it:
;;
;; - every name under @file{packaging/void} has an entry, and
;;   @code{collection-versions-drift} in @code{(heks-linux packages collection)}
;;   says when a template or a changelog has moved away from it;
;; - @command{maak versions-update -- NAME VERSION} moves the entry, the template,
;;   the checksum it measures from the published archive and a new changelog
;;   entry, in one command.
;;
;; The table is plain text on purpose.  A bump rewrites one line of this file -
;; @code{("auga-lens" . "0.2.0")} becomes @code{("auga-lens" . "0.3.0")} - so the
;; form a version is written in is the form the updater finds, and a table
;; printed by another reader would be a table the updater could not move.
;;
;; What is not here: the channels, the flake and the manifest are pins of a
;; revision rather than of a release, and @code{(heks-linux pins)} is what reads
;; and moves them.  A version of a thing that is not released by a tag - a branch,
;; a commit - has no place in a catalog of versions.
;;
;;; Code:

(define-module (heks-linux versions)
  #:declarative? #t
  #:use-module (srfi srfi-1)
  #:export (version-catalog
            version-entry
            version-of
            versions-file))

(define (version-catalog)
  "Return every release this tree builds against, as @code{(NAME . VERSION)}.

The table is grouped - the collection's programs, the libraries they need, then
the releases the tree downloads itself - and one entry is one line: the updater
rewrites a line rather than a form it would have to pretty-print.

@example
(assoc \"auga-lens\" (version-catalog))
@result{} (\"auga-lens\" . \"0.2.0\")
@end example"
  '(;; The collection's own programs: one release per name, packaged twice - as
    ;; an xbps package under packaging/void and as a .deb under packaging/debian.
    ("araneola" . "0.2.20")
    ("auga-lens" . "0.2.0")
    ("balkr" . "1.3.0")
    ("gagn" . "0.8.0")
    ("ggg" . "2.4.8")
    ("gna" . "0.9.0")
    ("guile-dokgen" . "0.29.1")
    ("guile-openapi-generator" . "0.1.23")
    ("heill" . "0.2.3")
    ("hittir" . "0.8.6")
    ("iter-vitae" . "2.1.4")
    ("kveld" . "0.4.1")
    ("lambdock" . "2.4.2")
    ("lenkesamler" . "0.2.8")
    ("loka" . "0.7.2")
    ("maak" . "1.6.11")
    ("mimir" . "0.7.2")
    ("mutastructura" . "0.9.28")
    ("sift" . "1.46.5")
    ("skapa" . "0.0.29")
    ("skyla" . "0.7.2")
    ("veritas" . "1.6.10")
    ("vindauga" . "0.4.2")
    ;; The Guile libraries those programs import: Void carries none of them and
    ;; Debian carries some, which is what packaging/void carries recipes for.
    ("guile-config" . "0.5.1")
    ("guile-dbi" . "3.3.0")
    ("guile-fibers" . "2.0.2")
    ("guile-gcrypt" . "0.5.0")
    ("guile-lib" . "0.2.8.1")
    ("kracht" . "0.4.12")
    ("olive-css" . "2.3.4")
    ("scriba" . "1.2.4")
    ;; The releases the tree fetches and unpacks itself rather than leaving to a
    ;; recipe: the digest beside each is in the module that installs it, because
    ;; a digest is a fact about an artefact and this table is about versions.
    ("eca-cli" . "0.1.109")
    ("eca-server" . "0.177.1")
    ("model-runner" . "13745")
    ("sccache" . "0.21.0")
    ("unsloth-desktop" . "0.1.925-beta")))

;; The catalog's own path, relative to the checkout.  The updater rewrites the
;; line a version is written on, and the file it rewrites is this one: a path
;; kept in the caller would be a second path to keep in step.
(define versions-file
  (make-parameter "src/heks-linux/versions.scm"))

(define (version-name name)
  "Return @var{name} as the string the catalog keys on."
  (if (symbol? name) (symbol->string name) name))

(define (version-entry name)
  "Return @var{name}'s @code{(NAME . VERSION)} entry, or @code{#f} when unknown."
  (let ((key (version-name name)))
    (and (string? key) (assoc key (version-catalog)))))

(define (version-of name)
  "Return the version this tree builds @var{name} against.

@example
(version-of 'auga-lens)
@result{} \"0.2.0\"
@end example"
  (let ((entry (version-entry name)))
    (or entry
      (error "versions: no such release in the catalog:" name))
    (cdr entry)))

;;; versions.scm ends here
