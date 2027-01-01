;;; heks-linux
;;;
;;; SPDX-License-Identifier: MIT
;;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;;
;;; The shell a render runs in: what the modules import and what the render
;;; calls, and nothing else.
;;;
;;; It is a manifest of its own because the development shell is an hour of the
;;; wrong work on a machine that is rendering its own home - it carries the test
;;; suite, the formatter, the documentation tools, guile-dbi and an Emacs built
;;; with PGTK.  A render that had to build all of that first stopped on a
;;; package whose checkout would not fetch, before it had written a single
;;; configuration file, and the package had nothing to do with the desktop.
;;;
;;; What a render needs is what the tree in `src/' imports - Guile, its JSON, its
;;; SXML, Scriba and OrgWebAlchemy, which the website module imports and the
;;; compiler gate reads - and @command{msgfmt}, which the catalogue the prose is
;;; translated with is compiled by.  Every one of them is small, and the channel
;;; pinned in `channels.scm' carries Scriba at the version this tree is tested
;;; against.
;;;
;;; Code:

(use-modules (guix profiles)
             (gnu packages gettext)
             (gnu packages guile)
             (gnu packages guile-xyz)
             ((jointhefreeworld packages guile) #:prefix jtf:))

(packages->manifest (list
                     ;; `guild compile' is the compiler a reconfigure runs
                     ;; before it renders, and the Guile the render itself runs
                     ;; in.
                     guile-3.0-latest
                     ;; `(json)' is the settings files' format and the views'
                     ;; input.
                     guile-json-4
                     ;; `(sxml simple)' is the XML half of the same views.
                     guile-lib
                     ;; Every file this tree renders is written through Scriba.
                     jtf:guile-scriba
                     ;; `(heks-linux website)' parses the manual with OrgWebAlchemy
                     ;; and renders it to HTML.  It is imported by a module under
                     ;; `src/', so the compiler gate needs it in this shell too.
                     jtf:guile-orgwebalchemy
                     ;; The pages the site serves wear a hygguile frame, so the
                     ;; module that writes them imports `(hygguile hygguile)'.
                     jtf:guile-hygguile
                     ;; The same module builds the site's stylesheet out of
                     ;; Olive CSS, and imports the two modules that generate and
                     ;; prune it.
                     jtf:guile-olive-css
                     ;; `msgfmt' compiles po/ into the catalogue the rendered
                     ;; prose is translated with.
                     gnu-gettext))
