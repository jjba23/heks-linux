;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux surface).
;;
;; The manifest is the one place a surface is described, and the table, the
;; keyboard reference and the doctor report are three printers over it.  What the
;; tests pin is that the description is complete and self-consistent: every
;; surface names a module and an installer that exists, no surface claims a file
;; twice, every keybinding points at a surface, and the printers agree with the
;; data they are printing.

;;; Code:

(define-module (veritas unit surface-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux surface)
  ;; Loaded for its surface lists, not for its names: `maak' exports a task
  ;; called `surfaces', which would shadow the manifest this file is about.
  #:use-module ((maak) #:select ())
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 string-fun)
  #:export (spec))

(define (reconfigure-pairs)
  "Return the @code{(MODULE INSTALLER)} pairs @code{maak home-reconfigure} renders."
  (map (lambda (pair)
         (list (symbol->string (car pair))
               (format #f "install-~a-config" (cadr pair))))
       (append (@@ (maak) theme-surfaces)
               (@@ (maak) home-surfaces))))

(define (manifest-pairs)
  "Return the @code{(MODULE INSTALLER)} pairs the surface manifest names."
  (map (lambda (surface)
         (list (symbol->string (surface-module surface))
               (symbol->string (surface-installer surface))))
       surfaces))

(define (committed-surface-rows)
  "Return the @code{(SURFACE KEY)} pairs the committed page's table carries.

Only the two columns that do not depend on the machine are read: the file column
is rendered under that machine's home, and the suite's cases share one process's
environment - which is why `maak test' runs in a container and this check cannot
be a diff of the whole table.  A name that is missing and a chord that has moved
are the drift a page left behind shows, and both are here.
  "
  (map (lambda (line)
         (let ((cells (map string-trim-both (string-split line #\|))))
           ;; The chord is Org code on the page - `~Mod+Shift+P~' - because a
           ;; bare chord is two plus signs around the word between them, which
           ;; Org prints crossed out.
           (list (second cells) (string-trim-both (fifth cells) #\~))))
       (filter (lambda (line)
                 (and (string-prefix? "|" line)
                   (not (string-contains line "---"))
                   (not (string-prefix? "| Surface" line))))
               (string-split
                (call-with-input-file "docs/surfaces.org" get-string-all)
                #\newline))))

(define (manifest-rows)
  "Return the @code{(SURFACE KEY)} pairs the modules answer for."
  (map (lambda (surface)
         (let ((key (surface-key surface)))
           (list (symbol->string (surface-name surface))
                 (if key (cdr (assq 'key key)) "-"))))
       surfaces))

(define (installer-exists? surface)
  "Return #t when @var{surface} names an installer the module exports."
  (let* ((module (resolve-module (list 'heks-linux (surface-module surface))))
         (installer (surface-installer surface)))
    (and module
      (module-defined? module installer)
      (procedure? (module-ref module installer)))))

(define (manifest-suite)
  (suite "Manifest"
    (test "Every Surface Names A Module And An Installer"
      (assert-true (every (lambda (surface)
                            (and (symbol? (surface-module surface))
                              (symbol? (surface-installer surface))))
                          surfaces)
        #:name "A surface is described by where its writer lives"))
    (test "Every Installer Exists"
      (let ((missing (remove installer-exists? surfaces)))
        (assert-equal #:expect '()
          #:got (map surface-name missing)
          #:name "A surface whose installer is misspelled is a surface that writes nothing")))
    (test "The Surfaces Are Named Once Each"
      (let ((names (map surface-name surfaces)))
        (assert-equal #:expect (length names)
          #:got (length (delete-duplicates names))
          #:name "Two surfaces with one name are one surface")))
    (test "A Surface Reads As Its Name"
      (assert-equal #:expect 'kitty
        #:got (surface-name (surface-by-name 'kitty))
        #:name "Lookup by name returns the entry"))
    (test "The Manifest Is Every Surface A Reconfigure Renders"
      ;; The break: the manifest is what the audit diffs, the doctor reports and
      ;; the generated page prints, and the reconfigure grew surfaces - the bar,
      ;; the launcher and the notifications a machine without the collection
      ;; draws, and the session's own writers - that never reached it.  A surface
      ;; in one list and not the other is a file nobody diffs and a page nobody
      ;; updates.
      (assert-equal #:expect '()
        #:got (lset-difference equal?
                               (reconfigure-pairs)
                               (manifest-pairs))
        #:name "Every surface a reconfigure writes is in the manifest")
      (assert-equal #:expect '()
        #:got (lset-difference equal?
                               (manifest-pairs)
                               (reconfigure-pairs))
        #:name "And every surface in the manifest is one a reconfigure writes"))))

(define (files-suite)
  (suite "Files"
    (test "No File Is Claimed By Two Modules"
      ;; Within one module an installer may call a sibling's installer - the GTK
      ;; files and their dconf writer are one pass in two procedures - so the
      ;; promise is between modules, where a shared file is a shared owner.
      (let* ((owners (append-map
                      (lambda (surface)
                        (map (lambda (write)
                               (cons (car write) (surface-module surface)))
                             (surface-files surface)))
                      surfaces))
             (files (delete-duplicates (map car owners) string=?)))
        (assert-true (every (lambda (file)
                              (<= (length (delete-duplicates
                                           (map cdr
                                                (filter (lambda (owner)
                                                          (string=? (car owner)
                                                                    file))
                                                        owners))))
                                  1))
                            files)
          #:name "Two modules writing one file is one owner too many")))

    (test "Every File Is Absolute"
      (assert-true (every (lambda (write) (string-prefix? "/" (car write)))
                          (append-map surface-files surfaces))
        #:name "A relative path would mean a different file per caller"))
    (test "A File Carries Its Mode"
      (assert-true (every (compose number? cadr)
                          (append-map surface-files surfaces))
        #:name "Every write states the permissions it wants"))))

(define (bindings-suite)
  (suite "Bindings"
    (test "Every Binding Names A Key And A Command"
      (assert-true (if (every (lambda (binding)
                                (and (assq 'key binding)
                                  (assq 'cmd binding)
                                  (assq 'desc binding)))
                              (surface-bindings))
                     #t #f)
        #:name "A binding is a key, a command and a description"))
    (test "The Key Column Is Found From The Modules"
      (assert-true (not (null? (surface-bindings)))
        #:name "The compositor declares bindings")
      (assert-true (let ((key (surface-key (surface-by-name 'niri))))
                     (or (not key) (string? (cdr (assq 'key key)))))
        #:name "A surface reports one chord to find it"))))

(define (printers-suite)
  (suite "Printers"
    (test "The Org Table Has One Row Per Surface"
      (let* ((table (org-table))
             (rows (filter (lambda (line)
                             (string-prefix? "| " line))
                           (string-split table #\newline))))
        (assert-equal #:expect (1+ (length surfaces))
          #:got (length (filter (lambda (line)
                                  (not (string-contains line "---")))
                                rows))
          #:name "A header and one row per surface")))
    (test "The Page On Disk Names Every Surface And Its Chord"
      ;; The page says it is generated; a table edited by hand beside it is the
      ;; drift this module exists to end.  It named Mod+slash for the session
      ;; menu after the chord had moved, and kept a chord for the lock screen
      ;; after the binding was gone.
      (assert-equal #:expect (manifest-rows)
        #:got (committed-surface-rows)
        #:name "docs/surfaces.org carries the surfaces and the chords the modules answer for"))
    (test "The Keyboard Reference Names The Chords"
      (let ((lines (keyboard-reference-lines)))
        (assert-true (not (null? lines))
          #:name "There is a reference")
        (assert-true (every (lambda (line) (and (string? (first line))
                                             (string? (second line))
                                             (string? (third line))))
                            lines)
          #:name "Every line is a (key action surface) triple")))
    (test "The Doctor Report Is A Report"
      (let ((report (doctor-report)))
        (assert-true (list? report)
          #:name "The doctor answers with one line per finding")
        (assert-true (every string? report)
          #:name "Every finding is a line of text")))))

(define (spec)
  (veritas-run
    (manifest-suite)
    (files-suite)
    (bindings-suite)
    (printers-suite)))
