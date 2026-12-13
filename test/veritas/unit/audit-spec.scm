;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the drift report.
;;
;; `heks-audit` renders every surface into a scratch directory and compares the
;; result with the live home, and one of its questions is which files this tree
;; used to write and no longer does.  That question is asked of the directories
;; the render touched, which is only safe when the directory belongs to the
;; render: a machine's own `~/.local/bin` is shared with the launchers
;; `install-heks-tools` writes, with the scripts an `install-*` task puts beside
;; them, and with the machine itself.
;;
;; A false retirement is the worst kind of drift report: it is wrong, it exits
;; non-zero for ever, and acting on it deletes a program a keybinding calls.

;;; Code:

(define-module (veritas unit audit-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux audit)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux tools)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (scratch name)
  "Return a fresh scratch directory for one case, named @var{name}."
  (let ((directory (format #f "/tmp/heks-audit-~a-~a" name (getpid))))
    (ensure-directory-tree! directory)
    directory))

(define (generated-file path)
  "Write a file at @var{path} carrying the banner a renderer writes."
  (call-with-output-file path
                         (lambda (port)
                           (display "# heks-linux: auto-generated file, do not edit\n"
                                    port)
                           (display "body\n" port))))

(define (retired reports)
  "Return what @code{retired-files} reports for @var{reports}."
  ((@@ (heks-linux audit) retired-files) reports))

(define (duplicate-cases)
  (suite "One File, One Report"
    (test "Two Surfaces That Write One File Are One Line"
      ;; GTK 4's installer refreshes the dconf writer that `gtk-dconf' also
      ;; writes, so the two are always installed together.  Reported twice, one
      ;; hand-edited file was two changed files in the count - and the reader was
      ;; told about a surface they never chose.
      (let* ((root (scratch "duplicate"))
             (file (string-append root "/write-gtk-dconf-settings"))
             (other (string-append root "/write-heks-linux-dconf-settings"))
             (files ((@@ (heks-linux audit) audit-files)
                     (list (list 'changed file "gtk4")
                           (list 'changed file "gtk-dconf")
                           (list 'same other "dconf")))))
        (assert-equal #:expect 2
          #:got (length files)
          #:name "Two files are two reports, and not three")
        (assert-equal #:expect "gtk4"
          #:got (third (first files))
          #:name "And the surface named is the first one that writes it")))))

(define (retirement-cases)
  (suite "A Directory The Tree Shares Is Not A Retirement"
    (test "A Config File Nothing Writes Is Retired, A Launcher Is Not"
      ;; Both directories are walked, because a surface writes into both: the
      ;; difference between them is who else writes there.  A generated config
      ;; in the tree's own directory that no surface produces is a file the
      ;; tree stopped writing; a generated script in `~/.local/bin' may be
      ;; written by a task, by another surface, or by the person.
      (let* ((root (scratch "shared"))
             (bin (string-append root "/bin"))
             (conf (string-append root "/conf"))
             (produced (string-append bin "/heks-audit")))
        (ensure-directory-tree! bin)
        (ensure-directory-tree! conf)
        (generated-file produced)
        (generated-file (string-append bin "/heks-media-menu"))
        (generated-file (string-append conf "/kept.conf"))
        (generated-file (string-append conf "/stale.conf"))
        (let ((reports (list (list 'same produced "tools-surface")
                             (list 'same (string-append conf "/kept.conf")
                                   "a-surface"))))
          (parameterize ((heks-tools-dir bin))
            (let ((answer (retired reports)))
              (assert-true (and (member (string-append conf "/stale.conf") answer) #t)
                #:name "A generated config no surface writes is retired")
              (assert-true (not (member (string-append bin "/heks-media-menu")
                                        answer))
                #:name "And a launcher in the shared bin directory is not"))))))))

(define (spec)
  (veritas-run (duplicate-cases) (retirement-cases)))
