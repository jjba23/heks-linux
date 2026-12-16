;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the staged render: the half of "all or nothing" that the
;; per-file atomic write cannot give.
;;
;; `install-config-file!' makes each file atomic - a reader sees the old file or
;; the new one, never half of one - and nothing made the *set* atomic: the eighth
;; surface of a reconfigure to raise left the first seven written, and the
;; session that watched those seven files reloaded into a desktop nobody asked
;; for.  So a render is staged: every surface renders into a scratch tree, the
;; files that would change are asked of their own readers, and only a set that
;; came through whole is written.
;;
;; What a case here asserts is therefore about the machine's own files: a render
;; that failed writes none of them, and the one that succeeded writes all of them.

;;; Code:

(define-module (veritas unit render-transaction-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux dconf)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define scratch-dir
  (format #f "/tmp/heks-render-transaction-spec-~a" (getpid)))

(define (scratch name)
  "Return a directory of this process's own for NAME, and what is in it gone."
  (let ((directory (format #f "~a/~a" scratch-dir name)))
    (ensure-directory-tree! directory)
    directory))

;; A surface that cannot render: there is no module of that name, so
;; `resolve-interface' raises before a file is asked for.  It stands for every
;; way a render fails - a missing program, a validator's refusal, a raise in a
;; module - and it is the second surface of the set on purpose: the first one has
;; already rendered by the time this one fails.
(define broken-surface
  '(no-such-module config))

(define (failure-cases)
  (suite "A Render That Fails Writes Nothing"
    (test "A Surface That Raises Leaves The Earlier Ones Unwritten"
      (let* ((dir (scratch "fails"))
             (rendered (format #f "~a/~a" dir (dconf-config-filename))))
        (assert-error (lambda ()
                        (parameterize ((dconf-config-dir dir))
                          (render-configs! '() (list '(dconf dconf) broken-surface))))
          #:name "The render fails, and the error reaches the caller")
        (assert-false (file-exists? rendered)
          #:name "And the surface that did render wrote nothing to the machine")))

    (test "A Render Leaves No Scratch Tree Or Setting Behind It"
      ;; The render directory is a parameter and not the environment: the suite
      ;; runs its specs as concurrent fibers, and an environment variable set by
      ;; one of them is set for all of them - the first run of this transaction
      ;; through the whole suite made every other spec's writes land in its
      ;; scratch tree.
      (let* ((dir (scratch "restores"))
             (before (render-dir))
             (environment (getenv "HEKS_RENDER_DIR")))
        (assert-error (lambda ()
                        (parameterize ((dconf-config-dir dir))
                          (render-configs! '() (list '(dconf dconf) broken-surface))))
          #:name "The same failure, asked a second time")
        (assert-equal #:expect before
          #:got (render-dir)
          #:name "The render directory is the one the caller had bound")
        (assert-equal #:expect environment
          #:got (getenv "HEKS_RENDER_DIR")
          #:name "And no environment variable was touched on the way")))))

(define (whole-cases)
  (suite "A Render That Comes Through Writes All Of It"
    (test "Every Surface Of Both Passes Is Written"
      (let* ((dir (scratch "whole"))
             (rendered (format #f "~a/~a" dir (dconf-config-filename))))
        (parameterize ((dconf-config-dir dir))
          (render-configs! '() (list '(dconf dconf))))
        (assert-true (file-exists? rendered)
          #:name "The file the surface rendered is on the machine")))

    (test "The Scripts Between The Two Passes Run"
      (let* ((dir (scratch "scripts"))
             (marker (format #f "~a/ran" dir))
             (script (format #f "~a/write-marker" dir)))
        (call-with-output-file script
                               (lambda (port)
                                 (format port "#!/bin/sh\n: > ~a\n" marker)))
        (chmod script #o755)
        (parameterize ((dconf-config-dir dir))
          (render-configs! '() (list '(dconf dconf)) #:scripts (list script)))
        (assert-true (file-exists? marker)
          #:name "A render that wrote its files ran the pass between them")))))

(define (validation-cases)
  (suite "What The Reader Is Asked About"
    (test "A File A Reader Refuses Stops The Set Before It Is Written"
      (let ((write (list (format #f "~a/settings.scm" (scratch "refused"))
                         420
                         "(define (a b")))
        (assert-error (lambda () (validate-writes! (list write)))
          #:name "An unbalanced list is the mistake a render actually makes")))

    (test "A File That Is Already Current Is Not Asked About"
      (let* ((dir (scratch "current"))
             (path (format #f "~a/settings.scm" dir))
             (contents "(define (a b"))
        ;; A file on disk that happens to be nonsense is a file this render has
        ;; nothing to say about: it would not be written, so its reader is not
        ;; started - one subprocess per changed file is the price of the check.
        (call-with-output-file path
                               (lambda (port) (display contents port)))
        (assert-true (begin (validate-writes! (list (list path 420 contents))) #t)
          #:name "A write the machine already has is not validated twice")))))

(define (spec)
  (veritas-run (failure-cases)
    (whole-cases)
    (validation-cases)))
