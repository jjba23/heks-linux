;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux polkit): the rule that makes the administration
;; group an administrator at the desk.
;;
;; The file is JavaScript for polkit's engine, and this suite cannot run that
;; engine - it pins the two things a render can be wrong about: which actions the
;; rule answers, and that it answers nothing else.  A rule that granted
;; everything would pass a test that only looked for the actions, so the count of
;; grants is part of the test as well.

;;; Code:

(define-module (veritas unit polkit-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux polkit)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (how-many haystack needle)
  "Return how many times @var{needle} occurs in @var{haystack}."
  (let loop ((start 0) (count 0))
    (let ((at (string-contains haystack needle start)))
      (if at
        (loop (+ at (string-length needle)) (+ count 1))
        count))))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path get-string-all))

(define (rules-suite)
  (suite "The administration rule"
    (test "It Is polkit's, And Says So"
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "polkit.addRule")
          #:name "The file registers a rule")
        (assert-true (contains? text (polkit-rules-path))
          #:name "And names itself where it is installed")))
    (test "Both Distributions' Administrator Groups Are Named"
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "\"wheel\"")
          #:name "Void's administrator is in wheel")
        (assert-true (contains? text "\"sudo\"")
          #:name "Debian's is in sudo")
        (for-each (lambda (group)
                    (assert-true (contains? text (format #f "~s" group))
                      #:name (format #f "~a is one of the groups the rule reads"
                                     group)))
                  (polkit-admin-groups))))
    (test "Every Power Action Is Granted"
      (let ((text (polkit-wheel-rules)))
        (assert-equal #:expect '()
          #:got (filter (lambda (action) (not (contains? text action)))
                        (polkit-power-actions))
          #:name "Power off, reboot, suspend, hibernate and both sleeps")
        (assert-equal #:expect 6
          #:got (length (filter (lambda (action)
                                  (contains? action "-multiple-sessions"))
                                (polkit-power-actions)))
          #:name "Each with the spelling polkit asks when a second account is on")
        (assert-true (contains? text "heks-power-actions.indexOf(action.id)")
          #:name "And the rule is what reads the list")))
    (test "The Network Is One Right, Not A Menu Of Them"
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "heks-network-prefix")
          #:name "The prefix the rule matches is named")
        (assert-true (contains? text "indexOf(heks-network-prefix) === 0")
          #:name "And matched from its start, so a look-alike action is not it")))
    (test "Nothing Else Is Granted"
      ;; Two grants, one per family, and a `null' on every other path: a third
      ;; `polkit.Result.YES' is a right this rule was not meant to give.
      (let ((text (polkit-wheel-rules)))
        (assert-equal #:expect 2 #:got (how-many text "polkit.Result.YES")
          #:name "The rule answers yes twice, in the two branches")
        (assert-equal #:expect 2 #:got (how-many text "return null;")
          #:name "And no opinion everywhere else, so the distribution's rule stands")
        (assert-true (not (contains? text "polkit.Result.AUTHENTICATION_REQUIRED"))
          #:name "It does not ask for a password itself: that is the next rule's")
        (assert-true (contains? text "subject.isInGroup")
          #:name "The subject's groups are the only thing it reads about them")))))

(define (install-suite)
  (suite "Installing It"
    (test "The File Lands Where polkit Reads It"
      (let* ((dir (format #f "/tmp/heks-polkit-spec-~a" (getpid)))
             (path (format #f "~a/~a" dir (polkit-rules-filename))))
        (system* "rm" "-rf" dir)
        (install-polkit-rules #:dir dir)
        (assert-true (file-exists? path)
          #:name "The file is written")
        (assert-equal #:expect (polkit-wheel-rules) #:got (slurp path)
          #:name "With the text the renderer returned")
        (assert-equal #:expect 420
          #:got (logand #o777 (stat:mode (stat path)))
          #:name "0644: polkitd drops its privileges before it reads the file")
        (assert-equal #:expect "/etc/polkit-1/rules.d/49-heks-wheel.rules"
          #:got (polkit-rules-path)
          #:name "And the path is the one both mediums write to")
        (system* "rm" "-rf" dir)))))

(define (spec)
  (veritas-run
    (rules-suite)
    (install-suite)))
