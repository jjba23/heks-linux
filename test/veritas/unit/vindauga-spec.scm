;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux vindauga): the settings file the display studio
;; reads.
;;
;; The thing under test is not a string, it is a program.  vindauga evaluates
;; this file with libguile, so a value written as a bare symbol is not a value
;; at all: `#:theme dark' asks the reader for the variable `dark' and the studio
;; falls back to its defaults with a Scheme error - which is exactly what a
;; renderer that forgot the quote produced, and what the first assertion here is
;; written against.  The rest is the palette: the theme follows the palette's
;; brightness and the accent is its primary, because a studio in yesterday's
;; accent beside a bar in today's is two machines.
;;
;; What it cannot prove is that the installed program accepts the file: that
;; takes vindauga's own (vindauga config) module, which is a package, not a
;; dependency of this tree.

;;; Code:

(define-module (veritas unit vindauga-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux palette)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux vindauga)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (file-forms)
  "Return the forms the rendered settings file contains, as a list."
  (call-with-input-string (vindauga-config)
    (lambda (port)
      (let loop ((forms '()))
        (let ((form (read port)))
          (if (eof-object? form)
            (reverse forms)
            (loop (cons form forms))))))))

(define (setting form key)
  "Return the value @var{form} gives @var{key}, or @code{#f}."
  (let ((tail (memq key form)))
    (and tail (cadr tail))))

(define (file-suite)
  (suite "The file vindauga reads"
    (test "The Rendered File Is Readable Scheme"
      ;; A renderer that produced prose, or a form with one parenthesis missing,
      ;; would stop `read' here rather than in the studio's window.
      (assert-equal #:expect 2
        #:got (length (file-forms))
        #:name "The module import and the one call"))
    (test "The Call Is The One The Studio Evaluates"
      (let ((call (second (file-forms))))
        (assert-equal #:expect 'vindauga!
          #:got (car call)
          #:name "The form is a (vindauga! ...) call, not a data file")
        (assert-equal #:expect 'use-modules
          #:got (caar (file-forms))
          #:name "The file imports the module that defines the call")))
    (test "The Theme Is A Quoted Symbol"
      ;; `#:theme dark' is an unbound variable in the file the studio loads; the
      ;; quote is what makes it the name of a palette.
      (let* ((theme (setting (vindauga-settings) #:theme))
             (palette (heks-linux-palette)))
        (assert-equal #:expect (list 'quote (if (is-dark-palette palette)
                                              'dark
                                              'light))
          #:got theme
          #:name "The theme follows the palette, and is quoted"))
      (assert-true (symbol? (vindauga-theme (heks-linux-palette)))
        #:name "The theme answer is a symbol rather than a string"))
    (test "The Accent Is The Palette's Primary"
      (assert-equal #:expect (get-color (heks-linux-palette) 'primary)
        #:got (setting (vindauga-settings) #:accent)
        #:name "The studio highlights what every other surface highlights"))
    (test "The Arrangement Guard Is A Number Of Seconds"
      (let ((seconds (setting (vindauga-settings) #:confirm-seconds)))
        (assert-true (number? seconds)
          #:name "A countdown is a number")
        (assert-true (> seconds 0)
          #:name "A guard of zero seconds is a guard that never runs")))
    (test "The Render Names The File It Writes"
      (assert-true (string-suffix? "/.config/vindauga/settings.scm"
                                   (format #f "~a/~a"
                                           (vindauga-config-dir)
                                           (vindauga-config-filename)))
        #:name "The directory and the name are the studio's own")
      (assert-equal #:expect "vindauga"
        #:got (vindauga-command)
        #:name "A key, a bar row and the welcome card all open the same verb"))))

(define (spec)
  (veritas-run (file-suite)))
