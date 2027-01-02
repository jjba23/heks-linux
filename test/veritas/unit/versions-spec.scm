;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux versions): the one table that says which release
;; this repository builds against.
;;
;; The table is a catalog, and the failure it is written against is a version
;; written down twice: a package added under packaging/void with no entry, a name
;; spelled two ways, an entry nobody can find.  A catalog that answers "I do not
;; know" for a package the tree builds is not a catalog, so what the tests pin is
;; that it answers for every one of them and that it refuses the rest instead of
;; returning nothing.

;;; Code:

(define-module (veritas unit versions-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux versions)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (packaged-names)
  "Return the directories under packaging/void, which is what the tree packages."
  (let ((directory "packaging/void"))
    (if (file-exists? directory)
      (remove (lambda (name)
                (or (string-prefix? "." name)
                  (not (eq? 'directory
                            (stat:type (stat (string-append directory "/" name)))))))
              (scandir directory))
      '())))

(define (catalog-suite)
  (suite "The Catalog"
    (test "A Packaged Release Is Named By Its Package"
      (assert-equal #:expect "0.3.0"
        #:got (version-of "auga-lens")
        #:name "auga-lens is the release the template and the changelog name")
      (assert-equal #:expect "3.3.0"
        #:got (version-of "guile-dbi")
        #:name "A library the collection needs is in the same table")
      (assert-equal #:expect "0.3.0"
        #:got (version-of 'auga-lens)
        #:name "The name is a symbol or a string, whichever a caller has"))
    (test "A Name The Catalog Does Not Know Is An Error"
      ;; Returning #f would be a caller writing "0.#f" into a recipe.  The
      ;; catalog is the one place a version is written, so a name it cannot
      ;; answer for is a mistake to report, not a value to pass on.
      (assert-raises (lambda () (version-of "no-such-package"))
        #:name "An unknown name raises rather than answering nothing")
      (assert-raises (lambda () (version-of ""))
        #:name "The empty name is unknown too"))
    (test "Every Package The Tree Builds Is In The Catalog"
      (let ((missing (remove (lambda (name) (version-entry name))
                             (packaged-names))))
        (assert-true (> (length (packaged-names)) 0)
          #:name "The tree packages something to check")
        (assert-equal #:expect '()
          #:got missing
          #:name "No template is left out of the catalog")))
    (test "The Downloads The Tree Pins Are In It Too"
      ;; These are the releases the tree fetches itself rather than through a
      ;; recipe: the versions live in the modules that install them, and the
      ;; catalog is where they are named.
      (for-each (lambda (name)
                  (assert-true (if (version-entry name) #t #f)
                    #:name (string-append name " is in the catalog")))
                '("unsloth-desktop" "eca-cli" "eca-server" "model-runner"
                  "sccache")))
    (test "No Name Appears Twice"
      ;; A second entry for one name is a version that is silently the first
      ;; one's: `assoc' stops at the first, and the second is a line nobody can
      ;; see the effect of.
      (let ((names (map car (version-catalog))))
        (assert-equal #:expect (length names)
          #:got (length (delete-duplicates names))
          #:name "One entry per name")))
    (test "Every Entry Is A Version And Not A Blank"
      (for-each (lambda (entry)
                  (assert-true (and (string? (cdr entry))
                                 (not (string-null? (cdr entry))))
                    #:name (string-append (car entry) " names a version")))
                (version-catalog)))))

(define (spec)
  (veritas-run (catalog-suite)))

;;; versions-spec.scm ends here
