;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux describe), the desktop as one document.
;;
;; The document is a projection of facts this tree already holds, so the case
;; asks it what a reader of a bug report asks: which machine's settings were
;; read to draw this desktop, and the hostname beside it - the two names a
;; machine has, and the reason they are both there.

;;; Code:

(define-module (veritas unit describe-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux describe)
  #:use-module (heks-linux prelude)
  #:export (spec))

(define machine-suite
  (suite "The Machine The Document Names"
    (test "The Machine Is The One Whose Settings Were Read"
      (assert-equal #:expect (heks-machine)
        #:got (assoc-ref (assoc-ref (describe-desktop) 'machine)
                         'heks-machine)
        #:name
        "The document names the machine whose settings directory was read")
      (assert-true (and (assoc-ref (assoc-ref (describe-desktop) 'machine)
                                   'hostname)
                     #t)
        #:name "And the hostname is still reported beside it"))))

(define (spec)
  (veritas-run machine-suite))
