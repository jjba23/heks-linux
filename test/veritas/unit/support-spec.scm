;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (veritas support), the machine the suite runs a rendered
;; program on.
;;
;; One case is the harness's own: the runner runs the suite as concurrent
;; fibers, so the scheduler hands control to another case in the middle of this
;; one - and a `dynamic-wind' winder fires on that switch, which put the outer
;; @env{PATH} back while the case was still asking about its own.  That failure
;; arrived one run in eight, in a case that passed alone (`shell-spec' carries
;; the story), so the harness's rule is asserted here rather than remembered.

;;; Code:

(define-module (veritas unit support-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (fibers)
  #:export (spec))

(define (environment-suite)
  (suite "The environment a case is handed"
    (test "A Case Keeps Its Own Environment While Another Fiber Runs"
      (let ((path (or (getenv "PATH") ""))
            (own #f)
            (during #f))
        (run-fibers
         (lambda ()
           (spawn-fiber
            (lambda ()
              (with-environment '(("PATH" . "/heks-spec-first"))
                                (lambda ()
                                  (sleep 0.01)
                                  (set! own (getenv "PATH"))))))
           (spawn-fiber
            (lambda ()
              (sleep 0.005)
              (set! during (getenv "PATH")))))
         #:drain? #t)
        (assert-equal #:expect "/heks-spec-first"
          #:got own
          #:name "The case reads its own value after the yield")
        (assert-equal #:expect "/heks-spec-first"
          #:got during
          #:name "And the fiber that ran in the middle of it saw the same")
        (assert-equal #:expect path
          #:got (getenv "PATH")
          #:name "And the variable is put back when the case is over")))

    (test "A Case Can Unset What It Does Not Want To See"
      (let ((before (getenv "HEKS_SPEC_UNSET")))
        (setenv "HEKS_SPEC_UNSET" "present")
        (with-environment '(("HEKS_SPEC_UNSET" . #f))
                          (lambda ()
                            (assert-equal #:expect #f
                              #:got (getenv "HEKS_SPEC_UNSET")
                              #:name "A #f value takes the variable out of the environment")))
        (assert-equal #:expect "present"
          #:got (getenv "HEKS_SPEC_UNSET")
          #:name "And it comes back afterwards")
        (if before
          (setenv "HEKS_SPEC_UNSET" before)
          (unsetenv "HEKS_SPEC_UNSET"))))))

(define (spec)
  (veritas-run (environment-suite)))
