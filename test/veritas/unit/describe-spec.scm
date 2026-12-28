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
  #:use-module (veritas support)
  #:use-module (heks-linux describe)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux upgrade)
  #:use-module (ice-9 textual-ports)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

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

(define (upgrade-report-cases)
  "Return the cases for the last upgrade report travelling with the document."
  (let ((state (format #f "/tmp/heks-describe-spec-~a" (getpid))))
    (let ((cases
           (with-environment
             (list (cons "XDG_STATE_HOME" state))
             (lambda ()
               (let* ((port (open-output-string))
                      (answer (lambda (argv) (cons 0 "")))
                      (results
                       (parameterize
                         (((@@ (heks-linux upgrade) upgrade-run-command) answer))
                         ((@@ (heks-linux upgrade) upgrade-run)
                          '(("apt-get" "upgrade" "-y")) #:port port)))
                      (written? ((@@ (heks-linux upgrade) upgrade-write-report!)
                                 (upgrade-report-path) 'user results))
                      (document (describe-desktop))
                      (json (describe-json))
                      (report (assoc-ref (assoc-ref document 'upgrade) 'report)))
                 (list
                  (assert-true written?
                    #:name "The account's report is written beside its stamp")
                  (assert-equal #:expect 'user
                    #:got (assq-ref report 'half)
                    #:name "The document carries the half that ran")
                  (assert-true (contains? json "unchanged")
                    #:name "And the JSON document carries what changed nothing")))))))
      (when (file-exists? state) (system* "rm" "-rf" state))
      cases)))

(define (spec)
  (veritas-run machine-suite
    (suite "The Last Upgrade Report"
      (test "The Report Travels In The Document" (upgrade-report-cases)))))
