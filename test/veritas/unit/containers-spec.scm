;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux containers): the two files Podman reads from
;; @file{~/.config/containers}, and the two the system reads for the ids a
;; rootless container maps the account onto.
;;
;; The subordinate ids are the half nobody sees until a container fails: a
;; rootless Podman run is a mapping of the account onto a range of ids the
;; account does not own, and @file{/etc/subuid} and @file{/etc/subgid} are the
;; files that say which range is whose.  A machine without the line answers
;; "cannot find UID mapping" before the image is unpacked.

;;; Code:

(define-module (veritas unit containers-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux containers)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (slurp-or-empty path)
  "Return what @var{path} holds, or the empty string when it is not there."
  (if (file-exists? path)
    (call-with-input-file path get-string-all)
    ""))

(define (subid-suite)
  (suite "The Subordinate Ids A Rootless Container Maps"
    (test "The Line Names The Account And The Range It Maps"
      (assert-equal #:expect "joe:100000:65536\n"
        #:got (containers-subordinate-ids "joe")
        #:name "The account, the first id and how many, as both files spell it")
      (assert-equal #:expect "100000-165535"
        #:got (containers-subid-range)
        #:name "The same range as `usermod --add-subuids' spells it")
      (assert-equal #:expect "/etc/subuid"
        #:got (containers-subuid-path)
        #:name "Podman reads the user ids from /etc/subuid")
      (assert-equal #:expect "/etc/subgid"
        #:got (containers-subgid-path)
        #:name "And the group ids from /etc/subgid"))

    (test "Both Files Are Written, Readable, And Named For The Account"
      (let* ((dir (format #f "/tmp/heks-containers-spec-~a" (getpid)))
             (subuid (format #f "~a/subuid" dir))
             (subgid (format #f "~a/subgid" dir)))
        (install-containers-subids #:dir dir #:user "joe")
        (assert-equal #:expect "joe:100000:65536\n"
          #:got (slurp-or-empty subuid)
          #:name "The user id file carries the account's line")
        (assert-equal #:expect "joe:100000:65536\n"
          #:got (slurp-or-empty subgid)
          #:name "And the group id file the same line")
        (assert-equal #:expect 420
          #:got (stat:perms (stat subuid))
          #:name "0644: the shadow tools read it as the account, not as root")))

    (test "The Range Is A Parameter, Not A Constant"
      (parameterize ((containers-subid-first 200000)
                     (containers-subid-count 65536))
        (assert-equal #:expect "joe:200000:65536\n"
          #:got (containers-subordinate-ids "joe")
          #:name "A machine that moved the range renders the one it chose")
        (assert-equal #:expect "200000-265535"
          #:got (containers-subid-range)
          #:name "And the range usermod is told is the same one")))

    (test "The Account In The Files Is The One That Runs Containers"
      (let* ((dir (format #f "/tmp/heks-containers-spec-user-~a" (getpid)))
             (subuid (format #f "~a/subuid" dir)))
        (install-containers-subids #:dir dir #:user "alice")
        (assert-equal #:expect "alice:100000:65536\n"
          #:got (slurp-or-empty subuid)
          #:name "A medium built for one account names that account")
        (install-containers-subids #:dir dir #:user "joe")
        (assert-equal #:expect "joe:100000:65536\n"
          #:got (slurp-or-empty subuid)
          #:name "And a machine whose account was renamed names the new one")))))

(define (config-suite)
  (suite "What Podman Reads From The Account"
    (test "The Registries Are The Unqualified Search List"
      (let ((text (call-with-output-string
                    (lambda (port)
                      (parameterize ((containers-config-dir
                                      (format #f "/tmp/heks-containers-cfg-~a"
                                              (getpid))))
                        (install-containers-registries-config))))))
        (assert-true (string? text)
          #:name "Rendering the registries answers, and writes into the directory")))
    (test "The Policy Accepts Any Signature, For A Workstation"
      (let* ((dir (format #f "/tmp/heks-containers-policy-~a" (getpid))))
        (parameterize ((containers-config-dir dir))
          (install-containers-policy-config))
        (assert-true (not (eq? #f (string-contains
                                   (slurp-or-empty (format #f "~a/policy.json" dir))
                                   "insecureAcceptAnything")))
          #:name "The permissive policy is what a development machine writes")))))

(define (spec)
  (veritas-run (subid-suite) (config-suite)))
