;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The ids a rootless container maps: the range an account is given in
;; @file{/etc/subuid} and @file{/etc/subgid}, and the two files' own paths.
;;
;; This is the half of @code{(heks-linux containers)} that is arithmetic and a
;; format string, and it is a module of its own because of who reads it: the
;; installer writes these two files into the machine it is installing, and the
;; installer runs on a live medium that carries @command{guile} and the payload
;; and neither guile-scriba nor guile-json - which @code{(heks-linux containers)}
;; imports for the registry and the policy it renders.  Importing the parent
;; module for a range of ids put two packages the medium may not have in front
;; of the wizard's first screen: `no code for module (json)', on tty1.
;;
;; One definition, so the payload, the installer, the Debian first boot and
;; @command{maak system-reconfigure} cannot disagree about the numbers.

;;; Code:

(define-module (heks-linux containers subids)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:export (containers-subid-first
            containers-subid-count
            containers-subid-range
            containers-subordinate-ids
            containers-subuid-path
            containers-subgid-path))

;; The range shadow hands out first, so a machine whose account was given one
;; by `usermod --add-subuids' and a medium this tree builds agree on the
;; numbers: an existing line is not a different answer to the same question.
(define containers-subid-first
  (make-parameter 100000))

(define containers-subid-count
  (make-parameter 65536))

(define containers-subuid-path
  (make-parameter "/etc/subuid"))

(define containers-subgid-path
  (make-parameter "/etc/subgid"))

(define (containers-subid-range)
  "Return the range of ids the account may map, as @command{usermod} spells it.

@code{usermod --add-subuids} takes two ids with a dash between them, which is
the same range @file{/etc/subuid} writes as a start and a count: the two spellings
are computed from the same two parameters so they cannot disagree.

@example
(containers-subid-range)
@result{} \"100000-165535\"
@end example"
  (format #f "~a-~a" (containers-subid-first)
          (+ (containers-subid-first) (containers-subid-count) -1)))

(define (containers-subordinate-ids user)
  "Return the line @file{/etc/subuid} and @file{/etc/subgid} carry for @var{user}.

@var{user} is the account rootless containers run as - the one that runs
@command{podman} and @command{distrobox} - and the line is the same in both
files: the user ids the account maps and the group ids it maps are one range.

@example
(containers-subordinate-ids \"joe\")
@result{} \"joe:100000:65536\\n\"
@end example"
  (format #f "~a:~a:~a\n" user (containers-subid-first) (containers-subid-count)))

;;; subids.scm ends here
