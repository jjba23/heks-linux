;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Renders the two files under @file{~/.config/containers} that teach Podman
;; where to look for images and how much to trust them, and the two the system
;; reads for the ids a rootless container maps the account onto:
;;
;; - @file{registries.conf} lists the unqualified search registries, so
;;   @code{podman pull alpine} resolves without an explicit host name.
;; - @file{policy.json} is deliberately permissive
;;   (@code{insecureAcceptAnything}) because this is a developer workstation,
;;   not a hardened registry mirror.  Tighten it in your own
;;   @code{containers-settings.scm} override if that is wrong for you.
;; - @file{/etc/subuid} and @file{/etc/subgid} say which range of ids the
;;   account may map.  A rootless Podman run - and distrobox, which runs one -
;;   maps the account onto ids the account does not own, and without a line for
;;   it the run stops with "cannot find UID mapping" before the image is
;;   unpacked.  The range is the first one shadow hands out, so a machine that
;;   had `usermod --add-subuids' run on it already carries the same numbers.
;;
;; Note that Podman itself is installed through the distributions' package
;; lists; this module only owns the configuration.

;;; Code:

(define-module (heks-linux containers)
  #:declarative? #t
  #:use-module (json)
  #:use-module (heks-linux prelude)
  #:use-module (scriba scriba)
  #:use-module (scriba auto)
  #:export (install-containers-registries-config
            install-containers-policy-config containers-config-dir
            containers-registries-config-filename
            containers-policy-config-filename
            containers-subid-first containers-subid-count
            containers-subid-range containers-subordinate-ids
            containers-subuid-path containers-subgid-path
            install-containers-subids))

(define s
  (scriba-auto-logger))

;; Name of the registry search-list file (Podman reads exactly this name).
(define containers-registries-config-filename
  (make-parameter "registries.conf"))

;; Directory receiving both files; defaults to @file{~/.config/containers}.
(define containers-config-dir
  (make-parameter (format #f "~a/.config/containers"
                          (or (getenv "HOME") "/tmp"))))

;; Name of the signature policy file.  Podman also honours
;; @file{/etc/containers/policy.json}; the user-level file takes precedence for
;; rootless containers.
(define containers-policy-config-filename
  (make-parameter "policy.json"))

(define (install-containers-registries-config)
  "Write the unqualified search registries to @code{containers-config-dir}.

Unlike the policy file this one is not derived from user settings, so it has no
local override to load."
  (log-info s "Installing Containers Registries configuration")
  (install-config-file! #:name (containers-registries-config-filename)
                        #:dir (containers-config-dir)
                        #:contents "
unqualified-search-registries = [
       'docker.io',
       'registry.fedoraproject.org',
       'registry.access.redhat.com',
       'registry.centos.org'
]")
  (log-success s "Installed Containers Registries configuration"))

(define (install-containers-policy-config)
  "Write a permissive Podman signature policy to @code{containers-config-dir}.

Local overrides are read from
@code{$XDG_CONFIG_HOME/heks-linux/containers-settings.scm} first."
  (log-info s "Installing Containers Policy configuration")
  (load-local-overrides '(heks-linux containers) 'containers-settings)
  (install-config-file! #:name (containers-policy-config-filename)
                        #:dir (containers-config-dir)
                        #:contents (scm->json-string
                                    `((default . #(((type . insecureAcceptAnything)))))))
  (log-success s "Installed Containers Policy configuration"))

;; ===========================================
;; The ids a rootless container maps
;; ===========================================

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

(define* (install-containers-subids #:key (dir "/etc") user)
  "Write @file{subuid} and @file{subgid} into @var{dir} for @var{user}.

@var{dir} is the root of the filesystem the files are written into: the payload
of a medium being built, or the machine's own @file{/etc}.  @var{user} is the
account, and it is required: the files name one account, and a guess from the
environment is a file written for whoever ran a build.  0644 because the shadow
tools read them as the account that asks for the mapping."
  (unless (string? user)
    (error "install-containers-subids: the account the ids are for is needed" user))
  (log-info s "Installing the subordinate ids for ~a" user)
  (install-config-file! #:name "subuid"
                        #:dir dir
                        #:contents (containers-subordinate-ids user)
                        #:perms 420)
  (install-config-file! #:name "subgid"
                        #:dir dir
                        #:contents (containers-subordinate-ids user)
                        #:perms 420)
  (log-success s "Installed the subordinate ids for ~a" user))

;;; containers.scm ends here
