;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux ssh).  The module renders the client config from
;; one table of hosts, and the agent either as systemd files or as the command
;; the session runs, so the tests read the rendered text the way ssh(1) and the
;; init system will: a Host keyword that starts in the first column, one
;; IdentityFile per host, and an agent socket that is named the same way in the
;; environment file and in the service, or in the session's own command.

;;; Code:

(define-module (veritas unit ssh-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux ssh)
  #:use-module (heks-linux services)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (config-occurs? fragment)
  "Whether the rendered @file{~/.ssh/config} contains @var{fragment}."
  (not (eq? #f (string-contains (ssh-config) fragment))))

(define (host-blocks)
  "Return the rendered config split into Host blocks, without the header."
  (filter (lambda (line) (not (string-null? line)))
          (cdr (string-split (ssh-config) #\newline))))

(define (host-lines)
  "Return every rendered @code{Host} line."
  (filter (lambda (line) (string-prefix? "Host " line))
          (host-blocks)))

(define (host-fields host)
  "Return one flat host plist as @code{(KEY . VALUE)} pairs.

The table is a plist because that is how ssh_config reads; the tests ask it
questions by keyword, so they turn it back into pairs the same way the module
does - without importing that helper, which is the module's and not the spec's."
  (let loop ((items host) (pairs '()))
    (if (null? items)
      (reverse pairs)
      (loop (cddr items)
            (cons (cons (car items) (cadr items)) pairs)))))

(define ssh-suite
  (suite "SSH Suite"

    (test "Keys Are Added To The Agent On First Use"
      ;; This single option is what makes a passphrase-protected key
      ;; cost one prompt instead of one per push.
      (assert-true (config-occurs? "AddKeysToAgent yes")
        #:name
        "The config should hand a used key to the agent"))

    (test "Every Host In The Table Is Rendered"
      (assert-equal #:expect (length (ssh-hosts))
        #:got (length (host-lines))
        #:name
        "There should be exactly one Host line per entry")
      ;; Asked of the table rather than of a hardcoded alias: which forges this
      ;; table names changes, and a test that spells one of them out is a test
      ;; that has to be edited with it.
      (for-each (lambda (host)
                  (let ((name (assoc-ref (host-fields host) "Host")))
                    (assert-true (config-occurs? (format #f "Host ~a" name))
                      #:name
                      (format #f "The ~a host should be rendered" name))))
                (ssh-hosts)))

    (test "The Shipped Table Names No Machine Of Somebody Else's"
      ;; This table renders into every installer's ~/.ssh/config.  An address
      ;; literal is one person's server: it is a target list once the tree is
      ;; public, and a host nobody asked for on every other machine.  A host
      ;; that is somebody's goes in ~/.config/heks-linux/ssh-settings.scm.
      (let ((ipv4 (make-regexp "^[0-9]{1,3}(\\.[0-9]{1,3}){3}$")))
        (for-each (lambda (host)
                    (let* ((pairs (host-fields host))
                           (name (assoc-ref pairs "Host"))
                           (hostname (assoc-ref pairs "HostName")))
                      (assert-true (not (and hostname
                                          (regexp-exec ipv4 hostname)))
                        #:name
                        (format #f
                                "~a should name a service, not an address"
                                name))))
                  (ssh-hosts))))

    (test "Host Keywords Start In The First Column"
      (assert-true (not (config-occurs? "\n     Host "))
        #:name
        "Host is a block header, not an option: it must not be indented")
      (assert-true (config-occurs? "\n     HostName github.com")
        #:name "The options under a Host block stay indented"))

    (test "Identities Are Declared Per Host"
      (assert-true (config-occurs? "IdentityFile ~/.ssh/personal_github")
        #:name "GitHub should use the personal key")
      (assert-true (config-occurs? "IdentityFile ~/.ssh/gitlab_prive")
        #:name "Codeberg should use its own key")
      ;; Every host, not merely the first: an agent that offers the whole
      ;; keyring to a host tells that host which keys this machine holds.
      (for-each (lambda (host)
                  (let ((name (assoc-ref (host-fields host) "Host")))
                    (assert-equal #:expect "yes"
                      #:got (assoc-ref (host-fields host) "IdentitiesOnly")
                      #:name
                      (format #f "~a should pin the identity it offers" name))))
                (ssh-hosts)))

    (test "Non-Default Ports Are Rendered"
      ;; No shipped host listens off 22 - both are forges - so a table of its
      ;; own is what puts a port through the renderer.
      (let ((before (ssh-hosts)))
        (dynamic-wind
          (lambda () #t)
          (lambda ()
            (ssh-hosts '(("Host" "nas"
                          "HostName" "nas.example.invalid"
                          "User" "me"
                          "Port" "2323"
                          "IdentityFile" "~/.ssh/nas"
                          "IdentitiesOnly" "yes")))
            (assert-true (config-occurs? "\n     Port 2323")
              #:name
              "A host on a non-default port should carry it, as an option"))
          (lambda () (ssh-hosts before)))))

    (test "The Environment File Names The Agent Socket"
      (let ((rendered (ssh-agent-environment)))
        (assert-true (not (eq? #f
                               (string-contains
                                rendered
                                (format #f "SSH_AUTH_SOCK=~a"
                                        (ssh-agent-socket)))))
          #:name
          "The exported socket should be the one the agent listens on")))

    (test "The Provider Decides Socket And Unit Together"
      ;; The two must never disagree: an environment file pointing at
      ;; a socket no unit creates is a passphrase prompt waiting to
      ;; happen, and it looks like ssh being broken.
      (let ((provider (ssh-agent-provider)))
        (dynamic-wind
          (lambda () #t)
          (lambda ()
            (ssh-agent-provider 'agent)
            (assert-equal #:expect "ssh-agent.service"
              #:got (ssh-agent-unit)
              #:name
              "Without a keyring agent the plain unit is used")
            (assert-equal #:expect "${XDG_RUNTIME_DIR}/ssh-agent.socket"
              #:got (ssh-agent-socket)
              #:name
              "and the plain socket is exported")

            (ssh-agent-provider 'gcr)
            (assert-equal #:expect "gcr-ssh-agent.socket"
              #:got (ssh-agent-unit)
              #:name
              "With the keyring agent its socket unit is used")
            (assert-equal #:expect "${XDG_RUNTIME_DIR}/gcr/ssh"
              #:got (ssh-agent-socket)
              #:name
              "and the keyring socket is exported"))
          (lambda () (ssh-agent-provider provider)))))

    (test "The Plain Agent Unit Is A Detached Agent"
      (let ((unit (ssh-agent-service)))
        (assert-true (not (eq? #f (string-contains unit "Type=simple")))
          #:name "The agent should not fork into the background twice")
        (assert-true (not (eq? #f
                               (string-contains
                                unit
                                "ssh-agent -D -a %t/ssh-agent.socket")))
          #:name
          "The agent should listen on the runtime directory socket")
        (assert-true (not (eq? #f
                               (string-contains
                                unit "WantedBy=default.target")))
          #:name "The unit should be enabled with the user session")))

    (test "The Session Agent Listens Beside The Identities"
      (assert-true (string-prefix? "/" (ssh-agent-session-socket))
        #:name
        "A session path has to be absolute, because Niri does not expand it")
      (assert-true (string-suffix? "/.ssh/agent.sock"
                                   (ssh-agent-session-socket))
        #:name
        "It should live in the 0700 directory that holds the keys"))

    (test "The Session Agent Is Started Once And Survives A Reload"
      (let ((command (ssh-agent-session-command)))
        (assert-true (not (eq? #f (string-contains command "flock -n ")))
          #:name "Niri re-runs its startups, so the agent starts under a lock")
        (assert-true (not (eq? #f (string-contains command "rm -f ")))
          #:name "A stale socket from a dead session should go under it")
        (assert-true (not (eq? #f (string-contains command
                                                   "ssh-agent -D -a")))
          #:name "The plain agent should be detached and told where to listen")
        (assert-true (not (eq? #f
                               (string-contains command
                                                (ssh-agent-session-socket))))
          #:name "and the socket it listens on should be the one exported")))))

(define (spec)
  ;; The SSH agent is the session's or the user manager's; the suite pins the
  ;; target's init system, which is the one that starts it from the session.
  (parameterize ((init-system 'runit))
    (veritas-run ssh-suite)))
