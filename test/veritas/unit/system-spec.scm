;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux system).
;;
;; The module answers two questions about a machine - what it should have
;; system-wide, and which of that it already has - and every probe is a file, a
;; directory listing or one `id', so the cases are a made-up root and the commands
;; the module says are missing.  No machine is touched: a scratch directory
;; standing in for @file{/etc} is the whole fixture.
;;
;; The case worth having is the idempotent one.  A reconfigure that re-runs
;; `systemctl enable --now libvirtd.service' on a machine that has had it since
;; the install is a command that costs a second per service and prints nothing,
;; and it hides the day it stops being a no-op.  So a machine whose links, groups
;; and files all match is asserted to produce no command at all, and a machine
;; that has drifted is asserted to produce exactly the ones it is missing.
;;
;; The other cases that earn their keep are the ones where the two targets
;; differ: Debian's administrator is in `sudo' and Void's in `wheel', `socklog' is
;; a group Void's log has and Debian's journal does not, and sudo's drop-in is
;; Void's answer while Debian ships the rule already.  And the names a machine
;; does not ship - a payload-only service, a group the packages never created, a
;; unit with no file - are skipped rather than failed: a reconfigure that fails
;; where a package is missing is one nobody can run.

;;; Code:

(define-module (veritas unit system-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux containers)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux system)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:export (spec))

;; One scratch root per case, named for the process and a counter rather than
;; for a random number: the suite runs its cases in fibers inside one process,
;; and two cases that drew the same number would write into one tree.
(define scratch-counter 0)

(define* (machine #:key (dirs '()) (files '()) (groups '()))
  "Return a scratch root holding DIRS, FILES and an @file{/etc/group} of GROUPS.

DIRS are directories and FILES are @code{(path . contents)} pairs, both relative
to the root.  GROUPS become @file{/etc/group} entries, which is the file the
module asks whether a group exists."
  (set! scratch-counter (+ scratch-counter 1))
  (let ((root (format #f "/tmp/heks-system-spec-~a-~a"
                      (getpid) scratch-counter)))
    (for-each (lambda (path)
                (system* "mkdir" "-p" (format #f "~a/~a" root path)))
              dirs)
    (for-each (lambda (file)
                (let ((path (format #f "~a/~a" root (car file))))
                  (system* "mkdir" "-p" (dirname path))
                  (call-with-output-file path
                                         (lambda (port) (display (cdr file) port)))))
              (if (null? groups)
                files
                (append files
                        (list (cons "etc/group"
                                    (group-file groups))))))
    root))

(define (group-file groups)
  "Return what @file{/etc/group} holds for GROUPS."
  (string-append
   (string-join (map (lambda (group index)
                       (format #f "~a:x:~a:" group (+ 1000 index)))
                     groups (iota (length groups)))
                "\n")
   "\n"))

(define (mentions? commands path)
  "Return @code{#t} when one of COMMANDS names PATH."
  (not (eq? #f (member path (append-map identity commands)))))

(define (wants? commands argv)
  "Return @code{#t} when COMMANDS holds a command with ARGV's words."
  (not (eq? #f (member argv commands))))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

;; What a Void machine ships: the package directories, and the two wants a
;; package cannot make - sudo's drop-in and the polkit rule.
(define void-groups
  '("wheel" "video" "audio" "input" "kvm" "plugdev" "libvirt"))

(define (void-services)
  '("etc/sv/dbus" "etc/sv/libvirtd" "etc/sv/virtlogd" "etc/sv/greetd"
    "etc/sv/agetty-tty1"))

(define (void-links)
  '("etc/runit/runsvdir/default/dbus"
    "etc/runit/runsvdir/default/greetd"))

(define (polkit-file)
  (cons "etc/polkit-1/rules.d/49-heks-wheel.rules" (polkit-wheel-rules)))

(define (sudoers-file)
  (cons "etc/sudoers.d/10-heks-wheel" (system-sudoers)))

(define (firewall-file)
  (cons "etc/nftables.conf" (system-firewall-conf)))

(define (runit-cases)
  "Return the cases for a Void machine that has drifted."
  (let* ((root (machine #:dirs (append (void-services)
                                       (void-links)
                                       '("etc/runit/runsvdir/default/agetty-tty1"))
                        #:groups void-groups))
         (commands (system-pending-commands #:root root #:init 'runit
                                            #:groups '("wheel" "video")
                                            #:user "joe" #:stage "/stage")))
    (list
     (assert-true (wants? commands (list "install" "-D" "-m" "440"
                                         "/stage/10-heks-wheel"
                                         "/etc/sudoers.d/10-heks-wheel"))
       #:name "sudo's drop-in is installed, because the account is in wheel")
     (assert-true (wants? commands (list "install" "-D" "-m" "644"
                                         "/stage/49-heks-wheel.rules"
                                         "/etc/polkit-1/rules.d/49-heks-wheel.rules"))
       #:name "And so is the polkit rule, so the administrator is not asked")
     (assert-true (wants? commands (list "usermod" "-aG" "kvm" "joe"))
       #:name "The account joins the group the monitor needs")
     (assert-true (wants? commands (list "usermod" "-aG" "libvirt" "joe"))
       #:name "And the one libvirt's socket belongs to")
     (assert-true (not (wants? commands (list "usermod" "-aG" "wheel" "joe")))
       #:name "The group the account is in already is not asked for again")
     (assert-true (wants? commands (list "ln" "-sfn" "/etc/sv/libvirtd"
                                         "/etc/runit/runsvdir/default/"))
       #:name "A service with no link is linked, through Void's own command")
     (assert-true (wants? commands (list "ln" "-sfn" "/etc/sv/virtlogd"
                                         "/etc/runit/runsvdir/default/"))
       #:name "And so is the log daemon libvirtd connects to")
     (assert-true (not (mentions? commands "/etc/sv/dbus"))
       #:name "A service that is already linked is not linked again")
     (assert-true (not (mentions? commands "heks-snapshot"))
       #:name "A service this machine does not ship is skipped, not failed")
     (assert-true (wants? commands
                          (list "touch"
                                (format #f "~a/etc/sv/agetty-tty1/down" root)))
       #:name "The getty greetd took the console from is parked with a down file")
     (assert-true (wants? commands
                          (list "rm" "-f"
                                "/etc/runit/runsvdir/default/agetty-tty1"))
       #:name "And its link comes out, so a login prompt cannot come back"))))

(define (unshipped-group-cases)
  "Return the cases for a group the machine does not have."
  (let* ((root (machine #:dirs (void-services)
                        #:groups '("wheel" "video" "audio" "input" "kvm"
                                   "libvirt")))
         (commands (system-pending-commands #:root root #:init 'runit
                                            #:groups '()
                                            #:user "joe" #:stage "/stage")))
    (list
     (assert-true (not (mentions? commands "socklog"))
       #:name "A group /etc/group does not name is not one to join")
     (assert-true (wants? commands (list "usermod" "-aG" "kvm" "joe"))
       #:name "And the ones it does name are"))))

(define (systemd-cases)
  "Return the cases for a Debian machine."
  (let* ((root (machine #:dirs '("usr/lib/systemd/system/bluetooth.service"
                                 "etc/systemd/system/multi-user.target.wants"
                                 "etc/systemd/system/heks-firstboot.service"
                                 "usr/lib/systemd/system/virtlogd.socket")
                        #:files (list (cons (format #f "etc/systemd/system/~a/bluetooth.service"
                                                    "multi-user.target.wants")
                                            ""))
                        #:groups '("sudo" "video" "audio" "input" "kvm"
                                   "libvirt")))
         (commands (system-pending-commands #:root root #:init 'systemd
                                            #:groups '("sudo" "video")
                                            #:user "joe" #:stage "/stage")))
    (list
     (assert-true (wants? commands (list "systemctl" "enable" "--now"
                                         "virtlogd.socket"))
       #:name "A unit that is not enabled is enabled and started")
     (assert-true (not (mentions? commands "bluetooth.service"))
       #:name "A unit a preset already linked is left alone")
     (assert-true (not (mentions? commands "libvirtd.service"))
       #:name "A unit the machine does not have is skipped, not failed")
     ;; The first boot's unit is the medium's own, and a machine installed from
     ;; the medium carries it: a reconfigure that did not know the name would
     ;; leave a machine whose setup had been disabled with nothing to put it back.
     (assert-true (wants? commands (list "systemctl" "enable" "--now"
                                         "heks-firstboot.service"))
       #:name "A machine carrying the first-boot unit has it enabled")
     (assert-true (not (wants? commands (list "usermod" "-aG" "sudo" "joe")))
       #:name "The account is already in the distribution's administrator group")
     (assert-true (wants? commands (list "usermod" "-aG" "kvm" "joe"))
       #:name "A group it is not in is one it joins, the same as on Void")
     (assert-true (wants? commands (list "install" "-D" "-m" "644"
                                         "/stage/49-heks-wheel.rules"
                                         "/etc/polkit-1/rules.d/49-heks-wheel.rules"))
       #:name "The polkit rule is written here too")
     (assert-true (not (mentions? commands "10-heks-wheel"))
       #:name "sudo's drop-in is not: Debian's own rule names the sudo group"))))

(define (provisioned-cases)
  "Return the cases for a machine that matches the tree already."
  (let*
    ((root (machine #:dirs (append (void-services)
                                   (append (void-links)
                                           '("etc/runit/runsvdir/default/libvirtd"
                                             "etc/runit/runsvdir/default/virtlogd"))
                                   '("etc/sv/agetty-tty1/down"))
                    #:files (list (polkit-file) (sudoers-file) (firewall-file)
                                  (containers-file "joe")
                                  (cons "etc/subgid" (containers-subordinate-ids "joe")))
                    #:groups void-groups))
     (commands (system-pending-commands #:root root #:init 'runit
                                        #:groups void-groups
                                        #:user "joe" #:stage "/stage")))
    (list
     (assert-equal #:expect '() #:got commands
       #:name "A machine that matches the tree has no command left to run"))))

(define (same-bytes-cases)
  "Return the cases for a file that is there with other contents."
  (let* ((root (machine #:dirs '("etc/sudoers.d" "etc/polkit-1/rules.d")
                        #:files (list (cons "etc/sudoers.d/10-heks-wheel"
                                            "# edited by hand\n")
                                      (polkit-file) (firewall-file))
                        #:groups void-groups))
         (files (system-pending-files #:root root #:init 'runit)))
    (list
     (assert-equal #:expect (list (system-sudoers-path))
       #:got (map car files)
       #:name "A file whose bytes differ is the one the plan names")
     (assert-true (null? (system-pending-files #:root root #:init 'systemd))
       #:name "And Debian's plan has no sudoers file at all"))))

(define (firewall-cases)
  "Return the cases for the firewall the tree provisions.

The ruleset is a file like the two rules above it, and it is also what the kernel
is running: a machine whose file was the old one keeps the old rules until nft
reads the new file, so writing it and loading it are two steps of one answer -
and a machine that already holds the tree's ruleset has neither step to run."
  (let* ((old "# /etc/nftables.conf -- the ruleset before the guests' DHCP\n")
         (void-root (machine #:dirs (append (void-services)
                                            '("etc/sv/nftables"))
                             #:files (list (cons "etc/nftables.conf" old))
                             #:groups void-groups))
         (void-commands (system-pending-commands #:root void-root #:init 'runit
                                                 #:groups void-groups
                                                 #:user "joe" #:stage "/stage"))
         (debian-root (machine
                       #:dirs '("usr/lib/systemd/system/nftables.service"
                                "usr/lib/systemd/system/multi-user.target.wants")
                       #:files (list (cons "etc/nftables.conf" old))
                       #:groups '("sudo")))
         (debian-commands (system-pending-commands #:root debian-root
                                                   #:init 'systemd
                                                   #:groups '("sudo")
                                                   #:user "joe" #:stage "/stage"))
         (current-root (machine #:dirs (append (void-services)
                                               '("etc/sv/nftables"))
                                #:files (list (polkit-file) (sudoers-file)
                                              (firewall-file))
                                #:groups void-groups))
         (current (system-pending-commands #:root current-root #:init 'runit
                                           #:groups void-groups
                                           #:user "joe" #:stage "/stage"))
         (bare-root (machine #:files (list (cons "etc/nftables.conf" old))
                             #:groups void-groups))
         (bare (system-pending-commands #:root bare-root #:init 'runit
                                        #:groups void-groups
                                        #:user "joe" #:stage "/stage")))
    (list
     (assert-true (wants? void-commands
                          (list "install" "-D" "-m" "644"
                                "/stage/nftables.conf"
                                (system-firewall-path)))
       #:name "A Void machine's old ruleset is replaced by the tree's")
     (assert-true (wants? void-commands
                          (list "nft" "-f" (system-firewall-path)))
       #:name "And the kernel is given the new one")
     (assert-true (wants? debian-commands
                          (list "install" "-D" "-m" "644"
                                "/stage/nftables.conf"
                                (system-firewall-path)))
       #:name "A Debian machine gets the ruleset too")
     (assert-true (wants? debian-commands
                          (list "nft" "-f" (system-firewall-path)))
       #:name "And loads it, the same way Void does")
     (assert-true (wants? debian-commands
                          (list "systemctl" "enable" "--now"
                                "nftables.service"))
       #:name "And the unit that loads it at boot is enabled")
     (assert-true (not (mentions? current "nftables.conf"))
       #:name "A machine whose ruleset matches the tree's is not rewritten")
     (assert-true (not (mentions? current "nft"))
       #:name "Nor is its kernel reloaded")
     (assert-true (contains? (system-firewall-conf) "iifname \"virbr*\"")
       #:name "The ruleset lets a guest on libvirt's bridge ask for an address")
     (assert-true (contains? (system-firewall-conf)
                             "iifname \"virbr*\" udp dport { 53, 67, 547 } accept")
       #:name "And lets the same guest ask this machine's server for a name")
     (assert-true (contains? (system-firewall-conf)
                             "iifname \"virbr*\" tcp dport 53 accept")
       #:name "A guest's DNS answer too big for a datagram arrives too")
     (assert-true (wants? bare
                          (list "install" "-D" "-m" "644"
                                "/stage/nftables.conf"
                                (system-firewall-path)))
       #:name "A machine with no nftables service is still given the file")
     (assert-true (not (mentions? bare "nft"))
       #:name "And no command that would fail for want of the package"))))

(define (elevation-cases)
  "Return the cases for asking root once, and only when it has to ask.

The sentence \"asking once\" under a credential @command{sudo} already holds is
a task that says it is asking and does not - a machine whose last task left a
credential in the terminal sees it proceed with no prompt at all.  The case
answers the commands sudo would have run, so a cached credential and a missing
one can both be checked without a terminal or a password.
  "
  (let* ((cached-calls '())
         (cached-run (lambda (argv)
                       (set! cached-calls (cons argv cached-calls))
                       0))
         (cached-port (open-output-string))
         (cached (system-root-granted? #:root? #f #:run cached-run
                                       #:port cached-port))
         (missing-calls '())
         (missing-run (lambda (argv)
                        (set! missing-calls (cons argv missing-calls))
                        (if (equal? argv '("sudo" "-n" "true")) 1 0)))
         (missing-port (open-output-string))
         (missing (system-root-granted? #:root? #f #:run missing-run
                                        #:port missing-port)))
    (list
     (assert-true cached
       #:name "A cached credential is an answer")
     (assert-equal #:expect '(("sudo" "-n" "true"))
       #:got (reverse cached-calls)
       #:name "The credential is looked at, and nobody is asked")
     (assert-equal #:expect ""
       #:got (get-output-string cached-port)
       #:name "And the machine is not told it is being asked when it is not")
     (assert-true missing
       #:name "A missing credential is asked for, once")
     (assert-equal #:expect '(("sudo" "-n" "true") ("sudo" "-v"))
       #:got (reverse missing-calls)
       #:name "The non-interactive probe is followed by the prompt")
     (assert-true (contains? (get-output-string missing-port) "asking once")
       #:name "And that prompt is the one the sentence belongs to"))))

(define (dry-run-cases)
  "Return the cases for the plan without the changes."
  (let* ((root (machine #:dirs (void-services) #:groups void-groups))
         (plan (lambda ()
                 (with-output-to-string
                   (lambda ()
                     (system-reconfigure #:root root #:init 'runit
                                         #:groups '("wheel")
                                         #:user "joe"
                                         #:dry-run? #t)))))
         (printed (plan))
         (again (plan)))
    (list
     (assert-true (contains? printed "Void (runit)")
       #:name "A dry run says which machine it thinks this is")
     (assert-true (contains? printed "ln -sfn /etc/sv/libvirtd")
       #:name "It prints the commands it would run")
     (assert-true (contains? printed "commands to run")
       #:name "And how many there are, so a run is not a surprise")
     (assert-true (contains? printed "log out and back in")
       #:name "It says that a new group needs a session that was started after it")
     (assert-true (string=? printed again)
       #:name "It changes nothing, so the second run prints the same plan"))))

(define (containers-file user)
  "Return the two @file{/etc/subuid} files a machine already carrying the range holds."
  (cons "etc/subuid" (containers-subordinate-ids user)))

(define (subid-cases)
  "Return the cases for the ids a rootless container maps the account onto."
  (let* ((without (machine #:dirs (append (void-services) (void-links))
                           #:groups void-groups))
         (commands (system-pending-commands #:root without #:init 'runit
                                            #:groups '("wheel" "video")
                                            #:user "joe" #:stage "/stage"))
         (with (machine #:dirs (append (void-services) (void-links))
                        #:files (list (containers-file "joe"))
                        #:groups void-groups))
         (settled (system-pending-commands #:root with #:init 'runit
                                           #:groups '("wheel" "video")
                                           #:user "joe" #:stage "/stage")))
    (list
     (assert-true (wants? commands (list "usermod"
                                         "--add-subuids"
                                         (containers-subid-range)
                                         "--add-subgids"
                                         (containers-subid-range)
                                         "joe"))
       #:name "An account with no subordinate ids is given the first range shadow hands out")
     (assert-true (not (mentions? settled "subuid"))
       #:name "And an account that has them is not given them again"))))

(define system-suite
  (suite "The Machine Is Caught Up With The Tree"
    (test "A Void Machine Gets The Links, Groups And Rules It Is Missing"
      (runit-cases))
    (test "An Account With No Subordinate Ids Is Given Them" (subid-cases))
    (test "A Group The Machine Does Not Have Is Not Joined"
      (unshipped-group-cases))
    (test "A Debian Machine Gets The Units And Groups It Is Missing"
      (systemd-cases))
    (test "A Provisioned Machine Runs Nothing" (provisioned-cases))
    (test "A File With Other Bytes Is The One Rewritten" (same-bytes-cases))
    (test "The Firewall Is Written And Loaded Only When It Differs"
      (firewall-cases))
    (test "Root Is Asked For Only When It Has To Ask" (elevation-cases))
    (test "A Dry Run Says What Would Happen" (dry-run-cases))))

(define (spec)
  (veritas-run system-suite))
