;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux upgrade).
;;
;; The module is two answers: what a machine runs to upgrade itself, and the files
;; that make it run without anybody there.  Both are data, so the cases are argv
;; lists and rendered text rather than a machine being upgraded - the one thing a
;; test must never do.
;;
;; What is worth asserting: that the privileged half and the account's half never
;; claim each other's work (a root run must not `guix pull' into a user's profile,
;; and the session must not try `xbps-install'), that a manager the settings leave
;; out is a manager that is not run, and that the schedule asks for the one program
;; on both init systems.  The collection is the case with a condition: its install
;; runs only when there are archives to install, because an install of nothing is
;; a failure report about a machine that did nothing wrong.

;;; Code:

(define-module (veritas unit upgrade-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux services)
  #:use-module (heks-linux upgrade)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (wants? commands argv)
  "Return @code{#t} when @var{commands} holds a command with ARGV's words."
  (not (eq? #f (member argv commands))))

(define (names commands)
  "Return the program each of @var{commands} starts."
  (map car commands))

(define (system-cases)
  "Return the cases for the half a root service runs."
  (let ((commands (upgrade-system-commands
                   #:managers '(xbps apt)
                   #:manager 'xbps
                   #:collection-files '("/repo/dist/xbps/balkr-1.2.1_1.x86_64.xbps"))))
    (list
     (assert-true (wants? commands '("xbps-install" "-Suy"))
       #:name "Void's own upgrade is one command")
     (assert-true (wants? commands '("apt-get" "update"))
       #:name "Debian's is two, the index first")
     (assert-true (wants? commands '("apt-get" "upgrade" "-y"))
       #:name "And then the upgrade, without a question")
     (assert-true
       (wants? commands
               (list "xbps-install" "--yes"
                     "/repo/dist/xbps/balkr-1.2.1_1.x86_64.xbps"))
       #:name "The collection is installed from the archives this tree built")
     (assert-true (not (member "guix" (names commands)))
       #:name "Nothing here pulls a Guix profile: that is the account's half")
     (assert-true (not (member "nix" (names commands)))
       #:name "And nothing here touches a Nix profile either"))))

(define (system-without-collection-cases)
  "Return the cases for a root run with no archives to install."
  (let ((commands (upgrade-system-commands #:managers '(xbps)
                                           #:collection-files '())))
    (list
     (assert-true (wants? commands '("xbps-install" "-Suy"))
       #:name "The system upgrade still runs")
     (assert-true (not (member "xbps-install" (cdr (names commands))))
       #:name "And the collection's install is not one of the commands"))))

(define (user-cases)
  "Return the cases for the half the session runs."
  (let ((commands (upgrade-user-commands
                   #:managers '(guix nix flatpak)
                   #:pins? #t
                   #:collection '("maak" "xbps-build"))))
    (list
     (assert-equal #:expect '("heks-pins" "--update") #:got (car commands)
       #:name "The pins move first, so the pulls below read the new ones")
     (assert-true (wants? commands '("guix" "pull" "--channels=channels.scm"))
       #:name "The pins are the channels file, and pulling reads it")
     (assert-true (wants? commands '("guix" "upgrade"))
       #:name "And the profile moves with them")
     (assert-true (wants? commands (list "maak" "xbps-build"))
       #:name "The collection is built here, where its checkout is")
     (assert-true (not (member "xbps-install" (names commands)))
       #:name "Installing is not the account's: a build needs no root"))))

(define (settings-cases)
  "Return the cases for a machine that turns a manager off."
  (list
   (assert-true (null? (upgrade-user-commands #:managers '() #:pins? #f
                                              #:collection #f))
     #:name "A machine that asked for nothing gets nothing")
   (assert-equal #:expect '(("guix" "pull" "--channels=channels.scm")
                            ("guix" "upgrade")
                            ("guix" "gc"))
     #:got (upgrade-user-commands #:managers '(guix) #:pins? #f
                                  #:collection #f)
     #:name "And one that asked for Guix gets only Guix")
   (assert-true (upgrade-enabled?)
     #:name "The schedule is on unless a machine says otherwise")))

(define (schedule-cases)
  "Return the cases for the files that run it unattended."
  (list
   (let ((text (parameterize ((init-system 'runit)) (upgrade-runit-service))))
     (assert-true (contains? text "heks-upgrade --system")
       #:name "runit's loop runs the root half")
     (assert-true (contains? text "sleep 86400")
       #:name "And sleeps a day between runs"))
   (assert-true (contains? (upgrade-program) "upgrade-main")
     #:name "The launcher calls the entry point the module exports")
   (let ((text (parameterize ((init-system 'systemd))
                 (upgrade-systemd-timer))))
     (assert-true (contains? text "OnUnitActiveSec=1d")
       #:name "systemd's timer counts the day from the last run")
     (assert-true (contains? text "Persistent=true")
       #:name "And catches up a day the machine was off"))
   (let ((entries (parameterize ((init-system 'runit)) (upgrade-schedule))))
     (assert-true (not (eq? #f (assoc "/etc/sv/heks-upgrade/run" entries)))
       #:name "The runit schedule is where runit reads it")
     (assert-true (not (eq? #f (assoc "/etc/sv/heks-upgrade/log/run" entries)))
       #:name "With the log service the other services of this tree have"))))

(define (live-cases)
  "Return the cases for a machine running from a medium.
  ;; A live medium is the one place an unattended upgrade must not run: the root
  ;; is a squashfs under an overlay in RAM, so what an upgrade writes is gone at
  ;; the next boot - and on a stick with a small overlay it is a machine that
  ;; fills its memory upgrading itself.  Void's medium leaves the service out; the
  ;; Debian one shares its rootfs with the machine installed from it, so the
  ;; timer's condition and this check are what keep the two apart."
  (list
   (let ((port (open-output-string)))
     (assert-true (parameterize ((upgrade-root-filesystem "overlay"))
                    (upgrade-refuses? port))
       #:name "An overlay root is a medium, and the run refuses")
     (assert-true (contains? (get-output-string port) "live medium")
       #:name "Saying so, because a schedule that is silent looks like a machine
               that upgraded"))
   (let ((port (open-output-string)))
     (assert-true (not (parameterize ((upgrade-root-filesystem "btrfs"))
                         (upgrade-refuses? port)))
       #:name "And a machine on a disk is left to upgrade itself")
     (assert-equal #:expect ""
       #:got (get-output-string port)
       #:name "With nothing written about a medium"))
   (assert-true (contains? (parameterize ((init-system 'systemd))
                             (upgrade-systemd-timer))
                           "ConditionKernelCommandLine=!boot=live")
     #:name "The systemd timer is off on the medium and on a disk it is on")))

(define (due-cases)
  "Return the cases for the once-a-day stamp the session keeps."
  (list
   (assert-true (upgrade-due? 1000000 #f)
     #:name "A machine that has never run it is due")
   (assert-equal #:expect #f #:got (upgrade-due? 1000000 1000000)
     #:name "One that ran a moment ago is not")
   (assert-true (upgrade-due? (+ 1000000 (* 25 3600)) 1000000)
     #:name "And one that ran more than a day ago is")))

(define (stamp-cases)
  "Return the cases for the day the account's half last ran, as it is read back.

The stamp is what makes `heks-upgrade --user --daily' one run a day.  A read that
failed silently is a login that runs the whole upgrade every time, so the case
that matters is the one that reads back what the run wrote and asks whether the
machine is due again."
  (let ((state (format #f "/tmp/heks-upgrade-spec-~a" (getpid))))
    (with-environment (list (cons "XDG_STATE_HOME" state))
      (lambda ()
        (list
         (assert-equal #:expect #f
           #:got ((@@ (heks-linux upgrade) upgrade-stamp))
           #:name "A machine that never ran it has no stamp to read")
         (assert-equal #:expect #t
           #:got ((@@ (heks-linux upgrade) upgrade-stamp!))
           #:name "The run records the day it ran")
         (assert-true (number? ((@@ (heks-linux upgrade) upgrade-stamp)))
           #:name "And the stamp reads back as the time it wrote")
         (assert-equal #:expect #f
           #:got (upgrade-due?
                  (current-time)
                  ((@@ (heks-linux upgrade) upgrade-stamp)))
           #:name "So the day it ran is a day it does not run again"))))
    (when (file-exists? state) (system* "rm" "-rf" state))))

(define (debian-cases)
  "Return the cases for a machine whose manager is Debian's."
  (list
   (assert-equal #:expect "dist/deb"
     #:got (upgrade-collection-directory-name #:manager 'apt)
     #:name "The Debian build writes into dist/deb, and the plan reads there")
   (assert-equal #:expect "dist/xbps"
     #:got (upgrade-collection-directory-name #:manager 'xbps)
     #:name "And the Void build's archives stay where they are")
   (assert-true (wants? (upgrade-system-commands
                         #:managers '(apt)
                         #:manager 'apt
                         #:collection-files '("/repo/dist/deb/balkr_1.2.1-1_amd64.deb"))
                        (list "apt-get" "install" "--yes"
                              "/repo/dist/deb/balkr_1.2.1-1_amd64.deb"))
     #:name "And installs the .deb files with apt, not with xbps")))

(define (report-cases)
  "Return the cases for the last-run report and the parsers that fill it.

The report is what a person reads a week after the run: each command, its status,
the outcome its manager's own output shape gives, and the changes that output
names.  A shape nobody recognises is unknown, never \"nothing changed\"."
  (let ((parse (@@ (heks-linux upgrade) upgrade-parse-command)))
    (append
     (let ((parsed (parse 'xbps "balkr-0.2.0_1 -> balkr-0.3.0_1\n")))
       (list
        (assert-equal #:expect 'updated #:got (car parsed)
          #:name "An xbps line that names two versions is a change")
        (assert-equal #:expect '("balkr 0.2.0 -> 0.3.0")
          #:got (cdr parsed)
          #:name "With the version it moved from and to")))
     (let ((parsed (parse 'apt
                          (string-append
                           "The following packages will be upgraded:\n"
                           "  balkr kitty\n"
                           "2 upgraded, 0 newly installed, 0 to remove"
                           " and 1 not upgraded.\n"))))
       (list
        (assert-equal #:expect 'updated #:got (car parsed)
          #:name "apt's paragraph says how many moved")
        (assert-equal #:expect '("balkr" "kitty")
          #:got (cdr parsed)
          #:name "And names the packages it moved")))
     (let ((parsed (parse 'apt
                          "0 upgraded, 0 newly installed, 0 to remove and 3 not upgraded.\n")))
       (list
        (assert-equal #:expect 'unchanged #:got (car parsed)
          #:name "A run that changed nothing says so")
        (assert-equal #:expect '() #:got (cdr parsed)
          #:name "With nothing to list")))
     (list
      (assert-equal #:expect 'unknown
        #:got (car (parse 'apt "something nobody expected\n"))
        #:name "A shape nobody recognises is unknown, not nothing changed")
      (assert-equal #:expect 'updated
        #:got (car (parse 'guix
                          (string-append
                           "Building from this channel:\n"
                           "  guix https://git.example/guix.git a1b2c3d\n")))
        #:name "guix pull's wall names the channel commit it built")
      (assert-equal #:expect 'unchanged
        #:got (car (parse 'flatpak ""))
        #:name "Silence from a manager is a run that changed nothing")))))

(define (report-file-cases)
  "Return the cases for writing, reading and printing the last-run report."
  (let ((state (format #f "/tmp/heks-upgrade-report-spec-~a" (getpid))))
    (let ((cases
           (with-environment
             (list (cons "XDG_STATE_HOME" state))
             (lambda ()
               (let* ((missing (upgrade-report-text))
                      (port (open-output-string))
                      (answer
                       (lambda (argv)
                         (cond
                           [(string=? (car argv) "apt-get")
                            (cons 0 (string-append
                                     "0 upgraded, 0 newly installed, 0 to remove"
                                     " and 0 not upgraded.\n"))]
                           [(string=? (car argv) "guix")
                            (cons 1 "the channel did not fetch\n")]
                           [else (cons 0 "")])))
                      (results
                       (parameterize
                         (((@@ (heks-linux upgrade) upgrade-run-command) answer))
                         ((@@ (heks-linux upgrade) upgrade-run)
                          '(("apt-get" "upgrade" "-y")
                            ("guix" "pull" "--channels=channels.scm"))
                          #:port port)))
                      (written?
                       ((@@ (heks-linux upgrade) upgrade-write-report!)
                        (upgrade-report-path) 'user results))
                      (document (upgrade-report))
                      (text (upgrade-report-text))
                      (blocked (open-output-string))
                      (blocked?
                       ((@@ (heks-linux upgrade) upgrade-write-report!)
                        "/dev/null/heks-upgrade.report" 'user '()
                        #:port blocked)))
                 (list
                  (assert-true (contains? missing "no state directory")
                    #:name "A machine with no state directory says so")
                  (assert-equal #:expect '(0 1)
                    #:got (map (lambda (result) (assq-ref result 'status))
                               results)
                    #:name "The run keeps each command's status")
                  (assert-true (contains? (get-output-string port)
                                          "==> apt-get upgrade -y")
                    #:name "And names each command before it runs")
                  (assert-true written?
                    #:name "The report is written where the stamp is")
                  (assert-equal #:expect 'user
                    #:got (assq-ref document 'half)
                    #:name "It says which half ran")
                  (assert-equal #:expect 'unchanged
                    #:got (assq-ref (car (assq-ref document 'commands))
                                    'outcome)
                    #:name "A manager that changed nothing says so")
                  (assert-equal #:expect 'failed
                    #:got (assq-ref (cadr (assq-ref document 'commands))
                                    'outcome)
                    #:name "A manager that failed is named as failed")
                  (assert-equal #:expect "guix pull --channels=channels.scm"
                    #:got (assq-ref (cadr (assq-ref document 'commands))
                                    'command)
                    #:name "With the command it ran")
                  (assert-equal #:expect 1
                    #:got (assq-ref (cadr (assq-ref document 'commands))
                                    'status)
                    #:name "And the status it exited with")
                  (assert-true (contains? text "unchanged")
                    #:name "The printed report says what changed nothing")
                  (assert-true (contains? text "failed")
                    #:name "And names the manager that failed")
                  (assert-true (not blocked?)
                    #:name "A machine with no state directory is told")
                  (assert-true (contains? (get-output-string blocked)
                                          "no report was written")
                    #:name "Saying the report was not written")))))))
      (when (file-exists? state) (system* "rm" "-rf" state))
      cases)))

(define upgrade-suite
  (suite "The Machine Upgrades Itself"
    #:concurrent? #f
    (test "The Root Half Upgrades The System And Installs The Collection"
      (system-cases))
    (test "With Nothing Built, There Is No Collection Step"
      (system-without-collection-cases))
    (test "The Account's Half Moves The Pins And The Profiles" (user-cases))
    (test "A Debian Machine Installs Its Own Archives" (debian-cases))
    (test "A Machine That Turned A Manager Off Is Obeyed" (settings-cases))
    (test "The Schedule Names One Program On Both Init Systems" (schedule-cases))
    (test "The Stamp Is What Makes It Once A Day" (due-cases))
    (test "The Day It Ran Is Read Back From The File" (stamp-cases))
    (test "A Live Medium Does Not Upgrade Itself" (live-cases))
    (test "The Report Tells What Ran, What Failed And What Did Not Change"
      (report-cases))
    (test "The Report Is Written Where The Stamp Is" (report-file-cases))))

(define (spec)
  ;; Sequential: a case sets @env{XDG_STATE_HOME} for the process, which is not
  ;; fiber-local, so a case beside it would read the other's state directory.
  (veritas-run #:concurrent? #f upgrade-suite))
