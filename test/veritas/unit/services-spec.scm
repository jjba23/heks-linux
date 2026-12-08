;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux services).
;;
;; The module answers the questions a module asks the init system, and the tests
;; ask them under both: how a service is enabled and disabled at boot, what
;; starts a program that has to live with a user's session, and how the machine
;; is asked to suspend.  The last answer having one value is the point - a power
;; menu that changes with the init system is a menu that has to be ported, and
;; this one does not.

;;; Code:

(define-module (veritas unit services-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux hittir)
  #:use-module (heks-linux services)
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

;; A directory every detection case gets of its own.  The probe reads a
;; filesystem *root* rather than the live one, so the answer is produced here
;; instead of read from whatever machine the suite happens to run on.
(define scratch-counter 0)

(define (make-directory path)
  "Create @var{path} and its parents when they are not there already."
  (unless (file-exists? path)
    (make-directory (dirname path))
    (catch 'system-error (lambda () (mkdir path #o700)) (lambda (key . args) #f))))

(define (scratch-root)
  "Return a fresh empty directory to play a machine's @file{/run} in."
  (set! scratch-counter (+ scratch-counter 1))
  (let ((base (format #f "/tmp/heks-services-spec-~a-~a"
                      (getpid)
                      scratch-counter)))
    (make-directory base)
    base))

(define (touch path)
  "Create an empty @var{path}."
  (call-with-output-file path (lambda (port) (display "" port))))

(define (enable-cases)
  (suite "Enabling A Service"
    (test "Void Links The Service Into The Supervisor's Directory"
      (assert-equal #:expect
        '("ln" "-sfn" "/etc/sv/guix-daemon" "/etc/runit/runsvdir/default/")
        #:got (parameterize ((init-system 'runit))
                (service-enable-command "guix-daemon"))
        #:name "A runit service is a symlink, and the name is one argument")
      (assert-equal #:expect
        '("ln" "-sfn" "/etc/sv/guix-daemon" "/etc/runit/runsvdir/default/")
        #:got (parameterize ((init-system 'runit))
                (service-enable-command "guix-daemon"))
        #:name
        (string-append "Not /var/service: that is a chain of symlinks into /run, and a "
                       "chroot being built has an empty /run, so the link would fail with "
                       "'File exists'")))
    (test "Systemd Enables The Same Name With Its Own Tool"
      (assert-equal #:expect
        '("systemctl" "enable" "guix-daemon.service")
        #:got (parameterize ((init-system 'systemd))
                (service-enable-command "guix-daemon"))
        #:name "The unit suffix is added once, by the seam, not by every caller"))
    (test "An Unknown Init System Is Refused"
      (assert-error (lambda ()
                      (parameterize ((init-system 'openrc))
                        (service-enable-command "guix-daemon")))
        #:name "A machine with a manager this tree cannot answer is not guessed at"))
    (test "A Service Name Cannot Become A Path Or An Option"
      (assert-equal #:expect #f
        #:got (service-name? "../../etc/shadow")
        #:name "A name may not climb out of /etc/sv")
      (assert-equal #:expect #f
        #:got (service-name? "-rf")
        #:name "A name may not look like an option")
      (assert-equal #:expect #f
        #:got (service-name? "two words")
        #:name "A name has no whitespace")
      (assert-error (lambda () (service-enable-command "a/b"))
        #:name "And the command refuses one before it reaches a vector"))))

(define (user-service-cases)
  (suite "What Starts A Per-User Program"
    (test "Runit Leaves It To The Session"
      (assert-equal #:expect 'session
        #:got (user-service-manager)
        #:name "There is no per-user supervisor, so the session starts it"))
    (test "Systemd Has A User Manager"
      (assert-equal #:expect 'user-manager
        #:got (parameterize ((init-system 'systemd))
                (user-service-manager))
        #:name "A user unit is enabled once and started at every login"))
    (test "An Unknown Init System Is Refused"
      (assert-error (lambda ()
                      (parameterize ((init-system 'openrc))
                        (user-service-manager)))
        #:name "A manager this tree cannot answer for is not guessed at"))))

(define (power-cases)
  (suite "Asking The Session Manager To Power Off"
    (test "The Machine Is Asked Through logind Under Either Init"
      (assert-equal #:expect '("loginctl" "suspend")
        #:got (power-command 'suspend)
        #:name "Void's elogind answers loginctl")
      (assert-equal #:expect '("loginctl" "poweroff")
        #:got (parameterize ((init-system 'systemd))
                (power-command 'poweroff))
        #:name "And so does systemd's logind, without a different code path"))
    (test "Every Action Has An Answer"
      (assert-equal #:expect '("loginctl" "hibernate")
        #:got (power-command 'hibernate)
        #:name "Hibernate is a logind verb")
      (assert-equal #:expect '("loginctl" "reboot")
        #:got (power-command 'reboot)
        #:name "So is reboot"))
    (test "An Action That Is Not A Session Verb Is Refused"
      (assert-error (lambda () (power-command 'sleep))
        #:name "A misspelled action stops here rather than at a prompt"))))

(define (mentions? text fragment)
  "Return @code{#t} when @var{text} holds @var{fragment}.

@code{string-contains} answers with the position, which is not a boolean: an
assertion that reads it as one is an assertion that fails on every hit."
  (and (string-contains text fragment) #t))

(define (power-script-cases)
  "Return the cases for @file{heks-power}, the program every menu runs.

The menu row that rebooted nothing is what this program exists for: `loginctl'
is the first answer and it is elogind's on Void, but elogind hands the verb to
the distribution's `reboot', and a session that cannot ask elogind has nothing
left - the plain binary needs root and the row fails without a word.  So the
order is the machine's, and a verb that did not happen says which answers
refused rather than exiting quietly."
  (let ((script (power-script)))
    (list
     (assert-equal #:expect '()
       #:got (remove (lambda (verb) (string-contains script verb))
                     '("poweroff" "reboot" "suspend" "hibernate" "logout"))
       #:name "Every way out of a session is a verb")
     (assert-true (let ((session (string-contains script "loginctl \"$verb\""))
                        (init (string-contains script "systemctl \"$verb\""))
                        (elevation (string-contains script "sudo -n \"$verb\"")))
                    (and session init elevation
                      (< session init) (< init elevation)))
       #:name "The session manager is asked before the init system, and root last")
     (assert-true (mentions? script "doas -n \"$verb\"")
       #:name "A machine that elevates with doas is not left without a way out")
     (assert-true (mentions? script "niri msg action quit")
       #:name "A session without logind still leaves through niri")
     (assert-true (mentions? script "labwc --exit")
       #:name "And the floating session leaves through labwc")
     (assert-true (mentions? script "exit 1")
       #:name "A verb that did not happen fails, rather than saying nothing"))))

(define (session-menu-cases)
  "Return the cases for the session menu the bar and the keys open.

hittir's built-in menu is compiled into the launcher: its Restart row runs a
chain this tree cannot see or change.  The menu this tree renders is a file
hittir's @code{--menu} mode reads, so every row names a command that exists
here - and the verbs that leave the machine run @code{heks-power}, which is the
one place the per-init-system answer lives."
  (let ((menu (hittir-session-menu-script)))
    (list
     (assert-equal #:expect '()
       #:got (remove (lambda (row) (string-contains menu row))
                     '("Lock Screen" "Log Out" "Suspend" "Hibernate"
                       "Restart" "Shut Down"))
       #:name "Every row a session menu needs is there")
     (assert-equal #:expect '()
       #:got (remove (lambda (verb) (string-contains menu verb))
                     '("heks-power logout" "heks-power suspend"
                       "heks-power hibernate" "heks-power reboot"
                       "heks-power poweroff"))
       #:name "And each of them runs heks-power rather than a chain of its own")
     (assert-true (mentions? menu "hittir --lock")
       #:name "The lock row is the launcher's own verb"))))

(define (the-power-script)
  (suite "The Program Every Menu Runs"
    (test "It Asks The Session Manager First, Then The Init System, Then Root"
      (power-script-cases))
    (test "A Verb The Session Manager Accepts Is The Only One Asked"
      ;; A string assertion cannot tell this from a script that asks all four
      ;; and takes the first that works: the break is a reboot on a machine
      ;; whose `systemctl' half-succeeds after `loginctl' refused.
      (let* ((machine (test-machine "power-reboot"))
             (script (render-script! machine "heks-power" (power-script)))
             (run (machine-run machine script '("reboot")
                               #:stubs '(("loginctl" "exit 0")
                                         ("systemctl" "exit 0")
                                         ("sudo" "exit 2")
                                         ("doas" "exit 2")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The verb is performed")
        (assert-equal #:expect '(("loginctl" "reboot"))
          #:got (machine-calls machine)
          #:name "And nothing else is asked, because the first answer worked")))

    (test "A Refused Verb Falls Through In Order, And Elevates Last"
      (let* ((machine (test-machine "power-fallthrough"))
             (script (render-script! machine "heks-power" (power-script)))
             (run (machine-run machine script '("suspend")
                               #:stubs '(("loginctl" "exit 1")
                                         ("systemctl" "exit 1")
                                         ("sudo" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The machine is suspended by the last answer")
        (assert-equal #:expect '(("loginctl" "suspend")
                                 ("systemctl" "suspend")
                                 ("sudo" "-n" "suspend"))
          #:got (machine-calls machine)
          #:name "Session manager, init system, then elevation without a prompt")))

    (test "A Verb Nothing Accepted Fails And Says So"
      (let* ((machine (test-machine "power-refused"))
             (script (render-script! machine "heks-power" (power-script)))
             (run (machine-run machine script '("poweroff")
                               #:stubs '(("loginctl" "exit 1")
                                         ("systemctl" "exit 1")
                                         ("sudo" "exit 1")
                                         ("doas" "exit 1")))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "A row that nothing answered is a failure, not a quiet exit")
        (assert-true (mentions? (cdr run) "did not happen")
          #:name "And the person who clicked it is told")))

    (test "A Verb Nobody Taught It Does Nothing At All"
      (let* ((machine (test-machine "power-unknown"))
             (script (render-script! machine "heks-power" (power-script)))
             (run (machine-run machine script '("sleep")
                               #:stubs '(("loginctl" "exit 0")
                                         ("systemctl" "exit 0")))))
        (assert-equal #:expect 2
          #:got (car run)
          #:name "An unknown verb is a usage error")
        (assert-equal #:expect '()
          #:got (machine-calls machine)
          #:name "And nothing is asked of the machine")))

    (test "Logging Out Ends The Session It Was Started In"
      (let* ((machine (test-machine "power-logout"))
             (script (render-script! machine "heks-power" (power-script)))
             (run (machine-run machine script '("logout")
                               #:env '("XDG_SESSION_ID=7")
                               #:stubs '(("loginctl" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The session manager ends the session")
        (assert-equal #:expect '(("loginctl" "terminate-session" "7"))
          #:got (machine-calls machine)
          #:name "It is the session the script was started in, by id")))))

(define (session-menu-rows machine)
  "Return the rows the session menu prints on @var{machine}, as word lists.

hittir reads one row per line - a label, a tab, the command - and runs the
command when the row is chosen, so this is the answer a person clicking gets."
  (let ((script (render-script! machine "heks-session-menu"
                                (hittir-session-menu-script))))
    (map (lambda (line)
           (map string-trim-both (string-split line #\tab)))
         (remove string-null?
                 (string-split (cdr (machine-run machine script '()))
                               #\newline)))))

(define (session-menu)
  (suite "The Session Menu This Tree Renders"
    (test "Every Row Is A Verb That Exists Here"
      (session-menu-cases))
    (test "Every Row Runs The Program It Names"
      ;; The break: a row whose command is a chain of its own, or a label
      ;; printed where the command belongs.  hittir runs what the second column
      ;; says, so the second column is what is run here - one row at a time,
      ;; with stubs that record the argument they were handed.
      (let* ((machine (test-machine "session-menu"))
             (rows (session-menu-rows machine))
             (index 0))
        (assert-equal #:expect
          '("Lock Screen" "Log Out" "Suspend" "Hibernate" "Restart"
            "Shut Down")
          #:got (map car rows)
          #:name "The rows a session menu needs, in the order a person reads them")
        (for-each (lambda (row)
                    (set! index (1+ index))
                    (let* ((label (car row))
                           (command (string-split (cadr row) #\space))
                           (script (render-script!
                                    machine (format #f "row-~a" index)
                                    (cadr row))))
                      (machine-run machine script '()
                                   #:stubs '(("heks-power" "exit 0")
                                             ("hittir" "exit 0")))
                      (assert-equal #:expect (list command)
                        #:got (machine-calls machine)
                        #:name (format #f "~a runs exactly ~a"
                                       label (string-join command " ")))))
                  rows)))))

(define (written-scripts)
  (suite "The Two Programs Land Where A Session Looks"
    (test "The Installers Write Into The Directory They Are Given"
      (written-script-cases))))

(define (written-script-cases)
  "Return the cases for the two programs landing where a session looks for them.

A rendered script is only a script once it is a file, and the image render
writes into the payload home rather than the build machine's: an installer that
ignores the directory it is handed ships a medium with a menu whose rows, and a
power command that, are not there.  That is what happened - `heks-session-menu`
went to the build account's home and `heks-power` was never written at all."
  (let* ((dir (format #f "/tmp/heks-power-spec-~a" (getpid)))
         (bin (string-append dir "/.local/bin")))
    (dynamic-wind
      (lambda ()
        (when (file-exists? dir)
          (system* "rm" "-rf" dir)))
      (lambda ()
        (parameterize ((power-script-dir bin)
                       (hittir-session-menu-dir bin))
          (install-power-config)
          (install-session-menu)
          (let ((power (string-append bin "/heks-power"))
                (menu (string-append bin "/heks-session-menu")))
            (list
             (assert-true (file-exists? power)
               #:name "heks-power is written where a session will run it")
             (assert-true (file-exists? menu)
               #:name "And so is the session menu")
             (assert-equal #:expect '()
               #:got (remove (lambda (program)
                               (string-prefix?
                                "#!/bin/sh"
                                (call-with-input-file program
                                                      (lambda (port) (read-line port)))))
                             (list power menu))
               #:name "Both begin with the shell that runs them")))))
      (lambda ()
        (when (file-exists? dir)
          (system* "rm" "-rf" dir))))))

(define (disable-cases)
  (suite "Disabling A Service"
    (test "Void Removes The Link That Starts It"
      (assert-equal #:expect
        '("rm" "-f" "/etc/runit/runsvdir/default/agetty-tty1")
        #:got (parameterize ((init-system 'runit))
                (service-disable-command "agetty-tty1"))
        #:name "-f, because a service that was never enabled is not a failure"))
    (test "Systemd Disables The Same Name With Its Own Tool"
      (assert-equal #:expect
        '("systemctl" "disable" "agetty-tty1.service")
        #:got (parameterize ((init-system 'systemd))
                (service-disable-command "agetty-tty1"))
        #:name "The unit suffix is added once, by the seam, not by every caller"))
    (test "An Unknown Init System Is Refused"
      (assert-error (lambda ()
                      (parameterize ((init-system 'openrc))
                        (service-disable-command "agetty-tty1")))
        #:name "A machine with a manager this tree cannot answer is not guessed at"))
    (test "A Name That Is Not A Service Is Refused"
      (assert-error (lambda () (service-disable-command "../shadow"))
        #:name "The same shape check guards the directory a removal is given"))))

(define (detection-cases)
  (suite "Finding Out Which Init System This Is"
    ;; The default answer used to be runit, because Void was the only machine
    ;; this tree ran on: a Debian machine inherited it and rendered a runit
    ;; symlink nothing would ever follow.  The default is now what the machine
    ;; itself says, read from the two directories the two systems own.
    (test "A Machine With Systemd Is Found By Its Runtime Directory"
      (let ((root (scratch-root)))
        (make-directory (format #f "~a/run/systemd" root))
        (touch (format #f "~a/run/systemd/system" root))
        (assert-equal #:expect 'systemd
          #:got (detected-init-system root)
          #:name "The directory systemctl creates at boot"))
      (let ((root (scratch-root)))
        ;; A machine with both directories is a machine that ran both at some
        ;; point; systemd wins because its directory only exists while it is
        ;; running as PID 1.
        (make-directory (format #f "~a/run/systemd" root))
        (touch (format #f "~a/run/systemd/system" root))
        (make-directory (format #f "~a/run/runit" root))
        (touch (format #f "~a/run/runit/runsvdir" root))
        (assert-equal #:expect 'systemd
          #:got (detected-init-system root)
          #:name "And it wins over a runit left behind by an earlier boot")))
    (test "A Machine With Runit Is Found By Its Supervisor Directory"
      (let ((root (scratch-root)))
        (make-directory (format #f "~a/run/runit" root))
        (touch (format #f "~a/run/runit/runsvdir" root))
        (assert-equal #:expect 'runit
          #:got (detected-init-system root)
          #:name "runsvdir is where the supervisor keeps its runlevel")))
    (test "A Machine With Neither Reads As Void"
      ;; A chroot being built from a Void medium has an empty /run, and so does
      ;; a container: the target's answer is the one that renders a service the
      ;; installed machine can follow.
      (assert-equal #:expect 'runit
        #:got (detected-init-system (scratch-root))
        #:name "Nothing to read is not a reason to fail a render"))
    (test "The Default This Machine Loaded Is One It Can Answer"
      (assert-true (if (memv (init-system) '(runit systemd)) #t #f)
        #:name "A loaded parameter is either of the two answers"))))

(define (spec)
  ;; The suite describes the target machine, which runs runit.  `init-system` is
  ;; read from the machine the code is loaded on, so a suite run on a systemd
  ;; host would otherwise test the other rendering: pinning it here is what makes
  ;; these cases a fact about this tree rather than about the host.
  (parameterize ((init-system 'runit))
    (veritas-run (enable-cases) (disable-cases) (user-service-cases)
      (power-cases) (the-power-script) (session-menu) (written-scripts)
      (detection-cases))))
