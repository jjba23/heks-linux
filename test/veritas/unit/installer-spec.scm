;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux installer).
;;
;; The installer is two things at once: a plan - the partitions, the
;; filesystems, the files fstab and the kernel command line get - and thirteen
;; phases that carry it out.  The plan is checked as data here, and the phases
;; are *run*: `test/installer/fake-disk.sh' puts the modelled commands on a PATH
;; of their own, and the program is the real one.  What a case asks is what an
;; install did - the order of the mounts, the files it left, the screen it
;; stopped on - and not what a string in a script says.
;;
;; IMPORTANT contributor note:
;;
;; `assert-true' and friends are *pure constructors*: they return a closure the
;; veritas runner later applies to a context.  When such a call sits in a
;; non-final position of a body (inside a `let', say), Guile's optimizer deletes
;; the call and the assertion silently never runs.  Always pass assertions as
;; direct arguments to `test', as this file does.

;;; Code:

(define-module (veritas unit installer-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux installer)
  #:use-module (heks-linux image)
  #:use-module (heks-linux dialog)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (module-import-names name)
  "Return every module @var{name}'s source imports, as lists of words.

@var{name} is a module name, @code{(heks-linux installer)}: the file is read
where Guile would look for it.  A module this tree has no file for answers
@code{'()}, which is what stops the walk below at a module a medium gets from
its packages."
  (let ((path (format #f "src/~a.scm" (string-join name "/"))))
    (if (file-exists? path)
      (let ((pattern (make-regexp "#:use-module[ \t]+\\(([^)]*)\\)")))
        (let loop ((source (call-with-input-file path get-string-all))
                   (at 0)
                   (found '()))
          (let ((match (regexp-exec pattern source at)))
            (if match
              (loop source (match:end match)
                    (cons (string-tokenize (match:substring match 1)) found))
              (reverse found)))))
      '())))

(define (installer-foreign-imports)
  "Return every import the installer reaches that Guile does not carry itself.

The walk follows this tree's own modules: the loader of a medium has the payload
and @command{guile}, and nothing a package would have had to put there - so a
module of this tree is loaded if it is written in Guile's own libraries, and
anything else is what the medium may not have."
  (let* ((guile? (lambda (name) (member (car name) '("ice-9" "srfi"))))
         (tree? (lambda (name) (string=? (car name) "heks-linux"))))
    (let loop ((queue '(("heks-linux" "installer")))
               (seen '())
               (foreign '()))
      (if (null? queue)
        (reverse foreign)
        (let* ((name (car queue))
               (imports (module-import-names name)))
          (if (member name seen)
            (loop (cdr queue) seen foreign)
            (loop (append (cdr queue) (filter tree? imports))
                  (cons name seen)
                  (delete-duplicates
                   (append (filter (lambda (import)
                                     (not (or (tree? import) (guile? import))))
                                   imports)
                           foreign)))))))))

(define (partition-of mode kind)
  "Return @var{mode}'s partition whose @code{kind} is @var{kind}, or @code{#f}."
  (find (lambda (partition)
          (eq? (assq-ref partition 'kind) kind))
        (installer-partitions mode)))

(define (field partition key)
  "Return @var{key}'s value in @var{partition}."
  (assq-ref partition key))

(define (line-with text needle)
  "Return the first line of @var{text} that contains @var{needle}, or #f."
  (find (lambda (line) (contains? line needle))
        (string-split text #\newline)))

(define (command-words command)
  "Return an argument vector as one line a person reads."
  (string-join command " "))

(define (plan-text commands)
  "Return a plan as the lines its commands spell."
  (string-join (map command-words commands) "\n"))

;; ===========================================
;; The fake disk
;; ===========================================

(define (find-bash)
  "Return the bash this environment can run.

The suite runs in a Guix container, where @file{/usr/bin/env} is not there: a
script whose shebang names it cannot start, so bash is spelled out from
@env{PATH} like the capture spec does."
  (let loop ((dirs (string-split (or (getenv "PATH") "") #\:)))
    (cond [(null? dirs) "bash"]
          [(file-exists? (string-append (car dirs) "/bash"))
           (string-append (car dirs) "/bash")]
          [else (loop (cdr dirs))])))

(define* (scratch-of mode #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                     (offline? #f) (autologin? #f) (case-name ""))
  "Return the directory a fake install of @var{mode} writes everything in."
  (format #f "/tmp/heks-installer-~a-~a~a~a~a~a~a~a" (getpid) mode
          (if (string=? layout "luks-btrfs") "" (string-append "-" layout))
          (if (string=? admin "yes") "" (string-append "-" admin))
          (if (string=? swap "4") "" (string-append "-swap" swap))
          (if offline? "-offline" "")
          (if autologin? "-autologin" "")
          (if (string=? case-name "") "" (string-append "-" case-name))))

(define (installer-change-answers-file)
  "Return the wizard's answers, with the plan screen going back to one answer.

The keyboard is the answer changed: it is asked again from the plan screen and
then the plan is confirmed, which is what a person changing one line of the plan
should have to do - not answer fifteen questions again."
  (string-join
   (list "en_US" ; the language, from the input
         "" ; accessibility: the defaults
         "" ; the welcome: read it
         "install" ; the main menu
         "uefi" ; the firmware
         "luks-btrfs" ; the layout
         "vda" ; the disk
         "ERASE" ; the confirmation
         "" ; no NetworkManager: read the notice
         "secret1secret1" ; the passphrase
         "secret1secret1"
         "4" ; the swap file
         "Europe/Madrid" ; the clock, from two zones
         "es" ; the keyboard, from two keymaps
         "box" ; the hostname
         "joe" ; the account
         "hunter2hunter2" ; its password
         "hunter2hunter2"
         "yes" ; administration
         "rootpass123" ; root's password
         "rootpass123"
         "" ; the login without a password: the careful answer
         "" ; the extras: the defaults
         "keyboard" ; the plan: one answer, not the wizard again
         "fr" ; the keyboard asked a second time
         "install" ; the plan again, confirmed
         "n") ; the last screen: stay on
   "\n"))

;; Every fake install this file needs: its name, its firmware, and its answers.
(define install-cases
  (list (list "uefi" 'uefi)
        (list "mbr" 'mbr)
        (list "uefi-btrfs" 'uefi #:layout "btrfs")
        (list "uefi-existing" 'uefi #:layout "existing")
        (list "mbr-existing" 'mbr #:layout "existing")
        (list "mbr-admin-no" 'mbr #:admin "no")
        (list "uefi-swap0" 'uefi #:swap "0")
        (list "uefi-offline" 'uefi #:offline? #t)
        (list "uefi-autologin" 'uefi #:case-name "autologin" #:autologin? #t)
        (list "broken-payload" 'uefi #:case-name "broken-payload"
              #:payload-broken? #t)
        (list "busy-disk" 'uefi #:case-name "busy-disk" #:mounted "/mnt/backup")
        (list "small-disk" 'uefi #:case-name "small-disk"
              #:disk-size 4294967296)
        (list "no-kernel" 'uefi #:case-name "no-kernel" #:no-kernel? #t)
        (list "no-password" 'uefi #:case-name "no-password"
              #:no-password? #t)
        (list "no-wheel" 'uefi #:case-name "no-wheel" #:no-wheel? #t)
        (list "uefi-blink" 'uefi #:case-name "blink" #:xbps-fail 1)
        (list "uefi-mirror-down" 'uefi #:case-name "mirror-down"
              #:xbps-fail 9)
        (list "uefi-guest" 'uefi #:case-name "guest" #:guest? #t)
        (list "uefi-guest-offline" 'uefi #:case-name "guest-offline"
              #:guest? #t #:offline? #t)
        (list "uefi-wizard" 'uefi #:case-name "wizard" #:wizard? #t
              #:offline? #t)
        (list "uefi-wizard-existing" 'uefi #:case-name "wizard-existing"
              #:wizard? #t #:layout "existing" #:offline? #t)
        (list "uefi-wizard-change" 'uefi #:case-name "wizard-change"
              #:wizard? #t #:offline? #t
              #:answers-file (installer-change-answers-file))
        (list "uefi-wizard-box" 'uefi #:case-name "wizard-box" #:wizard? #t
              #:offline? #t #:box-dialog? #t)))

(define* (installer-answers mode
                            #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                            (dir #f) (guest? #f) (autologin? #f))
  "Return the answers the program would have been given on its screens."
  (let ((existing? (string=? layout "existing")))
    (list (cons 'mode mode)
          (cons 'layout (string->symbol layout))
          (cons 'disk "/dev/vda")
          (cons 'root-part (if existing? "/dev/vda3" #f))
          (cons 'boot-part (if existing? "/dev/vda2" #f))
          (cons 'esp-part (if existing? "/dev/vda1" #f))
          ;; The passphrase is a string in the wizard's own state: the disk
          ;; phase hands it to cryptsetup on standard input.
          (cons 'passphrase "hunter2hunter2")
          (cons 'swap (string->number swap))
          (cons 'hostname "box")
          (cons 'timezone "Europe/Madrid")
          (cons 'language "en_US")
          (cons 'keymap "es")
          (cons 'user "joe")
          (cons 'home "/home/joe")
          (cons 'userpass "hunter2hunter2")
          (cons 'rootpass "hunter2hunter2")
          (cons 'admin (string=? admin "yes"))
          (cons 'autologin autologin?)
          (cons 'extras '("checkouts"))
          (cons 'guest guest?)
          (cons 'pbkdf-memory 1048576)
          (cons 'nm-profile-dirs (list (format #f "~a/nm-etc" dir)
                                       (format #f "~a/nm-run" dir))))))

(define (make-directory-tree! dir)
  "Make @var{dir} and every directory above it that is not there yet."
  (unless (or (string-null? dir) (file-exists? dir))
    (make-directory-tree! (dirname dir))
    (catch 'system-error
           (lambda () (mkdir dir))
           (lambda (key . args)
             (unless (file-exists? dir) (apply throw key args))))))

(define (write-line-file path contents)
  "Write @var{contents} to @var{path}, making the directory above it."
  (make-directory-tree! (dirname path))
  (call-with-output-file path (lambda (port) (display contents port))))

(define (installer-answers-file dir)
  "Return the answers a person would type at the wizard's plain screens."
  (string-join
   (list "en_US" ; the language, from the input
         "" ; accessibility: the defaults
         "" ; the welcome: read it
         "install" ; the main menu
         "uefi" ; the firmware
         "luks-btrfs" ; the layout
         "vda" ; the disk
         "ERASE" ; the confirmation
         "" ; no NetworkManager: read the notice
         "secret1secret1" ; the passphrase
         "secret1secret1"
         "4" ; the swap file
         "Europe/Madrid" ; the clock, from two zones
         "es" ; the keyboard, from two keymaps
         "box" ; the hostname
         "joe" ; the account
         "hunter2hunter2" ; its password
         "hunter2hunter2"
         "yes" ; administration
         "rootpass123" ; root's password
         "rootpass123"
         "" ; the login without a password: the careful answer
         "" ; the extras: the defaults
         "install" ; the plan
         "n") ; the last screen: stay on
   "\n"))

(define (installer-existing-answers-file)
  "Return the answers a person would type at the existing-partitions wizard."
  (string-join
   (list "en_US" ; the language, from the input
         "" ; accessibility: the defaults
         "" ; the welcome: read it
         "install" ; the main menu
         "uefi" ; the firmware
         "existing" ; the layout
         "/dev/vda3" ; /, from the partitions the machine has
         "/dev/vda2" ; /boot
         "/dev/vda1" ; the ESP
         "" ; no NetworkManager: read the notice
         "4" ; the swap file
         "Europe/Madrid" ; the clock, from two zones
         "es" ; the keyboard, from two keymaps
         "box" ; the hostname
         "joe" ; the account
         "hunter2hunter2" ; its password
         "hunter2hunter2"
         "yes" ; administration
         "rootpass123" ; root's password
         "rootpass123"
         "" ; the login without a password: the careful answer
         "" ; the extras: the defaults
         "install" ; the plan
         "n") ; the last screen: stay on
   "\n"))

(define (mock-dialog dir)
  "Return a @command{dialog} that answers from @var{dir}'s answers and writes down its argv.

The installer draws a box when the program is on @env{PATH} and asks on the
console when it is not, so the fake machine is what decides which wizard a case
runs.  This program is the box one: every call writes its argument vector to
@file{dialog-calls} - one call per line, its words separated by a record
separator, because a prompt has newlines in it - and the answer is the next line
of the answers file, a yes/no by its exit status the way @command{dialog} answers
one, and the rest on the standard output.

@example
(mock-dialog \"/tmp/heks-installer\")
@end example"
  (format #f "#!~a
dir=~a
for word in \"$@\"; do
    printf '%s' \"$word\" | tr '\\n' '\\001' >> \"$dir/dialog-calls\"
    printf '\\036' >> \"$dir/dialog-calls\"
done
printf '\\n' >> \"$dir/dialog-calls\"
widget=
for word in \"$@\"; do
    case \"$word\" in
        --msgbox|--infobox|--yesno|--menu|--inputbox|--passwordbox|--checklist|--tailboxbg)
            widget=$word ;;
    esac
done
case \"$widget\" in
    --tailboxbg) exit 0 ;;
    --msgbox|--infobox|--yesno|--menu|--inputbox|--passwordbox|--checklist) ;;
    *)
        printf 'mock-dialog: no widget among the arguments\\n' >&2
        exit 255 ;;
esac
n=$(cat \"$dir/dialog-count\" 2>/dev/null || echo 0)
n=$((n + 1))
printf '%s\\n' \"$n\" > \"$dir/dialog-count\"
if [ \"$n\" -gt \"$(wc -l < \"$dir/answers\")\" ]; then
    printf 'mock-dialog: no answer %s for a %s in %s/answers\\n' \"$n\" \"$widget\" \"$dir\" >&2
    exit 255
fi
line=$(sed -n \"${n}p\" \"$dir/answers\")
case \"$widget\" in
    --yesno)
        case \"$line\" in
            y|Y|yes) exit 0 ;;
            *) exit 1 ;;
        esac ;;
    --msgbox|--infobox) exit 0 ;;
    *) printf '%s\\n' \"$line\"; exit 0 ;;
esac
"
          (find-bash) dir))

(define* (prepare-install mode
                          #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                          (offline? #f) (autologin? #f) (case-name "")
                          (payload-broken? #f) (no-kernel? #f)
                          (no-password? #f) (no-wheel? #f)
                          (mounted #f) (disk-size #f) (guest? #f) (wizard? #f)
                          (box-dialog? #f) (answers-file #f) (xbps-fail 0))
  "Write @var{mode}'s fake install into its own directory, and return the command
that runs it, as a list of words.

@var{guest?} gives the machine a firmware that names a hypervisor, so the guest
phase has something to install into.  @var{wizard?} runs @code{main} instead of
@code{installer-work}: the answers travel on the standard input, and the three
lists a picked answer comes from are scratch directories.  @var{box-dialog?} puts
a mock @command{dialog} on the wizard's @env{PATH}, so the same answers are asked
on boxes instead of on the console.  @var{xbps-fail} is how many of the next
transactions inside the target the mirror refuses."
  (let* ((dir (scratch-of mode #:admin admin #:layout layout #:swap swap
                          #:offline? offline? #:autologin? autologin?
                          #:case-name case-name))
         (driver (format #f "~a/driver.scm" dir))
         (facts (format #f "~a/facts.scm" dir))
         (payload (format #f "~a/payload/heks-linux-test-rootfs.x86_64.tar.xz" dir))
         (target (format #f "~a/target" dir))
         (log (format #f "~a/heks-install.log" dir))
         (dmi (format #f "~a/dmi" dir))
         (zoneinfo (format #f "~a/zoneinfo" dir))
         (keymaps (format #f "~a/keymaps" dir))
         (answers (format #f "~a/answers" dir)))
    (system* "rm" "-rf" dir)
    (false-if-exception (mkdir dir))
    (call-with-output-file facts
                           (lambda (port)
                             (write (acons 'payload payload
                                           (image-installer-facts))
                                    port)))
    (when guest?
      (for-each (lambda (field)
                  (write-line-file (format #f "~a/~a" dmi field)
                                   "QEMU Standard PC"))
                '("sys_vendor" "product_name" "board_vendor" "bios_vendor")))
    (when wizard?
      (write-line-file
       (format #f "~a/zone.tab" zoneinfo)
       "ES\t+4025-00342\tEurope/Madrid\tMadrid\nFR\t+4852+00220\tEurope/Paris\tParis\n")
      (write-line-file (format #f "~a/Europe/Madrid" zoneinfo) "")
      (write-line-file (format #f "~a/Europe/Paris" zoneinfo) "")
      (write-line-file (format #f "~a/es.map.gz" keymaps) "")
      (write-line-file (format #f "~a/fr.map.gz" keymaps) "")
      (write-line-file answers
                       (or answers-file
                         (if (string=? layout "existing")
                           (installer-existing-answers-file)
                           (installer-answers-file dir)))))
    (when (and box-dialog? wizard?)
      (let ((path (format #f "~a/bin/dialog" dir)))
        (write-line-file path (mock-dialog dir))
        (chmod path #o755)))
    (call-with-output-file driver
                           (lambda (port)
                             (format port "(use-modules (heks-linux installer)
             (heks-linux command))
(define* (capture argv #:key input)
  (command-capture (cons (getenv \"HEKS_DISPATCH\") argv) #:input input))
(define* (dispatch argv #:key input)
  (command-run (cons (getenv \"HEKS_DISPATCH\") argv) #:input input))
(installer-command dispatch)
(installer-capture capture)
(installer-facts (call-with-input-file ~s read))
~a
"
                                     facts
                                     (if wizard?
                                       (format #f "(parameterize ((installer-target ~s)
               (installer-log ~s)
               (installer-lock ~s) (installer-dmi-dir ~s)
               (installer-zoneinfo-dir ~s) (installer-keymap-dir ~s))
  (main (command-line) (installer-facts)))
"
                                               target log
                                               (format #f "~a/heks-install.lock" dir)
                                               dmi zoneinfo keymaps)
                                       (format #f "(installer-state '~s)
(parameterize ((installer-target ~s) (installer-log ~s) (installer-lock ~s)
               (installer-dmi-dir ~s))
  (installer-work))
"
                                               (installer-answers mode
                                                                  #:admin admin
                                                                  #:layout layout
                                                                  #:swap swap
                                                                  #:dir dir
                                                                  #:guest? guest?
                                                                  #:autologin?
                                                                  autologin?)
                                               target log
                                               (format #f "~a/heks-install.lock" dir)
                                               dmi)))))
    (cons dir
          (list "env"
                (format #f "FAKE_LAYOUT=~a" layout)
                (format #f "FAKE_ADMIN=~a" admin)
                (format #f "FAKE_SWAP=~a" swap)
                (format #f "FAKE_OFFLINE=~a" (if offline? "1" "0"))
                (format #f "FAKE_PAYLOAD_BROKEN=~a" (if payload-broken? "1" "0"))
                (format #f "FAKE_NO_KERNEL=~a" (if no-kernel? "1" "0"))
                (format #f "FAKE_NO_PASSWORD=~a" (if no-password? "1" "0"))
                (format #f "FAKE_NO_WHEEL=~a" (if no-wheel? "1" "0"))
                (format #f "FAKE_XBPS_FAIL=~a" xbps-fail)
                (format #f "FAKE_MOUNTED=~a" (or mounted ""))
                (format #f "FAKE_SIZE=~a"
                        (if disk-size (number->string disk-size) ""))
                (format #f "HEKS_SRC=~a/src" (or (getenv "PWD") "."))
                (find-bash) "test/installer/fake-disk.sh"
                driver (symbol->string mode) dir
                (if wizard? answers "")))))

(define (quoted word)
  "Return WORD as one shell word: single-quoted, with its own quotes escaped."
  (format #f "'~a'" (string-join (string-split word #\') "'\\''")))

(define (run-the-installs!)
  "Run every fake install of `install-cases' in ONE child process.

The runner runs the test files concurrently in fibers, and a fork from a fiber
blocks the scheduler the other fibers are on: an install forked per case is a
suite that occasionally waits on itself.  So the preparation is Scheme, the
running is one shell script, and what each case leaves behind is two files: the
exit status and everything the run printed."
  (let* ((prepared (map (lambda (case)
                          (apply prepare-install (cadr case) (cddr case)))
                        install-cases))
         (driver (format #f "/tmp/heks-installer-batch-~a.sh" (getpid))))
    (call-with-output-file driver
                           (lambda (port)
                             (display "#!/bin/bash
# One line per fake install: the harness with its answers, its exit status and
# everything it printed.  Written by (veritas unit installer-spec).
set -uo pipefail
"
                                      port)
                             (for-each (lambda (entry)
                                         (let ((dir (car entry))
                                               (argv (cdr entry)))
                                           (format port
                                                   "~a > ~a/output 2>&1; echo $? > ~a/status\n"
                                                   (string-join (map quoted argv) " ")
                                                   dir dir)))
                                       prepared)))
    (unless (zero? (system* (find-bash) driver))
      (format (current-error-port)
              "~%heks-installer: the batch of fake installs did not finish~%"))))

(define* (install-result mode
                         #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                         (offline? #f) (case-name ""))
  "Return @var{mode}'s install run for these answers, as @code{(STATUS . OUTPUT)}."
  (let ((dir (scratch-of mode #:admin admin #:layout layout #:swap swap
                         #:offline? offline? #:case-name case-name)))
    (cons (string->number
           (string-trim-both
            (call-with-input-file (format #f "~a/status" dir) get-string-all)))
          (call-with-input-file (format #f "~a/output" dir) get-string-all))))

(define* (exit-status mode #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                      (offline? #f) (case-name ""))
  "Return the exit status of @var{mode}'s fake install."
  (car (install-result mode #:admin admin #:layout layout #:swap swap
                       #:offline? offline? #:case-name case-name)))

(define* (output-of mode #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                    (offline? #f) (case-name ""))
  "Return everything @var{mode}'s fake install printed."
  (cdr (install-result mode #:admin admin #:layout layout #:swap swap
                       #:offline? offline? #:case-name case-name)))

(define* (run-lines mode #:key (layout "luks-btrfs") (case-name ""))
  "Return the lines of @var{mode}'s install run."
  (string-split (output-of mode #:layout layout #:case-name case-name)
                #\newline))

(define* (line-position mode needle #:key (admin "yes") (layout "luks-btrfs")
                        (swap "4") (offline? #f))
  "Return the position of the first line of @var{mode}'s run holding @var{needle}."
  (list-index (lambda (line) (contains? line needle))
              (string-split (output-of mode #:admin admin #:layout layout
                                       #:swap swap #:offline? offline?)
                            #\newline)))

(define* (exact-line-position mode line #:key (layout "luks-btrfs")
                              (case-name ""))
  "Return the position of the first line of @var{mode}'s run that is @var{line}.

A line that is the whole line and not a piece of one: @code{umount /mnt} is
also the start of @code{umount /mnt/dev}, and the two are not the same mount."
  (list-index (lambda (each) (string=? each line))
              (run-lines mode #:layout layout #:case-name case-name)))

(define* (last-exact-line-position mode line #:key (layout "luks-btrfs")
                                   (case-name ""))
  "Return the position of the last line of @var{mode}'s run that is @var{line}."
  (let loop ((lines (run-lines mode #:layout layout #:case-name case-name))
             (index 0) (found #f))
    (cond [(null? lines) found]
          [(string=? (car lines) line) (loop (cdr lines) (+ index 1) index)]
          [else (loop (cdr lines) (+ index 1) found)])))

(define* (installed-file mode path #:key (admin "yes") (layout "luks-btrfs")
                         (swap "4") (offline? #f))
  "Return what @var{path} holds inside @var{mode}'s installed system."
  (call-with-input-file
   (format #f "~a/target/~a"
           (scratch-of mode #:admin admin #:layout layout #:swap swap
                       #:offline? offline?)
           path)
   get-string-all))

(define* (installed-exists? mode path #:key (admin "yes") (layout "luks-btrfs")
                            (swap "4") (offline? #f))
  "Return @code{#t} when @var{path} exists inside @var{mode}'s installed system."
  (file-exists?
   (format #f "~a/target/~a"
           (scratch-of mode #:admin admin #:layout layout #:swap swap
                       #:offline? offline?)
           path)))

(define* (installed-link mode path #:key (admin "yes") (layout "luks-btrfs")
                         (swap "4"))
  "Return where @var{path} points inside @var{mode}'s installed system."
  (readlink (format #f "~a/target/~a"
                    (scratch-of mode #:admin admin #:layout layout #:swap swap)
                    path)))

(define* (installed-perms mode path #:key (admin "yes") (layout "luks-btrfs")
                          (swap "4"))
  "Return the unix permissions of @var{path} inside @var{mode}'s installed system."
  (stat:perms (stat (format #f "~a/target/~a"
                            (scratch-of mode #:admin admin #:layout layout
                                        #:swap swap)
                            path))))

(define* (installed-swap mode #:key (admin "yes") (layout "luks-btrfs") (swap "4"))
  "Return what the swap file inside @var{mode}'s installed system holds, or #f."
  (let ((path (format #f "~a/target/swap"
                      (scratch-of mode #:admin admin #:layout layout
                                  #:swap swap))))
    (and (file-exists? path) (call-with-input-file path get-string-all))))

(define* (step-position mode needle #:key (encrypted? #t))
  "Return where @var{needle} sits among @var{mode}'s own layout steps."
  (list-index (lambda (argv) (contains? (command-words argv) needle))
              (installer-mount-commands mode #:encrypted? encrypted?)))

(define (uefi-uuids)
  "Return the identifiers a UEFI install collects."
  '((esp . "1111-2222") (boot . "aaaa-boot") (luks . "bbbb-luks")
    (root . "cccc-root")))

(define (mbr-uuids)
  "Return the identifiers an MBR install collects."
  '((boot . "aaaa-boot") (luks . "bbbb-luks") (root . "cccc-root")))

(define* (firmware-entries-of mode #:key (layout "luks-btrfs"))
  "Return the firmware entries the fake machine keeps after MODE's install."
  (let ((path (format #f "~a/efi-entries"
                      (scratch-of mode #:layout layout))))
    (if (file-exists? path)
      (call-with-input-file path get-string-all)
      "")))

(define (refused-run case-name mode)
  "Return @code{(STATUS . OUTPUT)} of CASE-NAME's run, which must not reach the disk."
  (install-result mode #:case-name case-name))

;; ===========================================
;; The plan
;; ===========================================

(define (boot-suite)
  (suite "The boot mode: UEFI first, MBR second"
    (test "UEFI Is The Mode The Installer Offers First"
      (assert-equal #:expect '(uefi mbr)
        #:got (installer-boot-modes)
        #:name "UEFI is offered before MBR")
      (assert-equal #:expect 'uefi
        #:got (installer-boot-mode)
        #:name "UEFI is the mode the render starts from")
      (assert-true (installer-efi? 'uefi)
        #:name "UEFI is the EFI mode")
      (assert-true (not (installer-efi? 'mbr))
        #:name "MBR is not"))

    (test "A UEFI Disk Gets An EFI System Partition And A Boot Partition"
      (let ((esp (partition-of 'uefi 'efi))
            (boot (partition-of 'uefi 'boot))
            (root (partition-of 'uefi 'root)))
        (assert-equal #:expect "/boot/efi"
          #:got (field esp 'mount)
          #:name "The ESP is mounted where the kernel and GRUB expect it")
        (assert-equal #:expect "vfat"
          #:got (field esp 'filesystem)
          #:name "The ESP is FAT")
        (assert-equal #:expect "/boot"
          #:got (field boot 'mount)
          #:name "The kernel and initramfs live on their own partition")
        (assert-equal #:expect "ext4"
          #:got (field boot 'filesystem)
          #:name "The boot partition is ext4")
        (assert-equal #:expect 3
          #:got (field root 'number)
          #:name "Root is the last partition, with the rest of the disk")
        (assert-equal #:expect "rest"
          #:got (field root 'size)
          #:name "Root takes what is left")))

    (test "An MBR Disk Boots Itself From Its First Partition"
      (let ((boot (partition-of 'mbr 'boot))
            (root (partition-of 'mbr 'root)))
        (assert-equal #:expect #f
          #:got (partition-of 'mbr 'efi)
          #:name "An MBR layout has no EFI System Partition")
        (assert-equal #:expect 1
          #:got (field boot 'number)
          #:name "The boot partition is the first one")
        (assert-true (field boot 'bootable?)
          #:name "The firmware is told which partition to boot")
        (assert-equal #:expect 2
          #:got (field root 'number)
          #:name "Root follows it")))

    (test "Every Mode Encrypts The Root Filesystem And Puts BTRFS In It"
      (let ((uefi (partition-of 'uefi 'root))
            (mbr (partition-of 'mbr 'root)))
        (assert-equal #:expect 'luks
          #:got (field uefi 'encryption)
          #:name "The root partition is a LUKS container")
        (assert-equal #:expect 'btrfs
          #:got (field uefi 'filesystem)
          #:name "BTRFS is the filesystem inside it")
        (assert-equal #:expect 'btrfs
          #:got (field mbr 'filesystem)
          #:name "The MBR layout is the same encrypted BTRFS system")))

    (test "The Subvolumes Keep The Homes Out Of The Root Snapshot"
      (assert-equal #:expect '(("@" "/") ("@home" "/home")
                               ("@snapshots" "/.snapshots"))
        #:got (installer-subvolumes)
        #:name "Root, home and snapshots are the three subvolumes"))))

(define (layout-suite)
  (suite "The layouts: one disk, or the partitions a person made"
    (test "Three Guided Layouts, In One List"
      (assert-equal #:expect '(luks-btrfs btrfs existing)
        #:got (installer-layouts)
        #:name "Encrypted, unencrypted, and the partitions you made")
      (assert-equal #:expect 'luks-btrfs
        #:got (installer-layout)
        #:name "The encrypted whole-disk layout is the one a run starts on")
      (for-each (lambda (layout)
                  (assert-true (string? (installer-layout-label layout))
                    #:name (format #f "~a has a line the menu shows" layout)))
                (installer-layouts))
      (assert-true (installer-layout-encrypted? 'luks-btrfs)
        #:name "Only the first layout has a container")
      (assert-true (not (installer-layout-partitions? 'existing))
        #:name "And the existing-partitions layout writes no table"))

    (test "The Two Whole-Disk Layouts Differ In The Container And Nothing Else"
      (let ((encrypted (installer-partitions 'uefi))
            (plain (installer-partitions 'uefi #:encrypted? #f)))
        (assert-equal #:expect 'luks
          #:got (field (third encrypted) 'encryption)
          #:name "With the container the root partition is a LUKS one")
        (assert-equal #:expect 'none
          #:got (field (third plain) 'encryption)
          #:name "Without it the partition is the filesystem")
        (assert-equal #:expect (map (lambda (p) (field p 'size)) encrypted)
          #:got (map (lambda (p) (field p 'size)) plain)
          #:name "The sizes are the same plan either way")))

    (test "An Unencrypted Disk Gets No Container Commands"
      (let ((plain (plan-text (installer-mount-commands 'uefi #:encrypted? #f)))
            (encrypted (plan-text (installer-mount-commands 'uefi))))
        (assert-true (not (contains? plain "cryptsetup"))
          #:name "Nothing formats or opens a container")
        (assert-true (not (contains? plain "--key-file"))
          #:name "And no command asks for a key it has no passphrase to give")
        (assert-true (contains? plain "mkfs.btrfs -f -L heks /dev/vda3")
          #:name "The filesystem is made on the partition itself")
        (assert-true (contains? plain "mount /dev/vda3 /mnt")
          #:name "And mounted from it")
        (assert-true (contains? plain "btrfs subvolume create /mnt/@")
          #:name "The subvolumes are the same three")
        (assert-true (contains? encrypted "cryptsetup luksFormat")
          #:name "The encrypted layout still makes its container")))

    (test "A Disk That Held A Filesystem Is Formatted Over, Not Refused"
      ;; `mkfs.btrfs' exits 1 on a device that still carries a signature, and
      ;; `wipefs -a' on the disk wipes the partition table, not what is inside
      ;; the partitions.  Only the container path overwrote the partition first.
      (assert-equal #:expect '("mkfs.btrfs" "-f" "-L" "heks" "/dev/vda3")
        #:got (find (lambda (argv) (string=? (car argv) "mkfs.btrfs"))
                    (installer-mount-commands 'uefi #:encrypted? #f))
        #:name "The unencrypted layout forces it over an old signature")
      (assert-equal #:expect '("mkfs.btrfs" "-f" "-L" "heks"
                               "/dev/mapper/cryptroot")
        #:got (find (lambda (argv) (string=? (car argv) "mkfs.btrfs"))
                    (installer-mount-commands 'uefi))
        #:name "Both layouts make the filesystem the same way"))

    (test "The Partitions You Made Are Mounted, Not Written"
      (let ((existing (plan-text (installer-existing-mount-commands 'uefi))))
        (assert-true (contains? existing "mount /dev/vda3 /mnt")
          #:name "The root partition is mounted on the target")
        (assert-true (contains? existing "mount /dev/vda2 /mnt/boot")
          #:name "And the boot partition inside it")
        (assert-true (contains? existing "mount /dev/vda1 /mnt/boot/efi")
          #:name "And the ESP inside that, on UEFI")
        (for-each (lambda (forbidden)
                    (assert-true (not (contains? existing forbidden))
                      #:name (format #f "Nothing runs ~a on it" forbidden)))
                  '("wipefs" "parted" "mkfs." "cryptsetup" "subvolume"))))

    (test "The Kernel Command Line Names Only What Exists"
      (let ((plain (installer-grub-cmdline #:encrypted? #f #:root "cccc-root"))
            (existing (installer-grub-cmdline #:encrypted? #f
                                              #:root "cccc-root"
                                              #:subvol? #f)))
        (assert-true (not (contains? plain "rd.luks.uuid"))
          #:name "Without a container there is no LUKS UUID on it")
        (assert-true (contains? plain "root=UUID=cccc-root")
          #:name "The root is still named by UUID")
        (assert-true (contains? plain "rootflags=subvol=@")
          #:name "And the subvolume this wizard made")
        (assert-true (not (contains? existing "rootflags"))
          #:name "A root that was already laid out has no subvolume to name")))

    (test "The Initramfs Opens A Container Only When There Is One"
      (assert-true (contains? (installer-dracut-conf) "crypt")
        #:name "The encrypted layout carries the module that opens it")
      (assert-true (not (contains? (installer-dracut-conf #:encrypted? #f)
                                   "crypt"))
        #:name "The others do not")
      (assert-true (contains? (installer-dracut-conf #:encrypted? #f) "btrfs")
        #:name "Both carry the filesystem it mounts"))))

(define (mount-suite)
  (suite "The files the installed system boots with"
    (test "fstab Mounts The Encrypted Subvolumes With Their Options"
      (let ((text (installer-fstab 'uefi (uefi-uuids))))
        (assert-true (contains? text
                                "UUID=cccc-root  /  btrfs  compress=zstd,noatime,subvol=@  0 0")
          #:name "Root mounts the @ subvolume of the BTRFS UUID")
        (assert-true (contains? text "subvol=@home")
          #:name "Home mounts its own subvolume")
        (assert-true (contains? text "nodev,nosuid,subvol=@home")
          #:name "Home keeps device nodes and setuid binaries out")
        (assert-true (contains? text "subvol=@snapshots")
          #:name "The snapshots have a mountpoint of their own")
        (assert-true (contains? text "UUID=aaaa-boot  /boot  ext4")
          #:name "The boot partition is mounted by UUID")
        (assert-true (contains? text "UUID=1111-2222  /boot/efi  vfat")
          #:name "The ESP is mounted by its FAT UUID")
        (assert-true (contains? text "umask=0077")
          #:name "The ESP is readable by root alone")))

    (test "An MBR fstab Has No ESP Line"
      (let ((text (installer-fstab 'mbr (mbr-uuids))))
        (assert-true (not (contains? text "/boot/efi"))
          #:name "There is no EFI System Partition to mount")
        (assert-true (contains? text "UUID=aaaa-boot  /boot  ext4")
          #:name "The boot partition is still mounted")))

    (test "The Kernel Opens The Volume By UUID And Mounts The Subvolume"
      (let ((cmdline (installer-grub-cmdline #:luks "bbbb-luks"
                                             #:root "cccc-root")))
        (assert-true (contains? cmdline "rd.luks.uuid=bbbb-luks")
          #:name "The initramfs is told which LUKS container to open")
        (assert-true (contains? cmdline "root=UUID=cccc-root")
          #:name "The kernel is told which BTRFS filesystem is root")
        (assert-true (contains? cmdline "rootflags=subvol=@")
          #:name "Root is the @ subvolume, not the top level")))

    (test "The Initramfs Carries The Crypt Module And The BTRFS Driver"
      (let ((text (installer-dracut-conf)))
        (assert-true (contains? text "add_dracutmodules+=\" crypt \"")
          #:name "dm-crypt is in the initramfs")
        (assert-true (contains? text "filesystems+=\" btrfs \"")
          #:name "BTRFS is in the initramfs")))

    (test "GRUB Is Installed For The Firmware The Disk Boots From"
      (assert-equal #:expect
        '("grub-install" "--target=x86_64-efi" "--efi-directory=/boot/efi"
          "--bootloader-id=heks")
        #:got (installer-grub-install-command 'uefi "/dev/vda")
        #:name "UEFI installs GRUB's EFI target into the ESP")
      (assert-equal #:expect
        '("grub-install" "--target=i386-pc" "/dev/vda")
        #:got (installer-grub-install-command 'mbr "/dev/vda")
        #:name "MBR writes the boot code into the disk's own MBR"))))

(define (plan-rows-case)
  "Return the case for the rows the plan screen offers to change.

Each row is one answer with what it holds now: the screen is a menu of these, so
changing one is one question and not the wizard again.  What a row says is read
from the answers, so a row whose question has nothing in it yet is the failure
this case exists for - `#f` drawn where a person expects a value.

The two machines this case plays are directories of its own: a machine whose
firmware names no hypervisor, and one that is a QEMU guest.  The machine running
the suite is whichever of the two it is, and a case that asked it would pass here
and fail in a pipeline on a virtual machine."
  (let* ((bare (format #f "/tmp/heks-installer-dmi-bare-~a" (getpid)))
         (guest (format #f "/tmp/heks-installer-dmi-guest-~a" (getpid))))
    (make-directory-tree! bare)
    (make-directory-tree! guest)
    (for-each (lambda (field)
                (write-line-file (format #f "~a/~a" guest field)
                                 "QEMU Standard PC"))
              '("sys_vendor" "product_name"))
    (installer-state
     (list (cons 'layout 'existing)
           (cons 'mode 'uefi)
           (cons 'disk #f)
           (cons 'root-part "/dev/vda3")
           (cons 'boot-part "/dev/vda2")
           (cons 'esp-part "/dev/vda1")
           (cons 'online? #f)
           (cons 'swap 4)
           (cons 'timezone "Europe/Madrid")
           (cons 'language "en_US")
           (cons 'keymap "es")
           (cons 'hostname "box")
           (cons 'user "joe")
           (cons 'admin #t)
           (cons 'extras '("checkouts"))
           (cons 'guest #f)))
    (parameterize ((installer-dmi-dir bare))
      (let* ((rows (installer-plan-rows))
             (label (lambda (tag)
                      (let ((row (assoc tag rows)))
                        (and row (cadr row))))))
        (assert-equal #:expect "Target: /dev/vda3"
          #:got (label "target")
          #:name "The target row names the partition the layout mounts")
        (assert-equal #:expect "Timezone: Europe/Madrid"
          #:got (label "clock")
          #:name "A row is its question and the answer it holds")
        (assert-equal #:expect "User password: set"
          #:got (label "userpass")
          #:name "A password is shown as set and never as anything it is")
        (assert-equal #:expect #f
          #:got (label "encryption")
          #:name "A layout with no container has no passphrase row")
        (assert-true (not (label "guest"))
          #:name "A machine that is no guest has no guest tools row")
        (assert-true (not (string-contains (apply string-append
                                                  (map cadr rows))
                                           "#f"))
          #:name "No row is drawn with an answer nobody gave")))
    ;; The same screen on a machine the firmware names as a guest: the row is
    ;; there then, and it is the hypervisor's own name.
    (parameterize ((installer-dmi-dir guest))
      (assert-true
        (if (let ((row (assoc "guest" (installer-plan-rows))))
              (and row (string-contains (cadr row) "QEMU")))
          #t
          #f)
        #:name "A guest has the row, naming the hypervisor it is a guest of"))))

(define (plan-suite)
  (suite "The plan answers argument vectors, not shell lines"
    (test "The Disk Is A List Of Commands Whose Words Are Paths"
      (let ((commands (installer-mount-commands 'uefi)))
        (assert-true (every list? commands)
          #:name "Every step is an argument vector")
        (assert-true (every (lambda (argv)
                              (and (string? (car argv))
                                (every string? argv)))
                            commands)
          #:name "Every word is a string, and the first is the program")
        (assert-true (not (any (lambda (argv)
                                 (any (lambda (word)
                                        (or (contains? word "$")
                                          (contains? word "'")))
                                      argv))
                               commands))
          #:name "No word is a shell variable or a quoted sentence")
        (assert-equal #:expect '("wipefs" "-a" "/dev/vda")
          #:got (first commands)
          #:name "Wiping the disk is a command with the disk as its argument")))

    (test "The Partitions Are Named From The Disk, Suffix And All"
      (assert-equal #:expect "/dev/vda1"
        #:got (installer-partition-device "/dev/vda" 1 'uefi)
        #:name "A letter disk gets a bare number")
      (assert-equal #:expect "/dev/nvme0n1p1"
        #:got (installer-partition-device "/dev/nvme0n1" 1 'uefi)
        #:name "A disk whose name ends in a digit gets a p"))

    (test "The Partitions Are Probed Before Anything Formats Them"
      (assert-true (< (step-position 'uefi "mkpart root")
                      (step-position 'uefi "partprobe"))
        #:name "The table is written before the kernel is told about it")
      (assert-true (< (step-position 'uefi "partprobe")
                      (step-position 'uefi "mkfs.vfat"))
        #:name "And the kernel knows the partitions before they are formatted")
      (assert-true (< (step-position 'mbr "mkpart primary")
                      (step-position 'mbr "mkfs.ext4"))
        #:name "An MBR disk is probed before its boot partition is formatted"))

    (test "The Passphrase Goes In On Standard Input, Never In A Command"
      ;; `ps' is world-readable, and a passphrase in argv is on the record - and
      ;; a passphrase in a file is one the next person at the machine can read.
      ;; cryptsetup takes it on its standard input, and the wizard hands it over
      ;; from its own state: no file is named, so there is nothing to shred.
      (let ((commands (installer-mount-commands 'uefi)))
        (assert-true (every (lambda (argv)
                              (or (not (member "cryptsetup" argv))
                                (installer-secret-row? argv)))
                            commands)
          #:name "Every cryptsetup command reads the key from standard input")
        (assert-true (any (lambda (argv)
                            (and (equal? "cryptsetup" (car argv))
                              (member "luksFormat" argv)
                              (member "--key-file" argv)
                              (member "-" argv)
                              #t))
                          commands)
          #:name "luksFormat names `-', which is standard input")
        (assert-true (not (any (lambda (argv)
                                 (equal? "shred" (car argv)))
                               commands))
          #:name "And there is no key file to shred afterwards")))

    (test "The Container Is Formatted Without Asking The Terminal"
      ;; cryptsetup's own "Are you sure?" is asked on the terminal and answers
      ;; with exit 1 when nobody types yes: under the log window the prompt is
      ;; unreadable and the install stopped there.  --key-file answers the
      ;; passphrase; --batch-mode is what stops the confirmation.
      (let ((commands (installer-mount-commands 'uefi)))
        (assert-true (any (lambda (argv)
                            (and (member "luksFormat" argv)
                              (member "--batch-mode" argv)
                              #t))
                          commands)
          #:name "luksFormat is given --batch-mode, not the terminal's answer")))

    (test "The Swap File Is Made COW-Free Before Anything Is Written Into It"
      (let ((commands (installer-swap-commands "/mnt" #:size 4)))
        (assert-equal #:expect 5
          #:got (length commands)
          #:name "Five steps: the file, btrfs, the size, the mode, the header")
        (assert-true (contains? (command-words (second commands)) "chattr +C")
          #:name "Copy-on-write is off before the allocation")
        (assert-true (contains? (command-words (third commands)) "fallocate -l 4G")
          #:name "The file is four gibibytes")
        (assert-true (contains? (command-words (fifth commands)) "mkswap")
          #:name "And it ends with the swap header"))
      (assert-equal #:expect '()
        #:got (installer-swap-commands "/mnt" #:size 0)
        #:name "A machine that wants no swap gets no file"))))

(define (extras-suite)
  (suite "What the medium offers once the disk is written"
    (test "The Extras Are A List Of Defaults And Answers"
      (let ((extras (installer-extras)))
        (assert-equal #:expect 9
          #:got (length extras)
          #:name "Nine things a machine can be left ready with")
        (assert-equal #:expect '(checkouts packages apps shell-emacs assistant)
          #:got (map (lambda (extra) (assq-ref extra 'key))
                     (filter (lambda (extra) (assq-ref extra 'default?)) extras))
          #:name "The defaults are what a workstation wants")
        (assert-equal #:expect '(model flatpak sandbox emacs)
          #:got (map (lambda (extra) (assq-ref extra 'key))
                     (remove (lambda (extra) (assq-ref extra 'default?)) extras))
          #:name "The four that cost the most are offered off")))

    (test "The Local Model Is A Download, Not A Default"
      ;; The weights, the runner and the corpus are a few gigabytes nobody
      ;; asked for: the option is there and it is unchecked, and ticking it
      ;; runs the same task the command line does.
      (let ((model (find (lambda (extra) (eq? (assq-ref extra 'key) 'model))
                         (installer-extras)))
            (row (assoc "model" (installer-extras-checklist))))
        (assert-equal #:expect #f
          #:got (assq-ref model 'default?)
          #:name "The local model is offered unchecked")
        (assert-equal #:expect 'install-model
          #:got (assq-ref model 'task)
          #:name "Ticking it runs the download task")
        (assert-true (contains? (assq-ref model 'label) "Qwen2.5-Coder")
          #:name "The label names the family it fetches")
        (assert-equal #:expect "off"
          #:got (third row)
          #:name "And the checklist row draws it off")))

    (test "Every Extra Names A Task And A Line For The Screen"
      (for-each (lambda (extra)
                  (assert-true (symbol? (assq-ref extra 'key))
                    #:name "The tag the checklist returns is a symbol")
                  (assert-true (string? (assq-ref extra 'label))
                    #:name "The label is a sentence")
                  (assert-true (symbol? (assq-ref extra 'task))
                    #:name "The task is the maak task it runs"))
                (installer-extras)))

    (test "The Emacs Build Knows Its Project And Its Source"
      ;; The build lives in heks-emacs and reads a checkout of Emacs master,
      ;; which are two things `maak emacs-update' does not make.
      (let ((emacs (find (lambda (extra) (eq? (assq-ref extra 'key) 'emacs))
                         (installer-extras))))
        (assert-equal #:expect "heks-emacs"
          #:got (assq-ref emacs 'project)
          #:name "The task runs in the editor's own project")
        (assert-true (contains? (assq-ref emacs 'clone) "emacs-mirror")
          #:name "And the source it builds is named")))

    (test "The Checklist Rows Are The Extras' Own Tags"
      (let ((rows (installer-extras-checklist)))
        (assert-equal #:expect 9
          #:got (length rows)
          #:name "One row per extra")
        (assert-equal #:expect "checkouts"
          #:got (first (first rows))
          #:name "The first row is the one that is cheap and on")
        (assert-equal #:expect "on"
          #:got (third (first rows))
          #:name "A default is on")
        (assert-equal #:expect "off"
          #:got (third (last rows))
          #:name "And the Emacs build is off")))

    (test "The Projects The Desktop Is Made Of Have One URL Each"
      (let ((projects (installer-project-sources)))
        (assert-equal #:expect 13
          #:got (length projects)
          #:name "Three checkouts and the ten collection programs")
        (assert-equal #:expect (length projects)
          #:got (length (delete-duplicates (map car projects)))
          #:name "Each project is named once")
        (assert-true (every (lambda (project)
                              (contains? (cdr project) ".git"))
                            projects)
          #:name "And each URL is a clone URL")))))

(define (candidate-dir name)
  "Return a scratch directory for @var{name}, under this process's own path."
  (format #f "/tmp/heks-cand-~a/~a" (getpid) name))

(define (candidates-suite)
  (suite "The lists the picked answers come from"
    (test "The Partitions Are The Ones With A Filesystem On Them"
      ;; A partition with no filesystem is one the person has not finished
      ;; making; offering it as a row is a menu of partitions that cannot be
      ;; mounted.
      (parameterize
        ((installer-capture
          (canned-capture
           '((("lsblk" "-rpno" "NAME,FSTYPE,TYPE")
              . "/dev/vda1 vfat part\n/dev/vda2  part\n/dev/vda3 btrfs part\n")))))
        (assert-equal #:expect '("/dev/vda1" "/dev/vda3")
          #:got (installer-partition-candidates)
          #:name "The empty filesystem is not a row")))

    (test "The Zones Are The Table's Own Names, Sorted"
      (let ((dir (candidate-dir "tz")))
        (write-line-file
         (format #f "~a/zone.tab" dir)
         (string-append
          "# a comment with\ttabs\tand three fields\n"
          "ES\t+4025-00342\tEurope/Madrid\tMadrid\n"
          "FR\t+4852+00220\tEurope/Paris\tParis\n"))
        (parameterize ((installer-zoneinfo-dir dir))
          (assert-equal #:expect '("Europe/Madrid" "Europe/Paris")
            #:got (installer-timezone-candidates)
            #:name "The comment is not a zone and the names are sorted"))))

    (test "The Keymaps Are The Tree's Own File Names"
      (let ((dir (candidate-dir "keymaps")))
        (write-line-file (format #f "~a/i386/qwerty/es.map.gz" dir) "")
        (write-line-file (format #f "~a/i386/azerty/fr.map.gz" dir) "")
        (write-line-file (format #f "~a/us.map.gz" dir) "")
        (parameterize ((installer-keymap-dir dir))
          (assert-equal #:expect '("es" "fr" "us")
            #:got (installer-keymap-candidates)
            #:name "A layout two directories down is a row")
          (assert-true (installer-keymap-exists? "es")
            #:name "And it is an answer the check accepts")
          (assert-true (not (installer-keymap-exists? "de"))
            #:name "A layout the tree does not carry is refused"))))

    (test "The Languages Are The Machine's Own, Without A Codeset"
      (parameterize
        ((installer-capture
          (canned-capture
           '((("locale" "-a")
              . "C\nC.utf8\nen_US.utf8\nen_US.UTF-8\npt_BR.utf8\nPOSIX\n")))))
        (assert-equal #:expect '("en_US" "pt_BR")
          #:got (installer-locale-candidates)
          #:name "Both spellings of UTF-8 are one language, and C is none")))

    (test "The Interfaces Are The Ones With A Type The Wizard Can Join"
      (parameterize
        ((installer-capture
          (canned-capture
           '((("nmcli" "-t" "-f" "DEVICE,TYPE" "device" "status")
              . "wlan0:wifi\neth0:ethernet\nlo:loopback\n:ethernet\n")))))
        (assert-equal #:expect '(("wlan0" . "wifi") ("eth0" . "ethernet"))
          #:got (installer-net-interfaces)
          #:name "Loopback and an empty device are not rows")))

    (test "The Networks One Interface Hears Are Named Once"
      (parameterize
        ((installer-capture
          (canned-capture
           '((("nmcli" "-t" "-f" "SSID" "device" "wifi" "list"
               "ifname" "wlan0")
              . "heks\n\nheks\ncafe\n")))))
        (assert-equal #:expect '("heks" "cafe")
          #:got (installer-wifi-networks "wlan0")
          #:name "A network heard twice is one row, and the blank is none")))))

(define (network-suite)
  (suite "Joining a wireless network"
    (test "A Network Is Picked, Joined, And Its Password Asked Only When Needed"
      ;; The first join is tried without a password, because an open network is
      ;; one screen shorter; the password is asked when that fails, and the
      ;; second join carries it.
      (let* ((log (format #f "/tmp/heks-wifi-~a.log" (getpid)))
             (calls '())
             (connects 0)
             (capture (canned-capture
                       '((("nmcli" "-t" "-f" "SSID" "device" "wifi" "list"
                           "ifname" "wlan0")
                          . "heks\ncafe\n"))))
             (command (lambda (argv)
                        (set! calls (cons argv calls))
                        (if (and (>= (length argv) 4)
                              (equal? (list-head argv 4)
                                      '("nmcli" "device" "wifi" "connect"))
                              (not (member "password" argv)))
                          (begin
                            (set! connects (+ connects 1))
                            (if (= connects 1) 1 0))
                          0))))
        (catch #t (lambda () (delete-file log)) (lambda (key . args) #f))
        (parameterize ((installer-command command)
                       (installer-capture capture)
                       (installer-log log))
          (installer-state
           (acons 'dialog (make-dialog #:plain? #t) (installer-state)))
          (let ((answers (open-input-string "heks\nhunter2\n")))
            (parameterize ((current-input-port answers))
              (assert-true (installer-join-wifi "wlan0")
                #:name "The join answers true when the second attempt works"))))
        (assert-true
          (not (eq? #f (member (list "nmcli" "device" "wifi" "connect" "heks"
                                     "password" "hunter2" "ifname" "wlan0")
                               calls)))
          #:name "The network is joined with the password the person typed")
        (catch #t (lambda () (delete-file log)) (lambda (key . args) #f))))))

(define (translation-suite)
  (suite "The screens' prose is the catalogue's"
    (test "A Message With No Catalogue Is Itself"
      (parameterize ((installer-locale-dir "/tmp/no-such-heks-locale"))
        (installer-setup-i18n!)
        (assert-equal #:expect "no catalogue has this message"
          #:got (installer-G "no catalogue has this message")
          #:name "A missing catalogue falls back to the English msgid")))

    (test "An Answer Fills The Placeholders The Catalogue Keeps"
      ;; A prompt built from an answer is the catalogue's sentence with the
      ;; placeholders a translator keeps, filled after the translation.
      (parameterize ((installer-locale-dir "/tmp/no-such-heks-locale"))
        (installer-setup-i18n!)
        (assert-equal #:expect "vda is 32 GiB."
          #:got (installer-G-format "$disk is ${size_gib} GiB."
                                    (list (cons "$disk" "vda")
                                          (cons "${size_gib}" "32")))
          #:name "The values fill the placeholders the sentence carries")))

    (test "An Answer Is Quoted Inside The Sentence"
      (parameterize ((installer-locale-dir "/tmp/no-such-heks-locale"))
        (installer-setup-i18n!)
        (assert-equal #:expect "'dave' is not a user name."
          #:got (installer-G-format "'$answer' is not a user name."
                                    (list (cons "$answer" "dave")))
          #:name "The quotes are the catalogue's, the answer is the screen's")))

    (test "The Wizard's Sentences Are In The Template"
      ;; The screens pass English msgids to `installer-G'; a sentence the
      ;; template does not name is a screen a translator cannot reach.
      (let ((template (call-with-input-file "po/heks-linux.pot"
                                            get-string-all)))
        (for-each
         (lambda (sentence)
           (assert-true (contains? template sentence)
             #:name (format #f "~s is in the template" sentence)))
         '("The layout"
           "The swap file"
           "Which partition is /"
           "This medium puts the desktop on a disk of your choosing"
           "A fully manual install."
           "Install with this plan?"
           "Power the machine off now?"
           "Choose an answer below to change it; the first row writes the disk."
           "connected"
           "not connected"
           "set"
           "on"
           "Encryption:"
           "Root password:"
           "The login"
           "Login without a password:"
           "Should $user_name log in without a password?"
           ;; The titles and rows the screens gained, which a translator
           ;; cannot reach until the template names them.
           "msgid \"Welcome\""
           "Yes: sudo, with the account password"
           "No: only root changes the system"
           "Yes: install them"
           "No: leave this machine bare"
           "Carry on without a network"
           "nothing else"
           ;; The prompts built from an answer: the catalogue carries the
           ;; placeholders and the screen fills them.
           "'$answer' is not a user name."
           "'$answer' is not a hostname."
           "'$answer' is not a keymap."
           "'$answer' is not a timezone."
           "'$answer' is not a size."
           "'$answer' is not a locale."
           "$disk is ${size_gib:-0} GiB."
           "$disk is ${size_gib} GiB."
           "This machine is a $name guest."
           "Password for $user_name."
           "Password for $ssid."
           "Could not join $ssid."
           "$choice has no address yet."
           "Bringing $device up.  Waiting for an address."
           "Nothing here matches %s."
           "%s (%s matches)"))))))

(define (launcher-suite)
  (suite "heks-install is a launcher, and the facts are the build's"
    (test "The Program Is A Launcher That Runs The Installer Module"
      (let ((text (installer-script)))
        (assert-true (contains? text "#!/usr/bin/env -S guile")
          #:name "The shebang is guile, with the payload on its load path")
        (assert-true (contains? text "-L /usr/local/lib/heks-linux/src")
          #:name "The modules travel with the payload")
        (assert-true (contains? text "(use-modules (heks-linux installer))")
          #:name "The launcher loads the module before it looks anything up")
        (assert-true (contains? text "(main (command-line)")
          #:name "And calls the program's entry point")
        (assert-true (contains? text "(version .")
          #:name "The facts travel in the launcher")))

    (test "The Launcher Carries The Facts The Medium Cannot Read For Itself"
      (let ((facts (image-installer-facts)))
        (for-each
         (lambda (key)
           (assert-true (not (eq? #f (assq key facts)))
             #:name (format #f "~a is among the facts" key)))
         '(version arch name payload theme theme-contrast timezone language
                   keymap placeholder firstboot hypervisors labels
                   guest-packages grub-defaults grub-theme-path)))
      (assert-equal #:expect "Heks"
        #:got (let ((text (assq-ref (image-installer-facts) 'grub-defaults)))
                (and (string-contains text "GRUB_DISTRIBUTOR=\"Heks\"")
                  "Heks"))
        #:name "The boot menu names this system, from the module that owns it"))

    (test "The Installer Module Stays Free Of The Libraries A Medium May Not Carry"
      ;; The program runs on a medium with guile and the payload: a medium built
      ;; without `maak xbps-build' has no guile-scriba and no guile-json either,
      ;; and one of this tree's modules that imports them breaks the wizard
      ;; before its first screen - `no code for module (json)', on tty1.
      (let ((source (call-with-input-file "src/heks-linux/installer.scm"
                                          get-string-all)))
        (assert-true (not (contains? source "#:use-module (scriba scriba)"))
          #:name "The installer imports no scriba")
        (assert-true (not (contains? source "#:use-module (heks-linux image)"))
          #:name "Nor the image module that carries it")
        (assert-equal #:expect '()
          #:got (installer-foreign-imports)
          #:name "Nor does anything it loads reach outside Guile's own libraries")))))

;; ===========================================
;; Running it
;; ===========================================

(define (run-suite)
  (suite "The install, run against a disk that does not exist"
    (test "Both Firmwares Install Through To The Done Screen"
      (assert-equal #:expect 0
        #:got (exit-status 'uefi)
        #:name "The UEFI install runs from the first phase to the last")
      (assert-equal #:expect 0
        #:got (exit-status 'mbr)
        #:name "And so does the MBR one"))

    (test "The Default Extras Do Not Fetch The Model"
      (assert-true (not (contains? (output-of 'uefi) "install-model"))
        #:name "A machine installed with the defaults never downloads the model"))

    (test "The ESP Is Mounted Before GRUB Writes To It"
      (assert-true (< (line-position 'uefi "mount /dev/vda2 ")
                      (line-position 'uefi "mount /dev/vda1 "))
        #:name "The boot partition is mounted before the ESP inside it")
      (assert-true (< (line-position 'uefi "mount /dev/vda1 ")
                      (line-position 'uefi "chroot grub-install"))
        #:name "And the ESP is mounted before GRUB is installed into it")
      (assert-equal #:expect #f
        #:got (line-position 'mbr "/boot/efi")
        #:name "An MBR disk mounts no ESP at all"))

    (test "The Disk That Is Left Boots: The Loader Is Where The Firmware Looks"
      (assert-true (file-exists?
                    (format #f "~a/target/boot/efi/EFI/heks/grubx64.efi"
                            (scratch-of 'uefi)))
        #:name "The loader the firmware's own entry names is on the ESP")
      (assert-true (file-exists?
                    (format #f "~a/target/boot/efi/EFI/BOOT/BOOTX64.EFI"
                            (scratch-of 'uefi)))
        #:name "And so is the one a firmware with no usable entry falls back to")
      (assert-true (contains? (output-of 'uefi)
                              "the EFI loader is at EFI/heks/grubx64.efi")
        #:name "The log says which loader the disk boots with")
      (assert-equal #:expect 1
        #:got (length (filter (lambda (line)
                                (not (eq? #f (string-contains line " heks "))))
                              (string-split (firmware-entries-of 'uefi) #\newline)))
        #:name "One entry is named after this tree, not two")
      (assert-equal #:expect #f
        #:got (string-contains (firmware-entries-of 'uefi) "Boot0002")
        #:name "The stale one, from the disk that used to be here, is gone"))

    (test "An MBR Disk Is Booted By Its Own First Block"
      (assert-true (file-exists?
                    (format #f "~a/devs/-dev-vda/boot-sector" (scratch-of 'mbr)))
        #:name "The boot sector is written into the disk's own first block")
      (assert-true (file-exists?
                    (format #f "~a/target/boot/grub/i386-pc/core.img"
                            (scratch-of 'mbr)))
        #:name "And the core image the boot sector reads is on the boot partition")
      (assert-true (contains? (output-of 'mbr)
                              "the boot sector and its core image are written")
        #:name "The log says both are there")
      (assert-equal #:expect #f
        #:got (file-exists? (format #f "~a/target/boot/efi/EFI"
                                    (scratch-of 'mbr)))
        #:name "And an MBR install writes no EFI loader at all"))

    (test "A BIOS Disk Made Of Partitions Knows Which Disk To Boot From"
      (assert-equal #:expect 0
        #:got (exit-status 'mbr #:layout "existing")
        #:name "An MBR install onto partitions you made runs through")
      (assert-true (file-exists?
                    (format #f "~a/devs/-dev-vda/boot-sector"
                            (scratch-of 'mbr #:layout "existing")))
        #:name "And the boot sector lands on the disk that holds them")
      (assert-true (contains? (output-of 'mbr #:layout "existing")
                              "the BIOS boot code goes on /dev/vda")
        #:name "The log names the disk it wrote to"))

    (test "The Loader Is Written Before The Boot Menu Names It"
      (assert-true (< (line-position 'uefi "chroot grub-install")
                      (line-position 'uefi "grub-mkconfig"))
        #:name "A menu built before the loader is a menu nothing reads"))

    (test "The Partitions Are Probed Before Anything Formats Them"
      (assert-true (< (step-position 'uefi "mkpart root")
                      (step-position 'uefi "partprobe"))
        #:name "The table is written before the kernel is told about it")
      (assert-true (< (step-position 'uefi "partprobe")
                      (step-position 'uefi "mkfs.vfat"))
        #:name "And the kernel knows the partitions before they are formatted"))

    (test "The Installed System Is Written For The Disk It Found"
      (assert-true (contains? (installed-file 'uefi "etc/fstab") "/boot/efi")
        #:name "A UEFI fstab mounts the ESP")
      (assert-true (not (contains? (installed-file 'mbr "etc/fstab")
                                   "/boot/efi"))
        #:name "An MBR fstab has no ESP to mount")
      (assert-true (contains? (installed-file 'uefi "etc/fstab") "subvol=@home")
        #:name "The subvolumes the layout made are the ones fstab mounts")
      (assert-true (contains? (installed-file 'uefi "etc/sudoers")
                              "# %wheel ALL=(ALL:ALL) ALL")
        #:name "sudo's own file is left as sudo ships it")
      (assert-equal #:expect "box\n"
        #:got (installed-file 'uefi "etc/hostname")
        #:name "The hostname is the answer the wizard was given")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              "rd.luks.uuid=")
        #:name "The kernel command line names the container by UUID")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              "GRUB_DISTRIBUTOR=\"Heks\"")
        #:name "And the boot menu names this system")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              "GRUB_THEME=\"/boot/grub/themes/heks/theme.txt\"")
        #:name "The theme is the payload's, at the path GRUB reads")
      (assert-true (installed-exists? 'uefi "boot/grub/themes/heks/theme.txt")
        #:name "The theme itself is in the installed system")
      (assert-equal #:expect 493
        #:got (installed-perms 'uefi "etc/grub.d/40_custom")
        #:name "And 40_custom is executable, or grub-mkconfig skips it")
      (assert-true (contains? (output-of 'uefi) "the boot menu is themed")
        #:name "The record says the menu it left behind"))

    (test "Each Layout Installs, And Only One Writes A Table"
      (assert-equal #:expect 0
        #:got (exit-status 'uefi #:layout "btrfs")
        #:name "The unencrypted whole-disk layout installs")
      (assert-true (contains? (output-of 'uefi #:layout "btrfs")
                              "mount /dev/vda3 ")
        #:name "Its root is the partition itself")
      (assert-equal #:expect #f
        #:got (line-position 'uefi "cryptsetup" #:layout "btrfs")
        #:name "And no container is made")
      (assert-equal #:expect 0
        #:got (exit-status 'uefi #:layout "existing")
        #:name "The partitions-you-made layout installs")
      (assert-equal #:expect #f
        #:got (line-position 'uefi "parted" #:layout "existing")
        #:name "It writes no partition table")
      (assert-equal #:expect #f
        #:got (line-position 'uefi "wipefs -a" #:layout "existing")
        #:name "It wipes nothing")
      (assert-equal #:expect #f
        #:got (line-position 'uefi "mkfs" #:layout "existing")
        #:name "And it formats nothing")
      (assert-true (contains? (output-of 'uefi #:layout "existing")
                              "chroot grub-install")
        #:name "The boot loader is still installed"))

    (test "The Installed System Gets A Swap File, And fstab Starts It"
      (assert-true (contains? (installed-file 'uefi "etc/fstab")
                              "/swap  none  swap  defaults  0 0")
        #:name "fstab names the swap file")
      (assert-true (not (eq? #f (installed-swap 'uefi)))
        #:name "And the file is there, with a swap header in it")
      (assert-equal #:expect #f
        #:got (installed-swap 'uefi #:swap "0")
        #:name "A size of zero makes no file")
      (assert-true (not (contains? (installed-file 'uefi "etc/fstab" #:swap "0")
                                   "/swap"))
        #:name "And writes no fstab row either"))

    (test "The Machine Knows Its Own Name"
      (assert-equal #:expect "127.0.0.1  localhost\n::1  localhost\n127.0.1.1  box\n"
        #:got (installed-file 'uefi "etc/hosts")
        #:name "The hostname is in /etc/hosts, beside localhost"))

    (test "A Machine Installed Offline Finishes Itself At The First Boot"
      (assert-equal #:expect 0
        #:got (exit-status 'uefi #:offline? #t)
        #:name "An install with no network still finishes")
      (assert-true (installed-exists? 'uefi
                                      "etc/runit/core-services/50-heks-firstboot.sh"
                                      #:offline? #t)
        #:name "It leaves the first boot a script that builds the desktop")
      (assert-equal #:expect "joe\n"
        #:got (installed-file 'uefi "etc/heks-linux/firstboot-account" #:offline? #t)
        #:name "For the account the wizard created, by name")
      (assert-true (contains? (installed-file 'uefi
                                              "etc/runit/core-services/50-heks-firstboot.sh"
                                              #:offline? #t)
                              "heks-setup \"$account\"")
        #:name "Which runs the same command the install would have")
      (assert-true (not (installed-exists? 'uefi
                                           "etc/runit/core-services/50-heks-firstboot.sh"))
        #:name "An install that finished the desktop leaves none"))

    (test "The Retry Asks The Network The Way The Wizard Did"
      (let ((firstboot (installed-file 'uefi
                                       "etc/runit/core-services/50-heks-firstboot.sh"
                                       #:offline? #t)))
        (assert-true (contains? firstboot "nmcli -t -f STATE general")
          #:name "NetworkManager is asked first, as the wizard asks it")
        (assert-true (contains? firstboot "curl -fsS")
          #:name "An HTTPS request answers where ICMP is filtered")
        (assert-true (contains? firstboot "if online; then")
          #:name "And the retry asks that one question, not a ping")))

    (test "The Account Administers The Machine When That Is The Answer"
      (assert-true (contains? (output-of 'uefi) "chroot usermod -aG wheel joe")
        #:name "The default answer puts the account in wheel")
      (assert-true (contains? (output-of 'uefi) "chroot usermod -aG libvirt joe")
        #:name "And in the group that owns the virtual machines' socket")
      (assert-true (contains? (installed-file 'uefi "etc/sudoers.d/10-heks-wheel")
                              "%wheel ALL=(ALL:ALL) ALL")
        #:name "And the rule that makes the group mean something is in the target")
      (assert-true (not (contains? (installed-file 'uefi "etc/sudoers.d/10-heks-wheel")
                                   "NOPASSWD"))
        #:name "Which asks for that account's password")
      (assert-equal #:expect 288
        #:got (installed-perms 'uefi "etc/sudoers.d/10-heks-wheel")
        #:name "0440: sudo reads a sudoers file no other way")
      (assert-true (contains? (output-of 'uefi)
                              (format #f "chown root:root ~a/target/etc/sudoers.d"
                                      (scratch-of 'uefi)))
        #:name "The include directory is handed to root")
      (assert-equal #:expect 0
        #:got (exit-status 'mbr #:admin "no")
        #:name "An answer of no installs all the same")
      (assert-true (contains? (output-of 'mbr #:admin "no")
                              "chroot gpasswd -d joe wheel")
        #:name "It takes the account out of the group the image built it in")
      (assert-true (not (contains? (output-of 'mbr #:admin "no")
                                   "usermod -aG wheel"))
        #:name "And never adds it back")
      (assert-true (not (installed-exists? 'mbr "etc/sudoers.d/10-heks-wheel"
                                           #:admin "no"))
        #:name "Nor leaves the rule behind"))

    (test "The Account Can Run Rootless Containers"
      ;; Podman and distrobox run the account's containers as a range of ids it
      ;; does not own, and /etc/subuid and /etc/subgid are what say which range
      ;; is whose.  The payload's copy names the account the medium was built
      ;; with; the machine's names the one this install created.
      (assert-equal #:expect "joe:100000:65536\n"
        #:got (installed-file 'uefi "etc/subuid")
        #:name "The target's /etc/subuid names the account the wizard was given")
      (assert-equal #:expect "joe:100000:65536\n"
        #:got (installed-file 'uefi "etc/subgid")
        #:name "And /etc/subgid carries the same range")
      (assert-equal #:expect 420
        #:got (installed-perms 'uefi "etc/subuid")
        #:name "0644, the mode the shadow tools read it as the account"))

    (test "The Clock And The Language Are The Answers, Not The Medium's"
      (assert-equal #:expect "LANG=en_US.UTF-8\n"
        #:got (installed-file 'uefi "etc/locale.conf")
        #:name "The language the wizard was given is the one the system speaks")
      (assert-equal #:expect "/usr/share/zoneinfo/Europe/Madrid"
        #:got (installed-link 'uefi "etc/localtime")
        #:name "The clock is the timezone the wizard was given"))

    (test "The New System Is Updated Before The Machine Is Handed Over"
      (assert-true (contains? (output-of 'uefi) "xbps-install -Suy")
        #:name "The upgrade runs inside the installed system")
      (assert-equal #:expect #f
        #:got (line-position 'uefi "xbps-install -Suy" #:offline? #t)
        #:name "Offline it is skipped"))

    (test "A Transaction That Failed Is Asked Again, And Never Called An Upgrade"
      (assert-equal #:expect 0
        #:got (exit-status 'uefi #:case-name "blink")
        #:name "A mirror that blinks once does not stop the install")
      (assert-equal #:expect 1
        #:got (length (filter (lambda (line)
                                (contains? line "asking the repositories once more"))
                              (run-lines 'uefi #:case-name "blink")))
        #:name "The transaction is asked a second time")
      (assert-true (contains? (output-of 'uefi #:case-name "blink")
                              "ok upgrading the new system")
        #:name "And what it installed is what the repositories carry")
      (assert-equal #:expect 2
        #:got (length (filter (lambda (line)
                                (and (contains? line "xbps-install -Suy")
                                  (contains? line "did not run")))
                              (run-lines 'uefi #:case-name "mirror-down")))
        #:name "A mirror that keeps failing is asked twice, and not forever")
      (assert-true (not (contains? (output-of 'uefi #:case-name "mirror-down")
                                   "ok upgrading the new system"))
        #:name "A transaction that keeps failing is not called an upgrade")
      (assert-true (contains? (output-of 'uefi #:case-name "mirror-down")
                              "the upgrade did not finish")
        #:name "The record says the new system keeps the medium's packages"))

    (test "The Pseudo Filesystems Come Off Before The Target They Sit In"
      (let* ((target (format #f "~a/target" (scratch-of 'uefi)))
             (root (last-exact-line-position
                    'uefi (format #f "umount ~a" target))))
        (assert-true (not (eq? #f root))
          #:name "The target itself is unmounted at the end of the install")
        (for-each
         (lambda (tree)
           (let ((tree-position
                  (exact-line-position
                   'uefi (format #f "umount ~a/~a" target tree))))
             (assert-true (and (not (eq? #f tree-position))
                            (< tree-position root))
               #:name (format #f "/~a is unmounted before the target it sits in"
                              tree))))
         '("run" "dev" "sys" "proc"))))

    (test "A Failed Install Puts The Machine Back The Same Way"
      (let* ((target (format #f "~a/target"
                             (scratch-of 'uefi #:case-name "no-kernel")))
             (root (last-exact-line-position
                    'uefi (format #f "umount ~a" target)
                    #:case-name "no-kernel")))
        (assert-equal #:expect 1
          #:got (exit-status 'uefi #:case-name "no-kernel")
          #:name "The install that could not prove itself still stops")
        (assert-true (contains? (output-of 'uefi #:case-name "no-kernel")
                                "the target is unmounted again")
          #:name "And it says it put the machine back")
        (for-each
         (lambda (tree)
           (let ((tree-position
                  (exact-line-position
                   'uefi (format #f "umount ~a/~a" target tree)
                   #:case-name "no-kernel")))
             (assert-true (and (not (eq? #f tree-position))
                            (< tree-position root))
               #:name (format #f "/~a comes off before the target it sits in"
                              tree))))
         '("run" "dev" "sys" "proc"))))

    (test "The Console Layout Is The Answer, In Void's Own File"
      (assert-true (contains? (installed-file 'uefi "etc/rc.conf") "KEYMAP=es")
        #:name "The console's keymap is the one the wizard was given"))

    (test "The Answers Travel To The Desktop The Medium Renders"
      (assert-equal #:expect
        (string-append
         ";; heks-linux: the answers heks-install was given for this machine.\n"
         "(heks-linux-timezone \"Europe/Madrid\")\n"
         "(heks-linux-language \"en_US\")\n"
         "(heks-linux-keyboard-layout \"es\")\n"
         "(heks-linux-hostname \"box\")\n")
        #:got (installed-file
               'uefi "home/joe/.config/heks-linux/local-settings.scm")
        #:name "The four answers are the settings the render reads")
      (assert-true (< (line-position 'uefi "the answers travel to the desktop")
                      (line-position 'uefi "heks-setup"))
        #:name "And they are there before the render is started"))

    (test "The Login Without A Password Is An Answer The Machine Keeps"
      ;; The file is the answer either way, and `heks-setup' writes greetd's
      ;; table from the name in it - so a machine that answered no is not asked
      ;; the question again, and one that answered yes is not left asking for a
      ;; password because the render that would have read a setting never ran.
      (assert-equal #:expect ""
        #:got (installed-file 'uefi "etc/heks-linux/autologin")
        #:name "An install nobody asked for a passwordless login records no account")
      (assert-equal #:expect "joe\n"
        #:got (call-with-input-file
               (format #f "~a/target/etc/heks-linux/autologin"
                       (scratch-of 'uefi #:autologin? #t
                                   #:case-name "autologin"))
               get-string-all)
        #:name "And the answer yes names the account it logs in as"))

    (test "The Home Is Handed To The Account, Config Directory And All"
      (assert-true (contains? (output-of 'uefi) "chown -R 1000:1000")
        #:name "The handover carries the account's own ids")
      (assert-true (let ((handed (line-with (output-of 'uefi)
                                            "chown -R 1000:1000")))
                     (and handed (contains? handed "/home/joe/.config")))
        #:name "And it names the config directory the render writes in"))))

(define (guest-suite)
  (suite "A Machine That Is Somebody's Guest"
    (test "The Hypervisor Is A Fact The Launcher Carries"
      (let ((facts (image-installer-facts)))
        (assert-true (pair? (assq-ref facts 'hypervisors))
          #:name "The signatures travel with the launcher")
        (assert-true (pair? (assq-ref facts 'labels))
          #:name "And the names a person reads")
        (assert-true (pair? (assq-ref facts 'guest-packages))
          #:name "And the packages each one wants")))

    (test "The Installer Can Name The Hypervisor The Tables Name"
      (let ((dir (format #f "/tmp/heks-dmi-~a" (getpid))))
        (false-if-exception (mkdir dir))
        (for-each (lambda (name)
                    (call-with-output-file (format #f "~a/~a" dir name)
                                           (lambda (port)
                                             (display "QEMU Standard PC" port))))
                  '("sys_vendor" "product_name" "board_vendor" "bios_vendor"))
        (assert-equal #:expect 'kvm
          #:got (parameterize ((installer-dmi-dir dir))
                  (installer-virtual-machine-kind))
          #:name "A machine whose firmware says QEMU is a KVM guest")))

    (test "The Guest Packages Are Installed On A Machine That Is One"
      (let ((run (install-result 'uefi #:case-name "guest")))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "A guest install finishes")
        (assert-true (contains?
                      (cdr run)
                      "xbps-install -S --yes qemu-ga spice-vdagent")
          #:name "The packages the KVM table names are installed in the target")
        (assert-true (contains? (cdr run) "the guest tools are installed")
          #:name "And the record says they are")))

    (test "A Guest Installed Offline Leaves The Answer For The First Boot"
      (let ((run (install-result 'uefi #:case-name "guest-offline"
                                 #:offline? #t)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "An offline guest install finishes")
        (assert-true
          (file-exists?
           (format #f "~a/target/etc/heks-linux/vm-guest-tools"
                   (scratch-of 'uefi #:case-name "guest-offline" #:offline? #t)))
          #:name "The answer is a file heks-setup reads at the first boot")))))

(define (offline-suite)
  (suite "Installing with no network"
    (test "The Stores Are Skipped, Not Attempted, Without A Network"
      (assert-equal #:expect 0
        #:got (exit-status 'uefi #:offline? #t)
        #:name "The install finishes")
      (assert-true (contains? (output-of 'uefi #:offline? #t)
                              "no network: the stores")
        #:name "The record says why the desktop is not set up")
      (assert-true (contains? (output-of 'uefi #:offline? #t)
                              "no network: the new system keeps the packages")
        #:name "And why the system was not updated"))

    (test "The Summary Warns That The Plan Cannot Fetch"
      (assert-true
        (contains? (output-of 'uefi #:offline? #t)
                   (string-append "no network: the stores and the desktop are set up"
                                  " after the first boot"))
        #:name "The first boot is named as the place the desktop finishes"))))

(define (refusal-suite)
  (suite "What the wizard refuses, and when"
    (test "A Payload That Cannot Be Read Stops The Install Before The Disk"
      (let ((run (refused-run "broken-payload" 'uefi)))
        (assert-true (not (zero? (car run)))
          #:name "The install does not go on")
        (assert-true (contains? (cdr run) "cannot be read as a tarball")
          #:name "It says the medium is damaged")
        (assert-equal #:expect #f
          #:got (file-exists?
                 (format #f "~a/target/etc/hostname"
                         (scratch-of 'uefi #:case-name "broken-payload")))
          #:name "Nothing on the disk was written")))

    (test "A Disk Something Is Using Is Refused, From Another Console"
      (let ((run (refused-run "busy-disk" 'uefi)))
        (assert-true (not (zero? (car run)))
          #:name "The install does not go on")
        (assert-true (contains? (cdr run) "is in use")
          #:name "It says the disk is in use")
        (assert-true (contains? (cdr run) "/mnt/backup")
          #:name "And names the mountpoint it saw")))

    (test "A Disk Too Small For The System Is Refused Before The Copy"
      (let ((run (refused-run "small-disk" 'uefi)))
        (assert-true (not (zero? (car run)))
          #:name "The install does not go on")
        (assert-true (contains? (cdr run) "Use a bigger disk")
          #:name "It says what the target leaves for the system")
        (assert-true (contains? (cdr run) "Nothing has been written")
          #:name "And that nothing has been written")))

    (test "A Payload With No Kernel Is Refused After The Disk, By The Proof"
      (let ((run (refused-run "no-kernel" 'uefi)))
        (assert-true (not (zero? (car run)))
          #:name "The install does not call itself finished")
        (assert-true (contains? (cdr run) "MISSING: a kernel in /boot")
          #:name "It names the thing a booting machine needs")))

    (test "A Password That Was Never Written Is Refused By The Proof"
      ;; Void's `chage' PAM stack is `pam_permit' and `chpasswd' walks it unless
      ;; it is told the crypt method: the account keeps the locked hash the image
      ;; built it with, and every prompt refuses every password.
      (let ((run (refused-run "no-password" 'uefi)))
        (assert-true (not (zero? (car run)))
          #:name "The install does not call itself finished")
        (assert-true (contains? (cdr run) "MISSING: a password on that account")
          #:name "It names the account with no password")))

    (test "A Rule Nobody Can Use Is Refused By The Proof"
      ;; The install forgives a `usermod -aG' that fails, so the rule can be in
      ;; place while the account is not in wheel - which is the "not in the
      ;; sudoers file" a person meets at their first sudo.
      (let ((run (install-result 'uefi #:case-name "no-wheel")))
        (assert-true (not (zero? (car run)))
          #:name "The install does not call itself finished")
        (assert-true (contains? (cdr run)
                                "MISSING: the sudo rule the administration answer asked for")
          #:name "It names the right that was promised and not given")))))

;; ===========================================
;; The suite
;; ===========================================

(define (canned-capture table)
  "Return a capture procedure that answers @var{table}'s argv and nothing else."
  (lambda (argv . rest)
    (let ((entry (assoc argv table)))
      (if entry (cons 0 (cdr entry)) (cons 0 "")))))

(define (safety-suite)
  (suite "A disk the medium is using is refused"
    (test "The Disk The Medium Runs From Is Not A Target"
      ;; Erasing it would take the installer with it, mid-write.
      (parameterize ((installer-capture
                      (canned-capture
                       '((("findmnt" "-no" "SOURCE" "/") . "/dev/vda1\n")
                         (("lsblk" "-dpno" "NAME" "/dev/vda1") . "/dev/vda\n")))))
        (assert-true (installer-target-disk? "/dev/vda")
          #:name "A disk the root partition sits on is refused")))

    (test "Another Disk Is A Target"
      (parameterize ((installer-capture
                      (canned-capture
                       '((("findmnt" "-no" "SOURCE" "/") . "/dev/vda1\n")
                         (("lsblk" "-dpno" "NAME" "/dev/vda1") . "/dev/vda\n")))))
        (assert-true (not (installer-target-disk? "/dev/sda"))
          #:name "A disk the medium does not run from is offered")))

    (test "A Partition Of The Medium Is Refused Too"
      (parameterize ((installer-capture
                      (canned-capture
                       '((("lsblk" "-no" "PKNAME" "/dev/vda2") . "vda\n")
                         (("findmnt" "-no" "SOURCE" "/") . "/dev/vda1\n")
                         (("lsblk" "-dpno" "NAME" "/dev/vda1") . "/dev/vda\n")))))
        (assert-true (installer-medium-partition? "/dev/vda2")
          #:name "A partition whose parent is the medium's disk is refused")))))

(define (lock-suite)
  (suite "One wizard at a time"
    (test "The Lock Is A File Whose Pid Is Asked About"
      (let ((lock (format #f "/tmp/heks-lock-~a" (getpid))))
        (catch #t (lambda () (delete-file lock)) (lambda (key . args) #f))
        (parameterize ((installer-lock lock))
          (assert-true (installer-take-lock!)
            #:name "The first wizard takes it")
          (assert-true (not (installer-take-lock!))
            #:name "A second wizard is refused while the first holds it")
          (delete-file lock)
          (call-with-output-file lock
                                 (lambda (port) (display "999999\n" port)))
          (assert-true (installer-take-lock!)
            #:name "A lock left by a process the kernel no longer has is taken over"))
        (catch #t (lambda () (delete-file lock)) (lambda (key . args) #f))))))

(define (teardown-suite)
  (suite "The Install Lets Go Of Its Disk"
    (test "The Processes Running Inside The Target Are The Ones Found"
      ;; The stores are daemons, and in the installer's chroot they are started
      ;; by `heks-setup': they serve the rootfs inside the target and outlive the
      ;; phase that started them, so the target is still busy when the install is
      ;; finished - `umount' answers `target is busy' and `cryptsetup close'
      ;; answers `Device cryptroot is still in use'.  The kernel is what says
      ;; where a process runs: /proc/<pid>/root is the target's own inode for a
      ;; process inside it and another one for a process outside.
      (let* ((base (format #f "/tmp/heks-proc-~a" (getpid)))
             (target (format #f "~a/target" base))
             (other (format #f "~a/other" base))
             (proc (format #f "~a/proc" base)))
        (system* "rm" "-rf" base)
        (mkdir base)
        (mkdir target)
        (mkdir other)
        (mkdir proc)
        (mkdir (format #f "~a/4321" proc))
        (symlink target (format #f "~a/4321/root" proc))
        (mkdir (format #f "~a/8765" proc))
        (symlink other (format #f "~a/8765/root" proc))
        ;; A pid directory whose root the kernel no longer shows: the process is
        ;; gone between the scan and the question, and a gone process is nothing
        ;; to stop.
        (mkdir (format #f "~a/9999" proc))
        (call-with-output-file (format #f "~a/meminfo" proc)
                               (lambda (port) (display "MemTotal: 0 kB\n" port)))
        (parameterize ((installer-target target)
                       (installer-proc-directory proc))
          (assert-equal #:expect '(4321)
            #:got (installer-target-processes)
            #:name "The process inside the target is found, and the one outside it is not"))
        (system* "rm" "-rf" base)))

    (test "A Process That Will Not Go Is Waited For Without A Stack Trace"
      ;; The wait between SIGTERM and SIGKILL was `(sleep 0.1)', and Guile's
      ;; `sleep' takes an exact integer: the install died in the last phase with
      ;; "wrong-type-arg ... (exact integer 0.1)" as soon as something was still
      ;; running in the target - which is every install that started a store's
      ;; daemon there.  The fake installs never saw it: nothing runs in their
      ;; target, so the wait was never reached.
      (let* ((base (format #f "/tmp/heks-proc-wait-~a" (getpid)))
             (target (format #f "~a/target" base))
             (proc (format #f "~a/proc" base))
             (child (waiting-child)))
        (system* "rm" "-rf" base)
        (mkdir base)
        (mkdir target)
        (mkdir proc)
        (mkdir (format #f "~a/~a" proc child))
        (symlink target (format #f "~a/~a/root" proc child))
        (parameterize ((installer-target target)
                       (installer-proc-directory proc))
          (assert-equal #:expect (list child)
            #:got (installer-stop-target-processes)
            #:name "The process in the target is asked to stop and waited for")
          (assert-true (not (installer-process-alive? child))
            #:name "And it is gone before the install unmounts anything"))
        (system* "rm" "-rf" base)))))

(define (waiting-child)
  "Return the pid of a process that waits, for the case that stops one.

The process is `sleep' in the background of a shell that exits, so nothing has
to collect it and the case owns no zombie: what the installer is asked about is a
process the kernel still has."
  (let* ((port (open-pipe* OPEN_READ "sh" "-c"
                           "sleep 30 >/dev/null 2>&1 & echo $!"))
         (text (get-string-all port)))
    (close-pipe port)
    (string->number (string-trim-both text))))

(define (regular-files dir)
  "Return every file under @var{dir}, as paths.

A symbolic link that points nowhere is skipped rather than raising: the
target's @file{etc/localtime} is one until the machine it belongs to boots, and
this walks a tree an install wrote, not a machine that has to resolve it."
  (let ((names (false-if-exception
                (scandir dir
                         (lambda (name)
                           (not (member name '("." ".."))))))))
    (if (pair? names)
      (append-map (lambda (name)
                    (let* ((path (format #f "~a/~a" dir name))
                           (type (false-if-exception (stat:type (stat path)))))
                      (cond
                        [(eq? type 'directory) (regular-files path)]
                        [(eq? type 'regular) (list path)]
                        [else '()])))
                  names)
      '())))

(define (secret-suite)
  (suite "The passphrase travels on standard input, never through a file"
    (test "The Runner Gives The Command Its Input"
      ;; The disk phase hands cryptsetup the passphrase on its standard input.
      ;; The runner is where that happens, so what it passes on is the thing
      ;; worth asserting: the words of the command, and the secret beside them.
      (let ((seen '()))
        (parameterize ((installer-command
                        (lambda (argv . rest)
                          (set! seen (cons argv rest))
                          0)))
          (installer-run-command
           (list "cryptsetup" "luksFormat" "--key-file" "-" "/dev/vda3")
           #:input "secret1secret1"))
        (assert-equal #:expect
          (list (list "cryptsetup" "luksFormat" "--key-file" "-"
                      "/dev/vda3")
                #:input "secret1secret1")
          #:got seen
          #:name "The command is the argument vector and the passphrase is its input")))

    (test "A Row With No Secret Is Still Run With One Argument"
      ;; The runner is a parameter a spec replaces with a stub, and every stub
      ;; in this file took one argument: the keyword is passed on only when
      ;; there is an input to pass.
      (parameterize ((installer-command (lambda (argv) (length argv))))
        (assert-equal #:expect 2
          #:got (installer-run-command (list "mkfs.btrfs" "/dev/vda3"))
          #:name "A one-argument runner is asked with one argument")))

    (test "The Passphrase Is Not In The Plan"
      ;; Whatever the runner does with it, the plan is a list of argument
      ;; vectors a person can read out loud, and the passphrase is not in it.
      (let ((text (plan-text (installer-mount-commands 'uefi))))
        (assert-true (not (contains? text "heks-key"))
          #:name "No row names a key file")
        (assert-true (not (contains? text "shred"))
          #:name "And nothing is left to shred")))))

(define (wizard-dir)
  "Return the scratch directory the answered wizard wrote into."
  (scratch-of 'uefi #:case-name "wizard" #:offline? #t))

(define (wizard-existing-dir)
  "Return the scratch directory the existing-partitions wizard wrote into."
  (scratch-of 'uefi #:layout "existing" #:case-name "wizard-existing"
              #:offline? #t))

(define (wizard-file path)
  "Return what @var{path} holds inside the answered wizard's target."
  (call-with-input-file (format #f "~a/target/~a" (wizard-dir) path)
                        get-string-all))

(define (box-wizard-dir)
  "Return the scratch directory the wizard answered on boxes wrote into."
  (scratch-of 'uefi #:case-name "wizard-box" #:offline? #t))

(define (box-wizard-calls)
  "Return the argument vectors the mock @command{dialog} was asked for, in order.

One call per line, its words separated by a record separator, and a newline
inside a word written as @code{\\001} - a prompt is a sentence with newlines in
it, and a word split at its newlines is not the word @command{dialog} was given.
  "
  (let* ((path (format #f "~a/dialog-calls" (box-wizard-dir)))
         (text (if (file-exists? path)
                 (call-with-input-file path get-string-all)
                 "")))
    (map (lambda (line)
           (remove string-null? (string-split line #\x1e)))
         (remove string-null? (string-split text #\newline)))))

(define (dialog-widget call)
  "Return the widget @var{call} asks @command{dialog} for, or @code{#f}."
  (find (lambda (word)
          (member word '("--msgbox" "--infobox" "--yesno" "--menu"
                         "--inputbox" "--passwordbox" "--checklist"
                         "--tailboxbg")))
        call))

(define (box-wizard-file path)
  "Return what @var{path} holds inside the box wizard's installed system."
  (call-with-input-file (format #f "~a/target/~a" (box-wizard-dir) path)
                        get-string-all))

(define (box-wizard-suite)
  (suite "The wizard, answered in boxes"
    (test "Every Box The Wizard Draws Is Drawn Where The Person Reads It"
      ;; `dialog' draws its box on stdout and only `--stdout' moves the box to
      ;; stderr, which is the terminal: the answer is captured from stdout, so a
      ;; box without it is drawn into the pipe and the screen keeps the box
      ;; before it.  The login question did exactly that - the wizard looked
      ;; frozen after root's password, and Enter answered a question nobody saw.
      ;; The window that follows the record is the one box that is not a
      ;; question: it is forked with the terminal's own standard output, so it
      ;; is drawn where it is looked at without being told to.
      (let ((asks (remove (lambda (call)
                            (equal? "--tailboxbg" (dialog-widget call)))
                          (box-wizard-calls))))
        (assert-true (> (length asks) 10)
          #:name "the wizard asked its questions on boxes")
        (assert-equal #:expect 0
          #:got (length (remove (lambda (call)
                                  (and (member "--stdout" call) #t))
                                asks))
          #:name "and every one of them carries --stdout, so it is on the screen"))
      (let ((login (find (lambda (call) (and (member "--yesno" call) #t))
                         (box-wizard-calls))))
        (assert-true (not (eq? #f login))
          #:name "the login without a password is asked as a box")
        (assert-equal #:expect "The login"
          #:got (and login (cadr (member "--title" login)))
          #:name "under the title of its step")
        (assert-true (and login (member "--defaultno" login) #t)
          #:name "with no for the careful answer")))

    (test "The Answers A Box Gives Are The Answers The Wizard Keeps"
      ;; The answer to a yes/no box is the exit status, which is a number, and a
      ;; number is not a boolean: a no that came back as 1 was stored as yes.
      (let ((run (install-result 'uefi #:case-name "wizard-box" #:offline? #t)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "the wizard runs from the first box to the last")
        (assert-equal #:expect ""
          #:got (box-wizard-file "etc/heks-linux/autologin")
          #:name "the login answered no on a box is no")
        (assert-equal #:expect #f
          #:got (contains? (cdr run) "poweroff")
          #:name "and the last box answered no does not power the machine off")))

    (test "The Other Answers Are The Same Ones The Plain Screens Take"
      (assert-equal #:expect "box\n"
        #:got (box-wizard-file "etc/hostname")
        #:name "The hostname")
      (assert-true (contains? (box-wizard-file "etc/rc.conf") "KEYMAP=es")
        #:name "The console's keymap"))))

(define (wizard-suite)
  (suite "The wizard, answered on the plain screens"
    (test "The Questions Are Asked And The Disk Is Written"
      ;; The spec's other runs call the phases with the answers already set.
      ;; This one calls `main' and types the answers: the screens, the counts,
      ;; the passphrase, the pickers and the last screen are the program's.
      (let ((run (install-result 'uefi #:case-name "wizard" #:offline? #t)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The wizard runs from the first screen to the last")
        (for-each (lambda (line)
                    (assert-true (contains? (cdr run) line)
                      #:name (format #f "The record says ~s" line)))
                  '("the language: en_US"
                    "the firmware: uefi"
                    "the layout: luks-btrfs"
                    "the target is /dev/vda"
                    "the swap file: 4 GiB"
                    "the clock: Europe/Madrid"
                    "the keyboard: es"
                    "administration for joe: yes"))))

    (test "A Screen's Title Counts Steps And Never Past The Last One"
      ;; The titles counted calls, not steps: the layout shaved the total and
      ;; the second box of a password, a picker's search box and a question
      ;; asked again still walked past it, which read as "User (18/16)".
      (let* ((output (cdr (install-result 'uefi #:case-name "wizard"
                                          #:offline? #t)))
             (past (fold-matches "([0-9]+)/([0-9]+)" output '()
                                 (lambda (match acc)
                                   (if (> (string->number
                                           (match:substring match 1))
                                          (string->number
                                           (match:substring match 2)))
                                     (cons (match:substring match 0) acc)
                                     acc)))))
        (assert-equal #:expect '() #:got past
          #:name "no screen says it is further along than the wizard is")
        (assert-true (contains? output "Where should it live? (6/19)")
          #:name "the disk is the sixth of the wizard's steps")
        (assert-true (contains? output "Erase vda (6/19)")
          #:name "and confirming it is the same step, not a new one")
        (assert-true (contains? output "The plan (19/19)")
          #:name "the last screen says it is the last screen")))

    (test "The Plan Screen Changes One Answer And Comes Back"
      ;; Answering fifteen questions and finding the clock wrong used to mean
      ;; answering them again: the plan's "change" row went back to the first
      ;; screen.  The plan is a menu of the answers now, and choosing one asks
      ;; that question and returns here.
      (let* ((dir (scratch-of 'uefi #:case-name "wizard-change" #:offline? #t))
             (output (call-with-input-file (format #f "~a/output" dir)
                                           get-string-all))
             (count (lambda (needle)
                      (let loop ((start 0) (n 0))
                        (let ((at (string-contains output needle start)))
                          (if at
                            (loop (+ at (string-length needle)) (+ n 1))
                            n))))))
        (assert-equal #:expect "0"
          #:got (string-trim-both
                 (call-with-input-file (format #f "~a/status" dir)
                                       get-string-all))
          #:name "The wizard runs to the end with the answer changed")
        (assert-equal #:expect 2
          #:got (count "The plan (19/19)")
          #:name "The plan screen is shown before and after the change")
        (assert-true (contains? output "clock) Timezone: Europe/Madrid")
          #:name "Its rows are the answers, each with what it holds now")
        (assert-equal #:expect 2
          #:got (count "The keyboard (11/19)")
          #:name "The answer chosen is asked again")
        (assert-equal #:expect 1
          #:got (count "The clock (10/19)")
          #:name "And the ones nobody changed are not asked a second time")
        (assert-true (contains?
                      (call-with-input-file (format #f "~a/target/etc/rc.conf" dir)
                                            get-string-all)
                      "KEYMAP=fr")
          #:name "The answer the second time round is the one the disk gets")))

    (test "The Answers Are The Ones The Person Typed"
      (assert-equal #:expect "box\n"
        #:got (wizard-file "etc/hostname")
        #:name "The hostname")
      (assert-equal #:expect "LANG=en_US.UTF-8\n"
        #:got (wizard-file "etc/locale.conf")
        #:name "The language")
      (assert-true (contains? (wizard-file "etc/rc.conf") "KEYMAP=es")
        #:name "The console's keymap")
      (assert-true (contains?
                    (wizard-file
                     "home/joe/.config/heks-linux/local-settings.scm")
                    "(heks-linux-timezone \"Europe/Madrid\")")
        #:name "The clock the desktop will read"))

    (test "No Passphrase Is Written To A Filesystem"
      ;; The wizard keeps the passphrase in its own state and hands it to
      ;; cryptsetup on standard input, so there is no file a later install, a
      ;; crash or the next person at the machine can read it out of.
      (let* ((target (format #f "~a/target" (wizard-dir)))
             (holders (filter-map
                       (lambda (path)
                         (and (contains? (call-with-input-file path get-string-all)
                                         "secret1secret1")
                           path))
                       (regular-files target))))
        (assert-equal #:expect '()
          #:got holders
          #:name "Nothing the wizard wrote into the target holds the passphrase")
        (assert-equal #:expect #f
          #:got (file-exists? (format #f "~a/key" (wizard-dir)))
          #:name "And there is no key file beside the install")))

    (test "The Runner Hands The Passphrase Over On Standard Input"
      ;; The plan's cryptsetup rows name `--key-file -', and the disk phase is
      ;; what gives them something on that input: the runner is asked with an
      ;; input, and the rows that need one are the ones the predicate names.
      (assert-true (installer-secret-row?
                    (list "cryptsetup" "luksFormat" "--key-file" "-" "/dev/vda3"))
        #:name "A cryptsetup row that names `--key-file -' is a secret row")
      (assert-false (installer-secret-row?
                     (list "mkfs.btrfs" "-f" "/dev/vda3"))
        #:name "A row that formats a filesystem is not")
      (assert-false (installer-secret-row?
                     (list "cryptsetup" "luksUUID" "/dev/vda3"))
        #:name "And neither is a cryptsetup row that reads no key"))

    (test "The Lock The Wizard Took Is Released When It Ends"
      (assert-equal #:expect #f
        #:got (file-exists?
               (format #f "~a/heks-install.lock" (wizard-dir)))
        #:name "A second wizard is not refused by a lock nobody holds"))

    (test "The Existing-Partitions Wizard Mounts What It Is Given"
      ;; The other half of the layout screen: no disk, no table, no filesystem -
      ;; three partitions the person made, mounted in the order that works.
      (let* ((run (install-result 'uefi #:layout "existing"
                                  #:case-name "wizard-existing" #:offline? #t))
             (output (cdr run))
             (fstab (call-with-input-file
                     (format #f "~a/target/etc/fstab" (wizard-existing-dir))
                     get-string-all)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The existing-partitions wizard finishes")
        (assert-true (contains?
                      output
                      "the partitions: / on /dev/vda3, /boot on /dev/vda2, ESP on /dev/vda1")
          #:name "The three answers are the partitions it mounts")
        (assert-true (contains? output "mount /dev/vda3 ")
          #:name "The root partition is the one mounted on the target")
        (assert-equal #:expect #f
          #:got (contains? output "parted")
          #:name "It writes no partition table")
        (assert-equal #:expect #f
          #:got (contains? output "mkfs")
          #:name "And formats nothing")
        (assert-true (contains?
                      fstab
                      "UUID=5555-root  /  btrfs  compress=zstd,noatime  0 1")
          #:name "fstab mounts the root as the filesystem it already carries")
        (assert-true (contains? fstab "UUID=1111-boot  /boot  ext4")
          #:name "The boot partition follows")
        (assert-true (contains? fstab "UUID=2222-esp  /boot/efi  vfat")
          #:name "And the ESP inside it")))))

(define (spec)
  ;; The installs run once, before any suite reads what they left.
  (run-the-installs!)
  (veritas-run
    (suite "The installer"
      (boot-suite)
      (layout-suite)
      (mount-suite)
      (plan-suite)
      (test "The Plan Screen's Rows Are The Answers" (plan-rows-case))
      (extras-suite)
      (candidates-suite)
      (network-suite)
      (translation-suite)
      (launcher-suite)
      (run-suite)
      (guest-suite)
      (wizard-suite)
      (box-wizard-suite)
      (safety-suite)
      (lock-suite)
      (teardown-suite)
      (secret-suite)
      (offline-suite)
      (refusal-suite))))
