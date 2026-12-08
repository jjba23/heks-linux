;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux installer).
;;
;; The installer is two things at once: a plan - which partitions, which
;; filesystems, which lines fstab and the kernel command line get - and one
;; shell script that carries the plan out.  The plan is checked as data here.
;; The script is checked as text, for the things a reader of it has to be able
;; to trust: that it cannot erase the medium it is running from, that the
;; passphrase never lands on a command line, that UEFI is the path it takes
;; first, and that it parses with the shell that will run it.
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
  #:use-module (heks-linux grub)
  #:use-module (heks-linux image)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux virtual-machine)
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

(define (script)
  "Return the rendered @file{heks-install}."
  (installer-script))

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

(define (count-with text needle)
  "Return how many lines of @var{text} contain @var{needle}."
  (count (lambda (line) (contains? line needle))
         (string-split text #\newline)))

(define (shell-function name)
  "Return the shell function @var{name} of the rendered script, or @code{#f}.

The script is prose and shell in one string, so a question about one function
reads that function rather than the two thousand lines around it: another
question may open with the same words."
  (let* ((text (script))
         (start (string-contains text (string-append "\n" name "() {"))))
    (and start
      (let ((end (string-contains text "\n}\n" start)))
        (and end (substring text start (+ end 3)))))))

;; --- the catalogues ---------------------------------------------------------
;;
;; The wizard's prose and the desktop's are two surfaces of one domain: `$"..."`
;; in the shell the installer renders, and `G_` in the modules the session
;; renders.  `po/heks-linux.pot` is the list of both, and a po is a language's
;; answer to it.  These read those files the way gettext writes them.

(define (read-text path)
  "Return the whole of @var{path} as one string."
  (call-with-input-file path get-string-all))

(define (po-unescape text)
  "Return @var{text}, a po string's body, with its escapes resolved."
  (let loop ((chars (string->list text)) (out '()))
    (cond [(null? chars) (list->string (reverse out))]
          [(and (char=? (car chars) #\\) (pair? (cdr chars)))
           (loop (cddr chars)
                 (cons (case (cadr chars)
                         [(#\n) #\newline]
                         [(#\t) #\tab]
                         [else (cadr chars)])
                       out))]
          [else (loop (cdr chars) (cons (car chars) out))])))

(define (po-entries path)
  "Return the @code{(msgid . msgstr)} pairs of the po or pot at @var{path}."
  (let loop ((lines (string-split (read-text path) #\newline))
             (msgid #f) (msgstr '()) (field 'id) (out '()))
    (define (body line prefix)
      (po-unescape (substring line (string-length prefix)
                              (1- (string-length line)))))
    (define (finish)
      (if msgid (cons (cons msgid (string-concatenate (reverse msgstr))) out) out))
    (cond
      [(null? lines) (reverse (finish))]
      [(or (string-null? (car lines)) (string-prefix? "#" (car lines)))
       (loop (cdr lines) msgid msgstr field out)]
      [(string-prefix? "msgid \"" (car lines))
       (loop (cdr lines) (body (car lines) "msgid \"") '() 'id (finish))]
      [(string-prefix? "msgstr \"" (car lines))
       (loop (cdr lines) msgid (list (body (car lines) "msgstr \"")) 'str out)]
      [(string-prefix? "\"" (car lines))
       (let ((piece (body (car lines) "\"")))
         (if (eq? field 'id)
           (loop (cdr lines) (string-append msgid piece) msgstr field out)
           (loop (cdr lines) msgid (cons piece msgstr) field out)))]
      [else (loop (cdr lines) msgid msgstr field out)])))

(define (po-msgids path)
  "Return the msgids the po or pot at @var{path} names, in its own order."
  (map car (po-entries path)))

(define (pot-msgids)
  "Return every msgid the catalogue template names."
  (po-msgids "po/heks-linux.pot"))

(define (comment-line? text start)
  "Return @code{#t} when the line @var{start} sits on opens with @code{#}."
  (let* ((line-start (or (string-rindex text #\newline 0 start) -1))
         (lead (string-trim (substring text (1+ line-start) start)
                            char-whitespace?)))
    (string-prefix? "#" lead)))

(define (wizard-msgids)
  "Return every string the wizard draws, as its script writes it.

bash hands gettext the text between the quotes as written, so a `\\n' in the
literal stays two characters and a real newline stays one.  A hit inside a shell
comment is not a screen and the template is not expected to carry it."
  (let* ((text (script))
         (pattern (make-regexp "[$]\"([^\"]*)\""))
         (hits (list-matches pattern text)))
    (delete-duplicates
     (filter-map (lambda (match)
                   (and (not (comment-line? text (match:start match)))
                     (match:substring match 1)))
                 hits)
     string=?)))

(define (source-files)
  "Return every Scheme file under @file{src/heks-linux}."
  (define (walk dir)
    (append-map (lambda (name)
                  (let ((path (format #f "~a/~a" dir name)))
                    (cond [(file-is-directory? path) (walk path)]
                          [(string-suffix? ".scm" path) (list path)]
                          [else '()])))
                (scandir dir
                         (lambda (name) (not (member name '("." "..")))))))
  (walk "src/heks-linux"))

(define (desktop-msgids)
  "Return every string the desktop translates with @code{G_}, in source order."
  (delete-duplicates
   (append-map (lambda (file)
                 (filter-map (lambda (match) (match:substring match 1))
                             (list-matches (make-regexp "\\(G_ \"([^\"\\\\]*)\"\\)")
                                           (read-text file))))
               (source-files))
   string=?))

(define (untranslated path)
  "Return the msgids the po at @var{path} leaves without a translation."
  (map car (filter (lambda (entry) (string-null? (string-trim (cdr entry))))
                   (po-entries path))))

(define (placeholders text)
  "Return the placeholders of @var{text}, sorted: what a translation must keep."
  (let ((pattern (make-regexp (string-append "\\$\\{[^}]*\\}|\\$[A-Za-z_][A-Za-z0-9_]*"
                                             "|%[a-zA-Z]|\\\\n"))))
    (sort (map match:substring (list-matches pattern text)) string<?)))

(define (placeholder-mismatches path)
  "Return the entries of the po at @var{path} whose placeholders moved."
  (filter-map (lambda (entry)
                (let ((want (placeholders (car entry)))
                      (got (placeholders (cdr entry))))
                  (and (not (string-null? (string-trim (cdr entry))))
                    (not (equal? want got))
                    (format #f "~a: ~a -> ~a" (car entry)
                            (string-join want " ") (string-join got " ")))))
              (po-entries path)))

(define (mkpart-lines mode)
  "Return the @code{parted} lines that create a partition of @var{mode}'s disk."
  (filter (lambda (line) (contains? line "mkpart"))
          (installer-mount-commands mode)))

(define (last-mkpart mode)
  "Return the @code{parted} line that creates @var{mode}'s last partition."
  (let ((lines (mkpart-lines mode)))
    (list-ref lines (- (length lines) 1))))

;; --- the fake disk ----------------------------------------------------------
;;
;; Everything above reads the rendered strings.  What follows *runs* them:
;; `test/installer/fake-disk.sh' sources the rendered script with the disk tools
;; stubbed and a directory standing in for each device, sets the answers a person
;; would have typed, and calls the phases.  The failures a real disk gives - a
;; partition the kernel has not been told about, a mountpoint hidden under the
;; mount above it - are failures here, without root and without a disk.
;;
;; Each mode gets a directory of its own, and the install runs once per mode:
;; `install-result' remembers the answer, so the cases can ask what happened
;; without installing a second time.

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
                     (offline? #f) (case-name ""))
  "Return the directory a fake install of @var{mode} writes everything in.

The answers that change what the install does - who administers the machine,
which layout it writes, and how much swap it makes - get a directory of their
own: those answers run different commands, and a case about one of them must not
read the tree another left behind."
  (format #f "/tmp/heks-installer-~a-~a~a~a~a~a~a" (getpid) mode
          (if (string=? layout "luks-btrfs") "" (string-append "-" layout))
          (if (string=? admin "yes") "" (string-append "-" admin))
          (if (string=? swap "4") "" (string-append "-swap" swap))
          (if offline? "-offline" "")
          (if (string=? case-name "") "" (string-append "-" case-name))))

;; Every fake install this file needs: its name, its firmware, and its answers.
;;
;; One list, because the installs run in one child process (see
;; `run-the-installs!'): a name here is a directory under /tmp and a line in that
;; child's script.  The faults at the end - a payload that cannot be read, a disk
;; somebody has mounted, a target that is too small, a payload with no kernel, a
;; password that is never written - are the runs that must *not* install.
(define install-cases
  (list (list "uefi" 'uefi)
        (list "mbr" 'mbr)
        (list "uefi-btrfs" 'uefi #:layout "btrfs")
        (list "uefi-existing" 'uefi #:layout "existing")
        (list "mbr-existing" 'mbr #:layout "existing")
        (list "mbr-admin-no" 'mbr #:admin "no")
        (list "uefi-swap0" 'uefi #:swap "0")
        (list "uefi-offline" 'uefi #:offline? #t)
        (list "broken-payload" 'uefi #:case-name "broken-payload"
              #:payload-broken? #t)
        (list "busy-disk" 'uefi #:case-name "busy-disk" #:mounted "/mnt/backup")
        (list "small-disk" 'uefi #:case-name "small-disk"
              #:disk-size 4294967296)
        (list "no-kernel" 'uefi #:case-name "no-kernel" #:no-kernel? #t)
        (list "no-password" 'uefi #:case-name "no-password"
              #:no-password? #t)
        (list "no-wheel" 'uefi #:case-name "no-wheel" #:no-wheel? #t)))

(define* (prepare-install mode
                          #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                          (offline? #f) (case-name "")
                          (payload-broken? #f) (no-kernel? #f) (no-password? #f)
                          (no-wheel? #f) (mounted #f) (disk-size #f))
  "Write @var{mode}'s fake install into its own directory, and return the command
that runs it, as a list of words.

Nothing here forks: rendering a script and writing an answers file is what the
test process can do on its own, and the run is one child of the whole file (see
`run-the-installs!')."
  (let* ((dir (scratch-of mode #:admin admin #:layout layout #:swap swap
                          #:offline? offline? #:case-name case-name))
         (script (format #f "~a/heks-install" dir))
         (answers (format #f "~a/answers" dir)))
    ;; A scratch directory left by an earlier run - of this process or of one
    ;; whose pid this one has been given - is a fake disk with partitions
    ;; already on it and a target tree half written.  The run starts from
    ;; nothing every time, which is also what a real medium does.
    (system* "rm" "-rf" dir)
    (false-if-exception (mkdir dir))
    (call-with-output-file script
                           (lambda (port)
                             (parameterize ((installer-target
                                             (format #f "~a/target" dir))
                                            (installer-log
                                             (format #f "~a/heks-install.log" dir))
                                            (installer-lock
                                             (format #f "~a/heks-install.lock" dir))
                                            (installer-payload-dir
                                             (format #f "~a/payload" dir)))
                               (display (installer-script) port))))
    ;; A blank line per screen that only says something and waits for a key: the
    ;; run enters at the phases, so no question consumes these.
    (call-with-output-file answers
                           (lambda (port) (display "\n\n\n" port)))
    (cons dir
          (list "env"
                (format #f "FAKE_ADMIN=~a" admin)
                (format #f "FAKE_LAYOUT=~a" layout)
                (format #f "FAKE_SWAP=~a" swap)
                (format #f "FAKE_OFFLINE=~a" (if offline? "1" "0"))
                (format #f "FAKE_PAYLOAD_BROKEN=~a" (if payload-broken? "1" "0"))
                (format #f "FAKE_NO_KERNEL=~a" (if no-kernel? "1" "0"))
                (format #f "FAKE_NO_PASSWORD=~a" (if no-password? "1" "0"))
                (format #f "FAKE_NO_WHEEL=~a" (if no-wheel? "1" "0"))
                (format #f "FAKE_MOUNTED=~a" (or mounted ""))
                (format #f "FAKE_SIZE=~a"
                        (if disk-size (number->string disk-size) ""))
                (find-bash) "test/installer/fake-disk.sh"
                script (symbol->string mode) dir answers))))

(define (quoted word)
  "Return WORD as one shell word: single-quoted, with its own quotes escaped."
  (format #f "'~a'" (string-join (string-split word #\') "'\\''")))

(define (run-the-installs!)
  "Run every fake install of `install-cases' in ONE child process.

The runner runs the test files concurrently in fibers, and a fork from a fiber
blocks the scheduler the other fibers are on: an install forked per case is a
suite that occasionally waits on itself - `primitive-fork while multiple threads
are running' in the log, and a file that never finishes.  So the preparation is
Scheme, the running is one shell script, and what each case leaves behind is two
files: the exit status and everything the run printed."
  (let* ((prepared (map (lambda (case)
                          ;; A case is (NAME MODE ANSWER ...): the name is the
                          ;; directory and the line, the rest is what the run is.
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
    ;; `system*' blocks this process until the child is done, and nothing else is
    ;; running yet: the suites start after this returns.
    (unless (zero? (system* (find-bash) driver))
      (format (current-error-port)
              "~%heks-installer: the batch of fake installs did not finish~%"))))

(define* (install-result mode
                         #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                         (offline? #f) (case-name "")
                         (payload-broken? #f) (no-kernel? #f) (no-password? #f)
                         (mounted #f) (disk-size #f))
  "Return @var{mode}'s install run for these answers, as @code{(STATUS . OUTPUT)}.

The run itself happened in `run-the-installs!', before the suites: this reads
what it left behind, which is why a case can ask for the same run twice."
  (let ((dir (scratch-of mode #:admin admin #:layout layout #:swap swap
                         #:offline? offline? #:case-name case-name)))
    (cons (string->number
           (string-trim-both
            (call-with-input-file (format #f "~a/status" dir) get-string-all)))
          (call-with-input-file (format #f "~a/output" dir) get-string-all))))

(define (firmware-entries-of mode)
  "Return the firmware entries the fake machine would keep after MODE's install.

The harness writes them beside the disk it pretends to have, which is the only
place a spec can ask what the machine would boot from."
  (let ((path (format #f "~a/efi-entries" (scratch-of mode))))
    (if (file-exists? path)
      (call-with-input-file path get-string-all)
      "")))

(define* (refused-run case-name mode #:key (mounted #f) (disk-size #f))
  "Return @code{(STATUS . OUTPUT)} of CASE-NAME's run, which must not reach the disk."
  (install-result mode #:case-name case-name
                  #:payload-broken? (string=? case-name "broken-payload")
                  #:no-kernel? (string=? case-name "no-kernel")
                  #:no-password? (string=? case-name "no-password")
                  #:mounted mounted #:disk-size disk-size))

(define* (exit-status mode #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                      (offline? #f))
  "Return the exit status of @var{mode}'s fake install."
  (car (install-result mode #:admin admin #:layout layout #:swap swap
                       #:offline? offline?)))

(define* (output-of mode #:key (admin "yes") (layout "luks-btrfs") (swap "4")
                    (offline? #f))
  "Return everything @var{mode}'s fake install printed."
  (cdr (install-result mode #:admin admin #:layout layout #:swap swap
                       #:offline? offline?)))

(define* (line-position mode needle #:key (admin "yes") (layout "luks-btrfs") (swap "4"))
  "Return the position of the first line of @var{mode}'s run holding @var{needle}.

This is how a case says what was done in what order: where the boot partition was
mounted, against where the ESP inside it was, against where GRUB ran."
  (list-index (lambda (line) (contains? line needle))
              (string-split (output-of mode #:admin admin #:layout layout
                                       #:swap swap)
                            #\newline)))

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

(define* (installed-link mode path #:key (admin "yes") (layout "luks-btrfs") (swap "4"))
  "Return where @var{path} points inside @var{mode}'s installed system."
  (readlink (format #f "~a/target/~a"
                    (scratch-of mode #:admin admin #:layout layout #:swap swap)
                    path)))

(define* (installed-perms mode path #:key (admin "yes") (layout "luks-btrfs") (swap "4"))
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
  (list-index (lambda (step) (contains? step needle))
              (installer-mount-commands mode #:encrypted? encrypted?)))

(define (uefi-uuids)
  "Return the identifiers a UEFI install collects, as the script's alist."
  '((esp . "1111-2222") (boot . "aaaa-boot") (luks . "bbbb-luks")
    (root . "cccc-root")))

(define (mbr-uuids)
  "Return the identifiers an MBR install collects."
  '((boot . "aaaa-boot") (luks . "bbbb-luks") (root . "cccc-root")))

(define (boot-suite)
  (suite "The boot mode: UEFI first, MBR second"
    (test "UEFI Is The Mode The Installer Offers First"
      ;; The desktop meets modern firmware, so the default is the one that
      ;; needs an EFI System Partition, a GPT label and GRUB's EFI target.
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
      (assert-equal #:expect '(("@" "/") ("@home" "/home") ("@snapshots" "/.snapshots"))
        #:got (installer-subvolumes)
        #:name "Root, home and snapshots are the three subvolumes"))))

(define (layout-suite)
  (suite "The layouts: one disk, or the partitions a person made"
    (test "Three Guided Layouts, In One List"
      ;; The first is the layout this desktop is built around; the second is the
      ;; same disk without the container; the third is the one a person who has
      ;; already run fdisk, cfdisk and mkfs wants.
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
      ;; The partitions, their sizes and the subvolumes are the same plan: only
      ;; the root's encryption changes, and everything after the filesystem is
      ;; one list.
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
      ;; A wizard that still ran cryptsetup on a disk nobody asked to encrypt
      ;; would ask for a passphrase for a machine with no secret in it.
      (let ((plain (string-join (installer-mount-commands 'uefi #:encrypted? #f)
                                "\n"))
            (encrypted (string-join (installer-mount-commands 'uefi) "\n")))
        (assert-true (not (contains? plain "cryptsetup"))
          #:name "Nothing formats or opens a container")
        (assert-true (not (contains? plain "keyfile"))
          #:name "And there is no passphrase file to shred")
        (assert-true (contains? plain
                                (string-append
                                 "step 'making the filesystem' "
                                 "mkfs.btrfs -L heks \"$root_part\""))
          #:name "The filesystem is made on the partition itself")
        (assert-true (contains? plain "mount \"$root_part\" \"$target\"")
          #:name "And mounted from it")
        (assert-true (contains? plain "btrfs subvolume create \"$target/@\"")
          #:name "The subvolumes are the same three")
        (assert-true (contains? encrypted "cryptsetup luksFormat")
          #:name "The encrypted layout still makes its container")))

    (test "The Partitions You Made Are Mounted, Not Written"
      ;; This layout is the one that touches nothing: no table, no filesystem,
      ;; no container and no subvolume.  The person's disk is theirs.
      (let ((existing (string-join (installer-existing-mount-commands 'uefi)
                                   "\n")))
        (assert-true (contains? existing "mount \"$root_part\" \"$target\"")
          #:name "The root partition is mounted on the target")
        (assert-true (contains? existing "mount \"$boot_part\" \"$target/boot\"")
          #:name "And the boot partition inside it")
        (assert-true (contains? existing "mount \"$esp_part\" \"$target/boot/efi\"")
          #:name "And the ESP inside that, on UEFI")
        (for-each (lambda (forbidden)
                    (assert-true (not (contains? existing forbidden))
                      #:name (format #f "Nothing runs ~a on it" forbidden)))
                  '("wipefs" "parted" "mkfs." "cryptsetup" "subvolume"))))

    (test "The Kernel Command Line Names Only What Exists"
      ;; The container's UUID is a variable that is empty on the other layouts,
      ;; and an empty `rd.luks.uuid=' is an initramfs told to open nothing by
      ;; name; the subvolume is the same story for a root someone else made.
      (let ((plain (installer-grub-cmdline #:encrypted? #f #:root "cccc-root"))
            (existing (installer-grub-cmdline #:encrypted? #f #:root "cccc-root"
                                              #:subvol? #f)))
        (assert-true (not (contains? plain "rd.luks.uuid"))
          #:name "Without a container there is no LUKS UUID on it")
        (assert-true (contains? plain "root=UUID=cccc-root")
          #:name "The root is still named by UUID")
        (assert-true (contains? plain "rootflags=subvol=@")
          #:name "And the subvolume this wizard made")
        (assert-true (not (contains? existing "rootflags"))
          #:name "A root that was already laid out has no subvolume to name")
        (assert-true (contains? existing "plymouth.enable=0")
          #:name "And the screen the question is asked on is still the console")))

    (test "The Initramfs Opens A Container Only When There Is One"
      (assert-true (contains? (installer-dracut-conf) "crypt")
        #:name "The encrypted layout carries the module that opens it")
      (assert-true (not (contains? (installer-dracut-conf #:encrypted? #f) "crypt"))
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
      ;; GRUB never opens the encrypted volume in this layout - it cannot
      ;; derive an Argon2 key - so initramfs opens it, and the kernel command
      ;; line is what tells it which volume and which subvolume.
      (let ((cmdline (installer-grub-cmdline #:luks "bbbb-luks" #:root "cccc-root")))
        (assert-true (contains? cmdline "rd.luks.uuid=bbbb-luks")
          #:name "The initramfs is told which LUKS container to open")
        (assert-true (contains? cmdline "root=UUID=cccc-root")
          #:name "The kernel is told which BTRFS filesystem is root")
        (assert-true (contains? cmdline "rootflags=subvol=@")
          #:name "Root is the @ subvolume, not the top level")
        (assert-true (contains? cmdline "plymouth.enable=0")
          #:name "And the passphrase is asked on the console, which every machine has")
        (assert-true (not (contains? cmdline "splash"))
          #:name (string-append
                  "Nothing in it starts the splash, whose box a machine it"
                  " cannot draw on never shows"))))

    (test "The Wizard Says What It Is Doing"
      ;; dialog cannot draw a progress bar while a command has the console, so
      ;; the line before a command is what tells a person the install is not
      ;; hung - and it is the line that ends up in the log they read afterwards.
      (let* ((script (script)))
        (assert-true (contains? script "steps=$((steps + 1))")
          #:name "The phases are numbered as they are entered")
        (assert-true (contains? script "step()")
          #:name "One helper announces a command, runs it and times it")
        (for-each (lambda (what)
                    (assert-true (contains? script (string-append "step '" what))
                      #:name (string-append what " is announced")))
                  '("unpacking the installed system"
                    "creating the encrypted volume"
                    "making the filesystem"
                    "writing the EFI boot loader"
                    "building the boot menu"
                    "building the initramfs")))
      (assert-true (contains? (script) "hostname: $hostname")
        #:name "The answers are written down before the disk is touched"))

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

(define (localization-suite)
  (suite "The clock and the language"
    (test "The Wizard Asks For The Timezone And The Locale"
      ;; The payload carries the values the image was built with, which is one
      ;; machine's answer given to every machine.  These two are asked, and both
      ;; are checked against what the system actually has: a typo here is a clock
      ;; that is wrong and programs with no language, and neither says anything
      ;; until the machine is installed and booted.
      (let* ((script (script)))
        (assert-true (contains? script "ask_timezone")
          #:name "There is a question for the timezone")
        (assert-true (contains? script "ask_locale")
          #:name "And one for the language")
        (assert-true (contains? script "/usr/share/zoneinfo/$answer")
          #:name "The answer is checked against the zone database before it is taken")
        (assert-true (contains? script "/usr/share/zoneinfo/$timezone")
          #:name "And the clock is a link into that database")
        (assert-true (contains? script "target/etc/locale.conf")
          #:name "The language is written where the system reads it")))

    (test "The Language Is Chosen From The Ones The Machine Carries"
      ;; A locale name typed by hand is a typo the installed machine carries
      ;; until it boots, and it says nothing when it does.  The list is the
      ;; machine's own - glibc-locales puts the prebuilt set in the archive and
      ;; `locale -a' prints it - and only the UTF-8 names are offered, because
      ;; what is written to locale.conf is `$locale.UTF-8'.
      (assert-true (contains? (shell-function "locale_candidates") "locale -a")
        #:name "The list is the locales the machine carries, not a copy of one")
      (assert-true (contains? (shell-function "locale_candidates")
                              "s/\\.utf8$//p")
        #:name "The UTF-8 names are offered with the codeset dropped")
      (assert-true (contains? (shell-function "locale_candidates")
                              "grep -E '^[a-z][a-z]_[A-Z][A-Z]$'")
        #:name "What is offered is the ll_CC the answer is checked as")
      (assert-true (contains? (shell-function "ask_locale") "pick_from_list")
        #:name "The language is picked the way the clock and the keyboard are")
      (assert-true (contains? (shell-function "ask_locale")
                              "if [ -n \"$(locale_candidates | head -n 1)\" ]; then")
        #:name "A medium with no locales still asks the question"))

    (test "The Clock, The Language And The Keyboard Are Chosen From What The Machine Has"
      ;; Four hundred zones read as a list of four hundred is a question nobody
      ;; answers well, and a typed zone is a typo the machine carries until it
      ;; boots.  All three answers are a filter and then a menu, and the list is
      ;; the machine's own: zone.tab's third column, `locale -a', and the names
      ;; kbd's files carry.
      (let* ((script (script)))
        (assert-true (contains? script
                                (format #f "awk -F'\\t' '!/^#/ && NF >= 3 { print $3 }' ~a"
                                        "/usr/share/zoneinfo/zone.tab"))
          #:name "The zones are the table's own list, not a copy somebody maintains")
        (assert-true (contains? script
                                "find /usr/share/kbd/keymaps -name '*.map*'")
          #:name "And the layouts are the files kbd carries")
        (assert-true (contains? script "pick_from_list")
          #:name "All three questions are answered by one picker")
        (assert-true (contains? script "grep -iF -- \"$filter\"")
          #:name "The filter narrows the list by substring, ignoring case")
        (assert-true (contains? script "search $\"Narrow the list\"")
          #:name "And the menu's first row is how the list is narrowed again")
        ;; A filter that matches one thing is the answer: the list did the
        ;; picking, and a second screen would be a question already answered.
        (assert-true (contains? script "1)")
          #:name "A single match is taken without a second screen")
        ;; A medium without the table has no list to offer, and the question is
        ;; the one this used to be rather than a menu of nothing.
        (assert-true (contains? script
                                "if [ -r /usr/share/zoneinfo/zone.tab ]; then")
          #:name "A medium with no zone table still asks the question")))

    (test "The Machine's Answers Are Asked Before The Disk Is Written"
      ;; After the encryption, before the account: the disk's answers first, then
      ;; the machine's - clock, language, keyboard - then the person's.
      (assert-true (not (eq? #f (string-contains (script)
                                                 "ask_passphrase
fi
ask_swap
ask_timezone
ask_keymap
ask_identity")))
        #:name "They sit between the passphrase and the account")
      ;; The language is asked first, because every screen after it is drawn in
      ;; the answer: `$"..."' is gettext, and gettext reads the locale the
      ;; machine is set to, which is what the language question sets.
      (assert-true
        (if (string-contains (script) "ask_locale\nask_accessibility\nask_welcome")
          #t
          #f)
        #:name "The language is the first question, so the rest is translated")
      (assert-true (contains? (script) "export TEXTDOMAIN=heks-linux")
        #:name "The wizard's prose is a gettext domain")
      (assert-true (contains? (script) "export TEXTDOMAINDIR=/usr/share/locale")
        #:name "Read from where a distribution puts its catalogues"))

    (test "The Defaults Are The Ones The Desktop Declares"
      ;; One place for the machine's own settings: a wizard that invented its own
      ;; default would disagree with the render that runs after it.
      (let* ((script (script)))
        (assert-true (contains? script
                                (format #f "timezone='~a'" (heks-linux-timezone)))
          #:name "The timezone default is heks-linux-timezone")
        (assert-true (contains? script
                                (format #f "locale='~a'" (heks-linux-language)))
          #:name "The locale default is heks-linux-language")))

    (test "A Wrong Answer Is Asked For Again, With What Was Expected"
      (let* ((script (script)))
        (assert-true (contains? script "is not a timezone")
          #:name "The timezone screen says what the list is")
        (assert-true (contains? script "is not a locale")
          #:name "The locale screen says what a locale name looks like")))

    (test "The Timezone Is A Name, Not A Path"
      ;; The answer becomes a link target inside the new system, so a name that
      ;; could climb out of the zone database is refused by its shape before the
      ;; database is even asked about it.
      (assert-true (contains? (script)
                              "grep -Eq '^[A-Za-z][A-Za-z0-9_+-]*(/[A-Za-z0-9_+-]+)*$'")
        #:name "The answer has to look like a zone name first"))))

(define (catalogue-suite)
  (suite "The catalogues"
    (test "Every String The Wizard Draws Is In The Template"
      ;; A `$"..."' is a msgid: bash looks it up in the project's catalogue and
      ;; draws the English it was given when nothing answers.  A screen written
      ;; without one is a screen no catalogue can reach, so the template has to
      ;; name every one of them.
      (let* ((literals (wizard-msgids))
             (named (pot-msgids)))
        (assert-true (>= (length literals) 100)
          #:name "The wizard draws every one of its screens through gettext")
        (assert-equal #:expect '()
          #:got (remove (lambda (literal) (member literal named)) literals)
          #:name "And the template names each string it draws")))

    (test "Every Desktop String The Tree Writes Is In The Template"
      ;; The other surface: the welcome card, the session menu and the capture
      ;; program translate with `G_' when they are rendered.  The template is the
      ;; one list of both, so a string whose wording changed is a string whose
      ;; translation was lost - which is what the template being out of date
      ;; looked like.
      (let* ((written (desktop-msgids))
             (named (pot-msgids)))
        (assert-true (>= (length written) 50)
          #:name "The tree has prose of its own to translate")
        (assert-equal #:expect '()
          #:got (remove (lambda (msgid) (member msgid named)) written)
          #:name "And the template names each of those strings too")))

    (test "Every Msgid Is Translated In All Eight Catalogues"
      ;; Eight catalogues travel with the medium.  A msgid one of them leaves
      ;; empty is a screen that falls back to English in that language, which is
      ;; how a wizard ends up half translated.
      (assert-equal #:expect '()
        #:got (append-map (lambda (language)
                            (untranslated (format #f "po/~a.po" language)))
                          (image-locales))
        #:name "No catalogue leaves a string untranslated"))

    (test "No Translation Moves A Variable, A Format Or A Newline"
      ;; The wizard's prose carries `$var', `%s' and `\\n': a translation that
      ;; drops one draws the wrong sentence, and a `printf' whose format lost its
      ;; placeholder eats the argument it was given.
      (assert-equal #:expect '()
        #:got (append-map (lambda (language)
                            (placeholder-mismatches
                             (format #f "po/~a.po" language)))
                          (image-locales))
        #:name "Each translation keeps the placeholders its msgid has"))))

(define (keymap-suite)
  (suite "The keymap"
    (test "The Wizard Asks For The Console Keymap"
      ;; Void reads the console's layout from `KEYMAP' in /etc/rc.conf, and the
      ;; session's from this tree's own settings.  One answer, written where each
      ;; of them looks, so the console and the session cannot disagree.
      (let* ((script (script)))
        (assert-true (contains? script "ask_keymap")
          #:name "There is a question for it")
        (assert-true (contains? script "/usr/share/kbd/keymaps")
          #:name "The answer is checked against the keymaps the system carries")
        (assert-true (contains? script "target/etc/rc.conf")
          #:name "It is written where Void reads it")
        (assert-true (contains? script "KEYMAP=")
          #:name "As the variable Void documents")))

    (test "The Keymap Default Is The One The Desktop Declares"
      (assert-true (contains? (script)
                              (format #f "keymap='~a'"
                                      (heks-linux-keyboard-layout)))
        #:name "The default is heks-linux-keyboard-layout"))

    (test "A Layout The System Does Not Carry Is Asked For Again"
      (assert-true (contains? (script) "is not a keymap")
        #:name "The screen says what the list is"))))

(define (safety-suite)
  (suite "What the wizard must not do to a disk"
    (test "The Medium It Runs From Is Never A Target"
      ;; The live system holds its root on the very disk the user is asked to
      ;; choose, so a mistaken answer would erase the medium mid-install.
      (assert-true (contains? (script) "is_target_disk")
        #:name "The script asks whether a disk is the running system's")
      (assert-true (contains? (script) "refuse the disk this medium runs from")
        #:name "It says why it refused"))

    (test "One Installer Runs At A Time"
      ;; The medium starts this on the console and offers it again from its
      ;; window, so two wizards can be asked of one machine at once - and
      ;; everything after the confirmation writes a disk.
      (assert-true (contains? (script) "flock -n")
        #:name "The script takes a lock before it reads a disk")
      (assert-true (let ((lock (string-contains (script) "flock -n"))
                         (disk (string-contains (script) "is_target_disk")))
                     (and lock disk (< lock disk)))
        #:name "And holds it before anything is partitioned"))

    (test "A Disk Is Only Written To After It Is Typed Out"
      ;; One menu entry is one keystroke away from the wrong disk; the name is
      ;; the one answer that cannot be given by accident.
      (assert-true (contains? (script) "type_confirm")
        #:name "The script has a typed confirmation")
      (assert-true (contains? (script) "ERASE")
        #:name "The confirmation box says what it will do"))

    (test "The Passphrase Never Appears On A Command Line"
      ;; `ps' is world-readable: a passphrase in argv is a passphrase on the
      ;; record.  cryptsetup reads the key from a file only its owner can read,
      ;; and the file is made unrecoverable as soon as the volume is formatted.
      (assert-true (contains? (script) "--key-file")
        #:name "cryptsetup reads the key from a file")
      (assert-true (contains? (script) "umask 077")
        #:name "The key file is private from the moment it exists")
      (assert-true (contains? (script) "shred -u")
        #:name "The key file is shredded, not just removed")
      (assert-true (not (contains? (script) "--key-file \"$passphrase\""))
        #:name "The passphrase is not passed as a key directly")
      (assert-true (contains? (script) "passphrase=\"\"")
        #:name "The variable is emptied after it was written out"))

    (test "The Wizard Asks For What It Cannot Guess"
      ;; Everything else has a default; these four do not.
      (assert-true (contains? (script) "Passphrase")
        #:name "It asks for the disk passphrase")
      (assert-true (contains? (script) "Hostname")
        #:name "It asks for the machine's name")
      (assert-true (contains? (script) "userpass")
        #:name "It asks for the user's password")
      (assert-true (contains? (script) "rootpass")
        #:name "And for root's")
      (assert-true (contains? (script) "user_name")
        #:name "It asks for the user's name"))

    (test "A Disk Too Small To Hold The System Is Refused"
      ;; The encrypted layout needs room for the system before there is room for
      ;; anything of the person's.  Finding that out two minutes into the copy
      ;; costs the installer and the disk; asking again costs one screen.
      (assert-true (contains? (script) "at least 8 GiB")
        #:name "The smallest disk that can hold the layout is named")
      (assert-true (contains? (script) "Choose another one")
        #:name "And the question is asked again, not answered for them"))

    (test "The Passphrase Cost Follows The Machine's Memory"
      ;; Argon2id locking a gibibyte is right on a workstation and is a machine
      ;; that cannot boot when its initramfs must allocate that much on a laptop
      ;; with two.
      (assert-true (contains? (script) "MemTotal")
        #:name "The machine's memory is read, not assumed")
      (assert-true (contains? (script) "pbkdf_memory=524288")
        #:name "A machine with less memory gets a cheaper KDF"))

    (test "The Passphrase Screen Warns About The Boot Keyboard"
      ;; The initramfs asks for the passphrase with the kernel's own keymap, so a
      ;; passphrase typed on a French layout here is a passphrase nobody can type
      ;; at boot.
      (assert-true (contains? (script) "US keyboard")
        #:name "The screen says which layout the boot prompt uses"))

    (test "A Medium Without Dialog Still Answers Correctly"
      ;; The plain fallbacks drew their menus and prompts on stdout, and every
      ;; caller reads the answer from a command substitution: the chosen tag came
      ;; back as the text of the menu it was chosen from, so a medium without
      ;; dialog answered with the menu it was shown.  The questions go to stderr
      ;; now, and stdout carries the answer alone.
      (let* ((script (script)))
        (assert-true (contains? script "printf '\\n%s\\n%s\\n\\n' \"$title\" \"$prompt\" >&2")
          #:name "The menu is drawn on stderr")
        (assert-true (contains? script "printf '%s\\n' \"$choice\"")
          #:name "And stdout carries the chosen tag alone")
        (assert-true (contains? script "printf '\\n%s\\n' \"$2\" >&2")
          #:name "An input box asks on stderr too")))

    (test "The Medium Offers A Menu Before It Erases Anything"
      (assert-true (contains? (script) "menu")
        #:name "The wizard is a menu, not a list of questions")
      (assert-true (contains? (script) "command -v dialog")
        #:name "It uses dialog when the medium carries it")
      (assert-true (contains? (script) "Guided install")
        #:name "The first entry is the guided install"))

    (test "A Menu Is As Tall As The List It Draws"
      ;; dialog's own height gives a two-disk machine one visible row and a
      ;; scroll bar: the disk screen showed one disk and made a person scroll
      ;; for the other.  The list is counted first and asked for as tall as it
      ;; is; dialog still clips it to the screen when the list is longer.
      (assert-true (contains? (script) "rows=$(( $# / 2 ))")
        #:name "The menu counts the tags and labels it was given")
      (assert-true (contains? (script) "--menu \"$prompt\" 0 0 \"$rows\"")
        #:name "and asks for a list that tall")
      (assert-true (not (contains? (script) "--menu \"$prompt\" 0 0 0"))
        #:name "Not for a list of no rows, which dialog fills with a scroll bar")
      (assert-true (contains? (script) "lines=$(( $# / 3 ))")
        #:name "The extras checklist counts its triples the same way"))

    (test "The Number In Every Title Survives The Question"
      ;; A question is asked inside a command substitution - a subshell - and a
      ;; `screen' that echoed its title there would increment a counter the next
      ;; screen never sees, so every question would say 1/9.  The title is set as
      ;; a variable first, and read as one.
      (let* ((script (script)))
        (assert-true (contains? script "ui_input \"$screen_title\"")
          #:name "The title is read as a variable, outside the subshell")
        (assert-true (not (contains? script "$(screen"))
          #:name "And the counter is never incremented where nobody sees it")
        (assert-true (contains? script "for asked in $questions")
          #:name "The total is counted from the list, not written beside it")))

    (test "A Failure Is Said Out Loud, Not Swallowed"
      ;; The install stopped on a parted line and the only trace was the log:
      ;; the console came back as a login prompt and the window redrew its
      ;; menu, so a failed install looked like a machine that stopped for no
      ;; reason.  A crash goes to stderr - a command substitution cannot eat it
      ;; - and stays on the screen until it has been read.
      (assert-true (contains? (script) "log \"FAILED: $*\" >&2")
        #:name "The failing command is named on stderr")
      (assert-true (contains? (script) "The install stopped")
        #:name "The screen says the install stopped")
      (assert-true (contains? (script) "$LOG: read it")
        #:name "And where the whole record is")
      (assert-true (contains? (script) "command -v ui_msg")
        #:name "The screen is only asked for once there is one to ask"))))

(define (finish-suite)
  (suite "Finishing the install"
    (test "UEFI Mounts The ESP And MBR Does Not"
      (let ((uefi (string-join (installer-mount-commands 'uefi) "\n"))
            (mbr (string-join (installer-mount-commands 'mbr) "\n")))
        (assert-true (contains? uefi "mount \"$esp_part\" \"$target/boot/efi\"")
          #:name "The UEFI branch mounts an EFI System Partition")
        (assert-true (not (contains? mbr "/boot/efi"))
          #:name "The MBR branch never mentions one")
        (assert-true (contains? mbr "mount \"$boot_part\" \"$target/boot\"")
          #:name "Both branches mount the boot partition")
        (assert-true (contains? uefi "mkfs.vfat -F32 -n EFI")
          #:name "Only the UEFI branch formats a FAT partition")
        (assert-true (contains? (script) "case \"$mode\" in")
          #:name "The script chooses the layout by mode, not by guessing")))

    (test "The Layout Is Ordered So Each Step Reads The One Before It"
      ;; A dry-reader can check the order; a disk cannot survive getting it
      ;; wrong - a filesystem created before the table exists lands nowhere, and
      ;; a key shredded before cryptsetup read it is a volume nobody can open.
      (let* ((steps (installer-mount-commands 'uefi))
             (position (lambda (needle)
                         (list-index (lambda (step) (contains? step needle))
                                     steps))))
        (assert-true (< (position "wipefs")
                        (position "parted -s \"$disk\" mklabel"))
          #:name "The disk is wiped before the table is written")
        (assert-true (< (position "mklabel")
                        (position "partprobe"))
          #:name "The kernel is told about the table before it is used")
        (assert-true (< (position "luksFormat")
                        (position "cryptsetup open"))
          #:name "The container is formatted before it is opened")
        (assert-true (< (position "cryptsetup open")
                        (position "mkfs.btrfs"))
          #:name "BTRFS is made inside the open container")
        (assert-true (< (position "shred -u")
                        (position "mkfs.btrfs"))
          #:name "The key is shredded once the container has been opened")
        (assert-true (< (position "subvolume create")
                        (position "subvol=@home"))
          #:name "The subvolumes exist before they are mounted")))

    (test "The Last Partition Ends Where Parted Can Hear It"
      ;; parted parses its own options before its arguments, so a bare `-1' as
      ;; the end of the last partition is read as the option `-1' and the whole
      ;; command is refused before it partitions anything.  The install stopped
      ;; there with two partitions on the disk and nothing else, which is why
      ;; the last end is spelled out as a percentage instead.
      (assert-true (not (any (lambda (line) (contains? line " -1"))
                             (mkpart-lines 'uefi)))
        #:name "No UEFI partition is ended with a bare -1")
      (assert-true (not (any (lambda (line) (contains? line " -1"))
                             (mkpart-lines 'mbr)))
        #:name "Nor is an MBR one")
      (assert-true (string-suffix? "100%" (last-mkpart 'uefi))
        #:name "The UEFI root partition takes the rest of the disk")
      (assert-true (string-suffix? "100%" (last-mkpart 'mbr))
        #:name "And so does the MBR one"))

    (test "The Kernel Is Regenerated For The New Disk"
      ;; xbps-reconfigure is what runs dracut again, and a rootfs unpacked
      ;; from the medium carries an initramfs built for someone else's disk.
      (assert-true (contains? (script) "grub-mkconfig -o /boot/grub/grub.cfg")
        #:name "GRUB's configuration is generated inside the target")
      (assert-true (contains? (script) "xbps-reconfigure -fa")
        #:name "Every package is reconfigured, which rebuilds the initramfs"))

    (test "The Installed User Owns The Home The Medium Rendered"
      ;; The rootfs is rendered into one account's home at build time; the
      ;; wizard renames that account rather than starting an empty one.
      (assert-true (contains? (script) "usermod -l")
        #:name "The placeholder account is renamed, not replaced")
      ;; `-c SHA512' is the difference between a machine somebody can log into
      ;; and one they cannot.  shadow's chpasswd takes the PAM route unless it is
      ;; told the crypt method, and Void installs its `chage' PAM stack as
      ;; /etc/pam.d/chpasswd, whose password line is `pam_permit': the route
      ;; succeeds without writing anything, the account keeps the locked hash the
      ;; image built it with, and every prompt - greetd and the consoles both -
      ;; refuses every password.  Void's own live scripts write their passwords
      ;; the same way.
      (assert-true (contains? (script) "chroot \"$target\" chpasswd -c SHA512")
        #:name "Its password is the one the wizard asked for, written by chpasswd itself")
      (assert-true (not (contains? (script) "| chroot \"$target\" chpasswd\n"))
        #:name "And not through the PAM stack that writes nothing and reports success"))

    (test "Whether The Account Administers The Machine Is Asked"
      ;; It is the one answer here that is a permission, so it is asked rather
      ;; than decided for somebody - and it arrives on, because the person who
      ;; installs a desktop is the one who configures it.
      (let* ((script (script)))
        (assert-true (contains? script "ask_admin")
          #:name "The account's administration is a question, not a decision")
        ;; The list is the count as well as the order: a question that is in it
        ;; is a screen the title counts, and one that is not is a screen somebody
        ;; notices instead.
        (assert-true (contains? script "admin rootpass extras guest summary")
          #:name "Counted with the others, so the titles say where it is")
        (assert-true (contains? script "admin=\"yes\"")
          #:name "And on by default")))

    (test "Root's Password Is Set, Not Left Alone"
      ;; The desktop account administers the machine through sudo, so root's
      ;; password is not what makes the machine usable - it is what makes it
      ;; reachable when that account cannot log in.  The rootfs arrives with
      ;; void-mklive's published `voidlinux', and an installed machine that kept
      ;; it has a root account whose password is in a manual.
      (let* ((script (script)))
        (assert-true (contains? script "printf '%s:%s\\n' root \"$rootpass\"")
          #:name "chpasswd is handed root's answer")
        (assert-true (contains? script "rootpass=\"\"")
          #:name "And the answer is emptied once it is written")))

    (test "The Done Screen Offers To Power The Machine Off"
      ;; Handing the console back read as a failed install; the last screen is a
      ;; question, and yes powers the machine off.
      (let* ((script (script)))
        (assert-true (contains? script "Power the machine off now?")
          #:name "The last screen is a question, not an acknowledgement")
        (assert-true (contains? script "poweroff || log")
          #:name "Yes powers it off, and a refusal is logged rather than trapped")
        (assert-true (contains? script "Remove the medium")
          #:name "The screen says to remove the medium first")
        (assert-true (contains? script "The whole install is recorded in $LOG")
          #:name "The log path stays on it")
        (assert-true (contains? script "heks-setup $user_name")
          #:name "And so does the setup fallback")))))

(define (disk-suite)
  (suite "Choosing the disk"
    (test "The Disk Menu Describes The Disk, Not Only Its Name"
      ;; The menu is the one place a person sees these disks before one of them
      ;; is erased, and a row that says nothing but `/dev/sda' is what makes
      ;; somebody pick the wrong one: the same letter names the old spinning
      ;; disk, the new enclosure and the card reader left plugged in.  So the row
      ;; carries what the machine knows - the size, how the disk is attached,
      ;; what it calls itself, the table on it and the filesystems it holds.
      (let* ((script (script)))
        (assert-true (contains? script "disk_details()")
          #:name "There is a helper that describes a disk")
        (assert-true (contains? script "lsblk -dno MODEL")
          #:name "The name the disk gives itself is shown")
        (assert-true (contains? script "lsblk -dno TRAN")
          #:name "And how it is attached")
        (assert-true (contains? script "lsblk -dno PTTYPE")
          #:name "And its partition table, so a disk with one is recognisable")
        (assert-true (contains? script "lsblk -rno FSTYPE")
          #:name "And the filesystems it already holds")))

    (test "Every Disk In The Menu Is Described"
      ;; The description is made per disk as the list is built, so the menu
      ;; cannot show a description of one disk against another - a label
      ;; rendered once and repeated would be read as a fact about every row.
      ;;
      ;; And it is one argument.  A description is several words wide - "108 GiB
      ;; sata VBOX HARDDISK msdos ext4" - and a menu built as one long string is
      ;; handed to dialog unquoted, which splits it at every space: the fields
      ;; became tags and labels of their own, and the screen asked a person to
      ;; choose between "loop0", "4" and "GiB" instead of between disks.
      (let* ((script (script)))
        (assert-true (contains? script "items+=(\"$tag\" \"$(disk_details \"$line\")\")")
          #:name "The row is the disk's own name and its own details")
        (assert-true (contains? script "\"${items[@]}\")\" || cancel")
          #:name "And the menu is given them as arguments, not as one long string")
        (assert-true (not (contains? script "disks=\"$disks"))
          #:name "Nothing builds the menu by gluing words into a string")
        (assert-true (contains? script "Size, bus, model, table")
          #:name "The screen says what the columns are")))

    (test "The Confirmation And The Summary Name The Disk They Will Erase"
      ;; The typed confirmation is the last screen before the table is written,
      ;; and "This ERASES /dev/sda" is worth less than the same sentence with the
      ;; disk's size and contents in it: that is the moment to notice that the
      ;; 476 GiB Samsung is not the 32 GiB stick somebody meant to use.
      (let* ((script (script)))
        (assert-true (contains? script "type_confirm \"$disk\"")
          #:name "The confirmation is given the disk, so it can describe it")
        (assert-true (contains? script "details=\"$(disk_details \"$disk\")\"")
          #:name "And names what the disk is before it is erased")
        (assert-true (contains? script "target_line=\"$(disk_details \"$disk\")\"")
          #:name "The summary carries the same description")))))

(define (extra-of key)
  "Return the post-install extra called @var{key}, or @code{#f}."
  (find (lambda (extra)
          (eq? (assq-ref extra 'key) key))
        (installer-extras)))

(define (extra-field key field)
  "Return @var{field} of the post-install extra called @var{key}."
  (assq-ref (extra-of key) field))

(define (extras-suite)
  (suite "What the medium offers once the disk is written"
    (test "The Extras Are Offered In The Order That Makes Sense"
      ;; Cloning first: the two builds below read the checkouts.  The
      ;; applications come after the package sets, because their Flatpak half
      ;; needs the program that set installs, and before the catalog that would
      ;; install forty of them.  The assistant is a download like the
      ;; applications and comes with them.
      (assert-equal #:expect
        '(checkouts packages apps shell-emacs assistant flatpak sandbox emacs)
        #:got (map (lambda (extra)
                     (assq-ref extra 'key))
                   (installer-extras))
        #:name (string-append
                "Checkouts, package sets, apps, the shell and editor, the"
                " assistant, the catalog, the sandbox, Emacs")))

    (test "The Extras A Workstation Wants Are On, The Long Builds Are Off"
      ;; The person who just installed a desktop wants its package sets: a
      ;; machine that asks for `maak install-xbps' on its first day is one the
      ;; installer left half finished.  What is offered off is what takes an hour
      ;; or a few gigabytes nobody asked for.
      (assert-true (extra-field 'checkouts 'default?)
        #:name "Cloning the rest of the projects is offered on")
      (assert-true (extra-field 'packages 'default?)
        #:name "The workstation package sets are on by default")
      (assert-true (extra-field 'apps 'default?)
        #:name "The applications its keys open are on by default")
      (assert-true (extra-field 'shell-emacs 'default?)
        #:name "The shell and the editor are on by default")
      (assert-true (extra-field 'assistant 'default?)
        #:name "The assistant the editor runs is on by default")
      (assert-true (not (extra-field 'flatpak 'default?))
        #:name "The whole Flatpak catalog is off by default")
      (assert-true (not (extra-field 'sandbox 'default?))
        #:name "The path sandbox runner is off by default")
      (assert-true (not (extra-field 'emacs 'default?))
        #:name "Building Emacs from master is off by default"))

    (test "The Checkouts Are The Projects The Desktop Is Made Of"
      ;; The medium already carries the three heks projects; the collection's
      ;; programs and the dock are cloned here, from the page each lives on.
      (let* ((projects (map car (installer-project-sources)))
             (script (script)))
        (assert-true (not (eq? #f (member "lambdock" projects)))
          #:name "The dock's project is on the list")
        (assert-true (not (eq? #f (member "balkr" projects)))
          #:name "The bar's project is on the list")
        (assert-true (not (eq? #f (member "skyla" projects)))
          #:name "The wallpaper engine's project is on the list")
        (assert-true (contains? script
                                (string-append
                                 "clone_or_update lambdock "
                                 "https://github.com/jjba23/lambdock.git"))
          #:name "The dock is cloned from its own page")
        (assert-true (contains? script "clone_or_update balkr")
          #:name "The bar is cloned the same way")
        (assert-true (contains? script "Hacking/$1")
          #:name "Into the home the desktop expects")))

    (test "The Package Extra Installs The Sets The Image Leaves Out"
      ;; The image carries the session and the command line; the workstation
      ;; half - the compilers, the graphics and music sets - is here.
      (assert-true (contains? (extra-field 'packages 'command)
                              "maak install-xbps")
        #:name "It runs the tree's own package task"))

    (test "The Applications Extra Is What Makes The Keys Open Something"
      ;; The desktop renders bindings for a browser, a file manager, an editor
      ;; and a password manager.  A machine that installs none of them has keys
      ;; that say nothing, which is what this item exists to stop - and it is on
      ;; by default because it is part of the desktop rather than a wish list.
      (assert-true (contains? (extra-field 'apps 'command)
                              "maak install-apps")
        #:name "It runs the task that installs what the keys name")
      (assert-true (contains? (extra-field 'apps 'label) "browser")
        #:name "And says on the checklist what it is for"))

    (test "The Flatpak Extra Hands Over A Machine With The Applications On It"
      ;; The tree declares the Flatpak applications the desktop uses; this extra
      ;; is what puts them there, so a person who wants them does not have to
      ;; boot first and look the task up.
      (assert-true (contains? (extra-field 'flatpak 'command)
                              "maak install-flatpak")
        #:name "It runs the task that registers Flathub and installs them"))

    (test "The Emacs Extra Builds This Tree's Emacs, Not Another One"
      ;; `maak emacs-update' in heks-emacs is the configure line and the build
      ;; the editor's own documentation describes: master, PGTK, native
      ;; compilation.  The installer runs that task rather than a second build.
      (let ((command (extra-field 'emacs 'command)))
        (assert-true (contains? command "maak emacs-update")
          #:name "It runs the editor's own build task")
        (assert-true (contains? command "emacs-mirror")
          #:name "It clones Emacs master when the checkout is missing")))

    (test "The Extras Are A Checklist, Not Another Question Each"
      (assert-true (contains? (script) "--checklist")
        #:name "One screen toggles all of them")
      (assert-true (contains? (script) "has_extra")
        #:name "The script asks which were chosen")
      (assert-true (contains? (script) "What else should the new system be")
        #:name "And asks in a sentence a person can answer"))

    (test "The Stores Are Built On The Machine That Keeps Them"
      ;; The image carries Void and the tools, not guix and nix: the stores are a
      ;; few gigabytes, and a person downloading an installer should not fetch
      ;; them before they have a disk.
      (let* ((script (script)))
        (assert-true (contains? script "heks-setup")
          #:name "The setup command is what the phase runs")
        (assert-true (contains? script "heks-setup \"$user_name\"")
          #:name "It is given the account that was created, not the image's")
        (assert-true (not (contains? script "guix-daemon --build-users-group"))
          #:name "The installer does not need to start the stores itself")))

    (test "The Extras Wait For The Stores They Run Through"
      ;; Every extra is a `maak' task, and maak arrives with the store the setup
      ;; installs: without it there is nothing to run them with.
      (let* ((script (script)))
        (assert-true (contains? script "desktop_ready")
          #:name "The setup reports whether it finished")
        (assert-true (contains? script "the extras are skipped")
          #:name "And the extras say so instead of failing three times")))

    (test "Every Screen Says Which Installer It Is"
      (assert-true (contains? (script) "--backtitle")
        #:name "The wizard is titled on every screen")
      (assert-true (contains? (script) "Heks GNU/Linux")
        #:name "And names the thing being installed"))))

(define (run-suite)
  (suite "The install, run against a disk that does not exist"
    (test "Both Firmwares Install Through To The Done Screen"
      ;; The phases are shell, and shell that names a device that is not there,
      ;; or a mountpoint that was hidden, stops at that line.  This is the whole
      ;; install, run: the table, the container, the unpacking, the boot loader,
      ;; the account and the extras, with the disk tools stubbed.
      (assert-equal #:expect 0
        #:got (exit-status 'uefi)
        #:name "The UEFI install runs from the first phase to the last")
      (assert-equal #:expect 0
        #:got (exit-status 'mbr)
        #:name "And so does the MBR one"))

    (test "The ESP Is Mounted Before GRUB Writes To It"
      ;; Two ordering failures took installs down and both are this shape:
      ;; /boot/efi lives inside /boot, so an ESP mountpoint made before the boot
      ;; partition is mounted is gone the moment /boot is mounted over it - the
      ;; mount under it then fails with "mount point does not exist" - and GRUB's
      ;; EFI binary has nowhere to go until the ESP is there.  The device numbers
      ;; say which order this is: vda1 is the ESP, vda2 the boot partition.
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
      ;; What the firmware reported at the first boot of a machine installed this
      ;; way: an entry named after this tree, pointing at
      ;; \EFI\heks\grubx64.efi, and no such file on the ESP - so it stopped at
      ;; its own menu with a working system on the disk.  A disk is bootable when
      ;; the loader is on the ESP the entry names, and when the path the
      ;; specification falls back to is there as well, because a virtual machine
      ;; whose variables cannot be written boots through that one and nowhere
      ;; else.  Assertions are direct arguments here: one inside a `let' body is
      ;; a call the optimizer deletes, and an assertion that never runs passes.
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
        #:name "The stale one, from the disk that used to be here, is gone")
      (assert-true (not (eq? #f (string-contains (firmware-entries-of 'uefi)
                                                 "\\EFI\\heks\\grubx64.efi")))
        #:name "And the entry that is left names the loader that is there"))

    (test "An MBR Disk Is Booted By Its Own First Block"
      ;; The other half of the same question: no ESP to look at, and the boot
      ;; sector plus the core image the firmware jumps to.
      (assert-true (file-exists? (format #f "~a/devs/-dev-vda/boot-sector"
                                         (scratch-of 'mbr)))
        #:name "The boot sector is written into the disk's own first block")
      (assert-true (file-exists? (format #f "~a/target/boot/grub/i386-pc/core.img"
                                         (scratch-of 'mbr)))
        #:name "And the core image the boot sector reads is on the boot partition")
      (assert-true (contains? (output-of 'mbr)
                              "the boot sector and its core image are written")
        #:name "The log says both are there")
      (assert-equal #:expect #f
        #:got (file-exists? (format #f "~a/target/boot/efi/EFI" (scratch-of 'mbr)))
        #:name "And an MBR install writes no EFI loader at all"))

    (test "A BIOS Disk Made Of Partitions Knows Which Disk To Boot From"
      ;; The `existing' layout is given partitions and no disk, and the BIOS code
      ;; goes in a disk's first block: the installer asks `lsblk' for the parent
      ;; of the root partition.  Without it an MBR install on that layout dies on
      ;; an empty device name - after the disk has been written.
      (assert-equal #:expect 0
        #:got (exit-status 'mbr #:layout "existing")
        #:name "An MBR install onto partitions you made runs through")
      (assert-true (file-exists? (format #f "~a/devs/-dev-vda/boot-sector"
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
      ;; `parted' writes a table the kernel has not read: /dev/vda1 does not
      ;; exist until something asks it to, and formatting before that probe is
      ;; "no such device or address" on the ESP with the table already written.
      ;; The order is read off the plan, and the run above is where a disk
      ;; enforces it: the fake disk publishes a partition only when it is probed.
      (assert-true (< (step-position 'uefi "mkpart root")
                      (step-position 'uefi "partprobe"))
        #:name "The table is written before the kernel is told about it")
      (assert-true (< (step-position 'uefi "partprobe")
                      (step-position 'uefi "mkfs.vfat"))
        #:name "And the kernel knows the partitions before they are formatted")
      (assert-true (< (step-position 'mbr "mkpart primary")
                      (step-position 'mbr "mkfs.ext4"))
        #:name "An MBR disk is probed before its boot partition is formatted"))

    (test "The Installed System Is Written For The Disk It Found"
      ;; The files the new system boots with are written by the run, from the
      ;; identifiers the disk reported and the answers that were given.
      (assert-true (contains? (installed-file 'uefi "etc/fstab") "/boot/efi")
        #:name "A UEFI fstab mounts the ESP")
      (assert-true (not (contains? (installed-file 'mbr "etc/fstab") "/boot/efi"))
        #:name "An MBR fstab has no ESP to mount")
      (assert-true (contains? (installed-file 'uefi "etc/fstab") "subvol=@home")
        #:name "The subvolumes the layout made are the ones fstab mounts")
      (assert-true (contains? (installed-file 'uefi "etc/sudoers")
                              "# %wheel ALL=(ALL:ALL) ALL")
        #:name "sudo's own file is left as sudo ships it: the rule is a drop-in beside it")
      (assert-equal #:expect "box\n"
        #:got (installed-file 'uefi "etc/hostname")
        #:name "The hostname is the answer the wizard was given")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              "rd.luks.uuid=")
        #:name "The kernel command line names the container by UUID")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              "GRUB_DISTRIBUTOR=\"Heks\"")
        #:name "And the boot menu names this system; grub appends its own GNU/Linux")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              (format #f "GRUB_THEME=\"~a\"" (grub-theme-path)))
        #:name "The theme is the payload's, at the path GRUB reads")
      (assert-true (contains? (installed-file 'uefi "etc/default/grub")
                              "GRUB_TIMEOUT_STYLE=menu")
        #:name "And the menu is always shown, so the rescue entries are found")
      (assert-true (installed-exists? 'uefi "boot/grub/themes/heks/theme.txt")
        #:name "The theme itself is in the installed system")
      (assert-equal #:expect 493
        #:got (installed-perms 'uefi "etc/grub.d/40_custom")
        #:name "And 40_custom is executable, or grub-mkconfig skips it")
      (assert-true (contains? (output-of 'uefi) "the boot menu is themed")
        #:name "The record says the menu it left behind"))

    (test "Each Layout Installs, And Only One Writes A Table"
      ;; The three layouts are three sequences, and the fake disk enforces the
      ;; order they have to run in: the unencrypted one must not touch a
      ;; container, and the existing-partitions one must not write a table or a
      ;; filesystem at all.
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
      ;; A swap file on the root filesystem, written COW-free before anything is
      ;; allocated in it, and a fstab row - which is what Void's stage 1 reads
      ;; when it runs `swapon -a' after the filesystems are mounted.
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
      ;; A hostname that is not in /etc/hosts is a name every program resolves by
      ;; asking the network: a lookup that hangs on a machine with none.
      (assert-equal #:expect "127.0.0.1  localhost\n::1  localhost\n127.0.1.1  box\n"
        #:got (installed-file 'uefi "etc/hosts")
        #:name "The hostname is in /etc/hosts, beside localhost"))

    (test "A Machine Installed Offline Finishes Itself At The First Boot"
      ;; The installer can do nothing about a network that is not there, and the
      ;; person who installed the machine should not have to remember a command
      ;; because of it.  Stage 1 sources the script once per boot, so a failure is
      ;; retried at the next boot and heks-setup removes it when it succeeds.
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
        #:name "An install that finished the desktop leaves none: nothing to finish"))

    (test "The Retry Asks The Network The Way The Wizard Did"
      ;; The retry asked one question - `ping 1.1.1.1' - and ping is the one
      ;; probe a network can refuse while the machine is online: a hotel, a
      ;; campus, an ISP that filters ICMP.  On such a network every boot waited
      ;; ten minutes and gave up, so the machine kept the home the medium carried
      ;; and none of the stores, the tooling or the extras - a desktop that looks
      ;; installed and is not.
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
      ;; wheel and sudoers' %wheel rule are two halves of one permission, so the
      ;; answer writes both or neither.  The rule is a drop-in in sudoers' own
      ;; include directory: sudo's file says `# %wheel ALL=(ALL:ALL) ALL' today
      ;; and something else in the next release, so an edit of it is an edit that
      ;; stops matching without saying so.  It arrives on, and sudo asks for the
      ;; account's own password even then: a NOPASSWD rule would be a machine
      ;; anybody at the keyboard can change.  The image builds the account in
      ;; wheel, which is why the other answer has to take both halves away.
      (assert-true (contains? (output-of 'uefi) "chroot usermod -aG wheel,")
        #:name "The default answer puts the account in wheel")
      (assert-true (contains? (installed-file 'uefi "etc/sudoers.d/10-heks-wheel")
                              "%wheel ALL=(ALL:ALL) ALL")
        #:name "And the rule that makes the group mean something is in the target")
      (assert-true (not (contains? (installed-file 'uefi "etc/sudoers.d/10-heks-wheel")
                                   "NOPASSWD"))
        #:name "Which asks for that account's password")
      (assert-equal #:expect 288
        #:got (installed-perms 'uefi "etc/sudoers.d/10-heks-wheel")
        #:name "0440: sudo reads a sudoers file no other way")
      ;; The payload copies this tree's render, and `cp -a' carries the
      ;; ownership of the account that ran the build - uid 1000, which inside the
      ;; new system is the person who just asked to administer it.  sudo skips an
      ;; include directory that is not root's and says nothing about it, so the
      ;; rule is there and unread and the answer is "not in the sudoers file".
      (assert-true (contains? (output-of 'uefi)
                              (format #f "chown root:root ~a/target/etc/sudoers.d"
                                      (scratch-of 'uefi)))
        #:name "The include directory is handed to root, or sudo never reads the rule in it")
      (assert-equal #:expect 0
        #:got (exit-status 'mbr #:admin "no")
        #:name "An answer of no installs all the same")
      (assert-true (contains? (output-of 'mbr #:admin "no")
                              (format #f "chown root:root ~a/target/etc/sudoers.d"
                                      (scratch-of 'mbr #:admin "no")))
        #:name "And root's on that answer too: the account adds the files, not the directory")
      (assert-true (contains? (output-of 'mbr #:admin "no")
                              "chroot gpasswd -d joe wheel")
        #:name "It takes the account out of the group the image built it in")
      (assert-true (not (contains? (output-of 'mbr #:admin "no") "usermod -aG wheel"))
        #:name "And never adds it back")
      (assert-true (not (installed-exists? 'mbr "etc/sudoers.d/10-heks-wheel"
                                           #:admin "no"))
        #:name "Nor leaves the rule behind for the next account somebody puts in wheel")
      (assert-equal #:expect "# %wheel ALL=(ALL:ALL) ALL\n"
        #:got (installed-file 'mbr "etc/sudoers" #:admin "no")
        #:name "The sudoers it leaves is the one Void ships, wheel commented out"))

    (test "The Clock And The Language Are The Answers, Not The Medium's"
      ;; The payload is a rootfs that carries whatever the image was built with.
      ;; The two answers replace it, which is why they are written after the
      ;; unpacking and not by the build.
      (assert-equal #:expect "LANG=en_US.UTF-8\n"
        #:got (installed-file 'uefi "etc/locale.conf")
        #:name "The language the wizard was given is the one the system speaks")
      (assert-equal #:expect "/usr/share/zoneinfo/Europe/Madrid"
        #:got (installed-link 'uefi "etc/localtime")
        #:name "The clock is the timezone the wizard was given"))

    (test "The New System Is Updated Before The Machine Is Handed Over"
      ;; The payload is a rootfs from the day the medium was built, and the
      ;; repositories have moved since.  With a network the whole system is
      ;; upgraded inside the target, before anybody is handed a login prompt;
      ;; without one it is said and left for heks-setup, because an install that
      ;; waits on a download that cannot happen reads as a broken installer.
      (let* ((script (script)))
        (assert-true (contains? script "chroot \"$target\" xbps-install -Suy")
          #:name "The upgrade runs inside the installed system")
        (assert-true (contains? script "no network: the new system keeps the packages")
          #:name "Offline it is skipped and said so")
        (assert-true (let ((extras (string-contains script "phase 'the extras"))
                           (update (string-contains script "phase 'the update"))
                           (done (string-contains script "phase 'done")))
                       (and extras update done (< extras update) (< update done)))
          #:name "It runs after the extras and before the last screen"))
      (assert-true (not (eq? #f (line-position 'uefi "xbps-install -Suy")))
        #:name "And the fake install runs it, against the online machine it is"))

    (test "The Console Layout Is The Answer, In Void's Own File"
      ;; Void sources /etc/rc.conf in its runit stages and takes the console's
      ;; keymap from KEYMAP there; the session's layout comes from the tree's
      ;; settings, which is why the same answer is written twice.
      (assert-true (contains? (installed-file 'uefi "etc/rc.conf") "KEYMAP=es")
        #:name "The console's keymap is the one the wizard was given"))

    (test "The Answers Travel To The Desktop The Medium Renders"
      ;; The render reads this tree's settings as the account it renders for, so
      ;; the machine's own answers are written where it looks, before it runs:
      ;; otherwise a machine installed in Lisbon gets a desktop in Amsterdam.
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

    (test "The Home Is Handed To The Account, Config Directory And All"
      ;; The render runs *as* the account, and it creates a directory per
      ;; surface under ~/.config: a ~/.config the installer made as root is a
      ;; render that cannot write one of them, and the person's first login ends
      ;; with `error creating config directory "/home/joe/.config/niri":
      ;; Permission denied (os error 13)'.  So the whole directory goes over,
      ;; and it goes over with the ids the *target* gives the account - the name
      ;; was renamed inside the chroot, where only the target's own database
      ;; knows it.
      (assert-true (contains? (output-of 'uefi)
                              "chown -R 1000:1000")
        #:name "The handover carries the account's own ids")
      (assert-true (let ((handed (line-with (output-of 'uefi) "chown -R 1000:1000")))
                     (and handed (contains? handed "/home/joe/.config")))
        #:name "And it names the config directory the render writes in")
      (assert-true (< (line-position 'uefi "chown -R 1000:1000")
                      (line-position 'uefi "heks-setup"))
        #:name "Before anything is rendered as the account"))

    (test "A Hostname And A User Name Are Checked Before They Are Used"
      ;; Both answers become paths, a command line and a file the render reads:
      ;; a quote or a slash in either is an install that stops, or worse.  The
      ;; shapes are the ones the system accepts, checked where they are typed.
      (let* ((script (script)))
        (assert-true (contains? script "is not a hostname")
          #:name "The hostname has a shape and a screen that says so")
        (assert-true (contains? script "is not a user name")
          #:name "So does the account's name")))

    (test "The Rendered Script Parses Before A Medium Runs It"
      ;; The wizard is a template before it is a script, and a quoting mistake in
      ;; it is a medium that boots into a syntax error.  `bash -n' is the check
      ;; that costs nothing and finds it.
      (let ((path (format #f "/tmp/heks-install-~a.sh" (getpid))))
        (call-with-output-file path
                               (lambda (port)
                                 (display (installer-script) port)))
        (assert-equal #:expect 0
          #:got (status:exit-val (system* (find-bash) "-n" path))
          #:name "bash reads heks-install without a complaint")))))

(define (guest-suite)
  (suite "A Machine That Is Somebody's Guest"
    (test "The Hypervisor Is The Task's Own Detection, Not A Second One"
      ;; The wizard is a shell script and the task is a Guile module: both read
      ;; (heks-linux virtual-machine)'s tables, so a medium that asked about a
      ;; hypervisor the task does not know is a question nobody can act on.
      (let* ((dir (format #f "/tmp/heks-installer-guest-~a" (getpid)))
             (dmi (format #f "~a/dmi" dir))
             (bin (format #f "~a/bin" dir))
             (script (format #f "~a/heks-install" dir))
             (driver (format #f "~a/driver.sh" dir))
             (log (format #f "~a/heks-install.log" dir))
             (lock (format #f "~a/heks-install.lock" dir)))
        (system* "rm" "-rf" dir)
        (mkdir dir)
        (mkdir dmi)
        (mkdir bin)
        ;; The wizard refuses to load for anybody but root, which is the right
        ;; answer for a disk and the wrong one for a question: `id' is stubbed,
        ;; the way test/installer/fake-disk.sh stubs the disk.
        (call-with-output-file (format #f "~a/id" bin)
                               (lambda (port)
                                 (display "#!/bin/sh
case \"${1:-}\" in
    -un|-nu) printf 'root\\n' ;;
    *) printf 'uid=0(root) gid=0(root)\\n' ;;
esac
"
                                          port)))
        ;; The script takes its own lock at load, and the toolchain the suite
        ;; runs in has no `flock' on its PATH: the answer to the question is not
        ;; about a lock, so the lock is stubbed rather than installed.
        (call-with-output-file (format #f "~a/flock" bin)
                               (lambda (port)
                                 (display "#!/bin/sh\nexit 0\n" port)))
        (chmod (format #f "~a/flock" bin) #o755)
        (chmod (format #f "~a/id" bin) #o755)
        (for-each (lambda (field)
                    (call-with-output-file (format #f "~a/~a" dmi (car field))
                                           (lambda (port)
                                             (display (cdr field) port))))
                  '(("sys_vendor" . "QEMU") ("product_name" . "Standard PC")))
        (call-with-output-file script
                               (lambda (port)
                                 (parameterize ((installer-log log)
                                                (installer-lock lock)
                                                (virtual-machine-dmi-dir dmi))
                                   (display (installer-script) port))))
        (call-with-output-file driver
                               (lambda (port)
                                 (format port
                                         ". '~a'~%ui=plain~%ask_guest || true~%~
printf 'guest=[%s]\\n' \"${guest:-}\"~%"
                                         script)))
        (let* ((port (open-input-pipe
                      (format #f "printf 'yes\\n\\n' | PATH=~a:$PATH bash ~a 2>&1"
                              bin driver)))
               (output (get-string-all port)))
          (close-pipe port)
          (assert-true (contains? output "guest=[yes]")
            #:name "A KVM guest is asked, and answering yes is remembered")
          (assert-true (contains? output "KVM/QEMU")
            #:name "The question names the hypervisor the way a person reads it")
          (assert-true (contains? output "qemu-ga")
            #:name "And names the packages the task would install"))))

    (test "Bare Metal Is Asked Nothing"
      ;; A question about a hypervisor on a laptop is a question with one answer,
      ;; and a wizard that asks it is a wizard somebody wonders about.
      (assert-true (contains? (script) "ask_guest")
        #:name "The question exists")
      (assert-true (contains? (script) "detect_virtual_machine")
        #:name "and it asks the machine before it asks the person"))

    (test "The Guest Packages Are Installed After The Disk Is Written"
      (let* ((script (script)))
        (assert-true (contains? script "phase 'the guest'")
          #:name "The guest tools are a phase of their own")
        (assert-true (contains? script "xbps-install -S --yes $guest_packages")
          #:name "Installed into the new system, by its own package manager")
        (assert-true (contains? script "heks-setup installs them when the machine has one")
          #:name "And a machine without a network is told what finishes it")
        (assert-true (contains? script "etc/heks-linux/vm-guest-tools")
          #:name "The answer is a file, so a late network cannot undo it")))))

(define (offline-suite)
  (suite "Installing with no network"
    (test "A Medium Without A Resolver Still Installs"
      ;; The failure this replaced: `install -D /etc/resolv.conf' on a machine
      ;; that never got one written - no DHCP, so nothing to copy, and
      ;; NetworkManager's symlink into /run points nowhere - stopped the whole
      ;; install one line before GRUB.  Offline is a supported way to install,
      ;; so the file is written rather than required.
      (let* ((script (script)))
        (assert-true (contains? script "[ -s /etc/resolv.conf ]")
          #:name "The medium's own resolver is copied only when there is one")
        (assert-true (contains? script "nameserver 1.1.1.1")
          #:name "And the new system is given a resolver when there is not")
        (assert-true (contains? script "the medium has no resolver")
          #:name "Saying so in the record")))

    (test "The Stores Are Skipped, Not Attempted, Without A Network"
      ;; heks-setup fetches a few gigabytes.  On an offline machine every one of
      ;; those fetches fails slowly, so the phase is asked about first: ten
      ;; minutes of failing downloads reads as a broken installer, and the
      ;; machine it leaves behind boots all the same.
      (let* ((script (script)))
        (assert-true (contains? script "network_ready")
          #:name "The script asks whether the machine is on the network")
        (assert-true (contains? script "no network: the stores")
          #:name "And says why the desktop is not set up here")
        (assert-true (contains? script "heks-setup $user_name")
          #:name (string-append
                  "Pointing at the command that finishes the job, by hand"
                  " or by the first boot"))))

    (test "The Summary Says What An Offline Install Will Not Do"
      (assert-true (contains? (script) "No network here")
        #:name "The answer the person confirms carries the warning"))

    (test "A Connection Is Counted Even Where Ping Is Blocked"
      ;; A hotel or a campus network that drops ICMP is still a network, and the
      ;; question this answers decides whether the stores are fetched.  The
      ;; manager that made the connection knows; ping is the fallback for a
      ;; network something else brought up.  It is the *same* question the first
      ;; boot's retry asks, and asking it twice was a medium that skipped the
      ;; whole setup on a machine that was online: it asked `nmcli' and then
      ;; ping, and the network refused the ping while it carried HTTPS.
      (assert-true (contains? (script) "nmcli -t -f STATE general")
        #:name "NetworkManager is asked before anything is pinged")
      (assert-true (contains? (script) "curl -fsS")
        #:name "An HTTPS request answers where ICMP is filtered")
      (assert-true (contains? (script) "network_ready() { online; }")
        #:name "And that is the question the first boot asks, once"))))

(define (network-suite)
  (suite "The network, before the disk is written"
    (test "The Wizard Brings A Network Up Instead Of Asking For A Console"
      ;; Two phases fetch - the stores and the extras - and a laptop whose card
      ;; is fine but unjoined finishes offline whether or not anybody wanted
      ;; that.  The medium carries NetworkManager, so the wizard drives it.
      (let* ((script (script)))
        (assert-true (contains? script "ask_network")
          #:name "There is a question for it, and main asks it")
        (assert-true (contains? script "nmcli")
          #:name "It brings the interface up with the manager the medium runs")
        (assert-true (contains? script "device wifi connect")
          #:name "A wireless network is joined, not described")))

    (test "A Machine That Is Already Online Is Not Asked"
      ;; A wired machine gets its lease on its own, and a wizard that stops to
      ;; ask about a network that is already there is a wizard nobody trusts.
      (let* ((script (script)))
        (assert-true (contains? script "network_ready; then")
          #:name "The first thing the question does is ask whether it is needed")
        (assert-true (contains? script "the machine is already on the network")
          #:name "And says so in the record")))

    (test "The Interfaces Offered Are The Ones The Machine Has"
      (let* ((script (script)))
        (assert-true (contains? script "nmcli -t -f DEVICE,TYPE device status")
          #:name "NetworkManager is asked what it sees")
        (assert-true (and (contains? script "ethernet") (contains? script "wifi"))
          #:name "Wired and wireless are the two kinds offered")))

    (test "An Open Network Is One Screen Shorter"
      ;; Joining without a password is tried first: nothing in the wizard has to
      ;; parse what the network's security field says, and a secured network is
      ;; the one that then asks.
      (let* ((script (script)))
        (assert-true (contains? script "device wifi connect \"$ssid\" ifname")
          #:name "The join without a password comes first")
        (assert-true (contains? script "Password for")
          #:name "A secured network is asked for its password")
        (assert-true (contains? script "shortcut: nmcli takes the pre-shared key")
          #:name "And the one place it lands on a command line is written down")))

    (test "A Radio Can Be Off And Still Be There"
      ;; A soft block from the laptop's own key combination looks exactly like a
      ;; machine with no wireless card.
      (assert-true (contains? (script) "rfkill unblock wifi")
        #:name "The wizard unblocks the radio before it scans"))

    (test "The Connection Travels To The Installed System"
      ;; Asking for the wifi password again on a machine that just typed it is
      ;; what makes an install feel unfinished.  Both places NetworkManager keeps
      ;; a profile are read - /etc for one it was told to keep, /run for the one
      ;; it invents for a device - and both land in the new system root-owned and
      ;; private, because a pre-shared key lives in them.
      (assert-true (not (eq? #f (installed-file
                                 'uefi
                                 (string-append
                                  "etc/NetworkManager/system-connections/"
                                  "heks-test.nmconnection"))))
        #:name "The profile the medium kept is in the new system")
      (assert-true (not (eq? #f (installed-file
                                 'uefi
                                 (string-append
                                  "etc/NetworkManager/system-connections/"
                                  "Wired connection 1.nmconnection"))))
        #:name "And so is the one it invented for the cable, space in its name and all")
      (assert-equal #:expect 384
        #:got (installed-perms 'uefi
                               "etc/NetworkManager/system-connections/heks-test.nmconnection")
        #:name "Root-owned and private: 0600, because a password is in the file")
      (assert-true (contains? (output-of 'uefi) "network connection(s) travel")
        #:name "The record says how many travelled")
      (assert-true (contains? (output-of 'uefi) "NetworkManager starts at boot")
        #:name "And the service that reads them is enabled"))

    (test "A Connection That Cannot Be Read Is Said, Not Fatal"
      ;; The copy runs after the disk is partitioned and mounted, so a profile
      ;; the medium cannot read - a file made by a different account, a machine
      ;; whose /etc keeps them private - must not take the install down with it.
      ;; The new system asks for that network again; the disk still gets a boot
      ;; loader.
      (assert-true (contains? (script) "the new system will ask for that network again")
        #:name "The profile is left behind, and the reason is in the record"))))

(define (hand-holding-suite)
  (suite "The wizard says where it is, and how to leave"
    (test "Leaving A Question Before The Disk Is Written Writes Nothing"
      ;; Every screen can be left - Escape in dialog, a closed stdin in the
      ;; plain one - and that used to report the failure a half-written disk
      ;; gets, on a disk nothing had touched.  A cancellation is a way out until
      ;; `work' starts; after it, it is the failure it always was.
      (let ((wizard (script)))
        (assert-true (contains? wizard "nothing has been written")
          #:name "The screen says the disk was not touched")
        (assert-true (contains? wizard "|| cancel")
          #:name "Every question that can be left goes through the one function")
        (assert-equal #:expect 0
          #:got (count-with wizard "die 'cancelled'")
          #:name "And no screen reports a cancellation as a failure")
        (assert-true (contains? wizard "writing=1")
          #:name "The work marks the point after which a cancellation is a failure")))

    (test "The Plan Can Be Changed Or Abandoned Before Anything Is Written"
      ;; The last screen used to be yes or no, and \"no\" was the end: a hostname
      ;; typed wrong meant answering every question again from the reset medium.
      (let ((wizard (script)))
        (assert-true (contains? wizard "install $\"Write the disk")
          #:name "The plan offers to write the disk")
        (assert-true (contains? wizard "change $\"Change an answer")
          #:name "To go back to the questions")
        (assert-true (contains? wizard "quit $\"Quit")
          #:name "Or to leave with nothing written")
        (assert-true (contains? wizard "if ask_summary; then")
          #:name "And the answers are asked again when it is changed")))

    (test "The Plan's Answer Is The Answer That Is Acted On"
      ;; The summary drew its menu and dropped what came back: `choice' was never
      ;; set, and `set -u' stopped the wizard on the one screen that erases a
      ;; disk - after every question, before the disk.  The answer is read back
      ;; the way every other screen reads it.
      (let* ((result (drive-the-wizard
                      "ui_menu() { printf '%s\\n' \"$tag_answer\"; }
network_ready() { return 0; }
layout=luks-btrfs mode=uefi disk=/dev/vda swap=4 hostname=heks
timezone=UTC locale=en_US.UTF-8 keymap=us user_name=anon admin=yes
extras='' guest=no
tag_answer=change
if ask_summary; then printf 'PLAN-TAKEN\\n'; else printf 'PLAN-CHANGED\\n'; fi
tag_answer=install
if ask_summary; then printf 'PLAN-TAKEN\\n'; else printf 'PLAN-CHANGED\\n'; fi"
                      #:name "summary"))
             (status (car result))
             (output (cdr result)))
        (assert-equal #:expect 0
          #:got status
          #:name "The summary screen does not stop the wizard")
        (assert-true (contains? output "PLAN-CHANGED")
          #:name "Changing the plan sends the wizard back to the questions")
        (assert-true (contains? output "PLAN-TAKEN")
          #:name "And taking it goes ahead")))

    (test "The Install Shows Its Log In The Window While It Runs"
      ;; The phases speak to a file, and a `dialog --tailbox' reads that file in
      ;; a window of its own: a person watching an hour of unpacking and
      ;; rebuilding sees it move, and the plain fallback keeps the console.
      (let ((wizard (script))
            (done (string-contains (script) "phase 'done'")))
        (assert-true (contains? wizard "--tailboxbg")
          #:name "The log is drawn in a box that follows the file")
        (assert-true (contains? wizard "stop_log_window")
          #:name "And the box is taken down before a dialog is drawn over it")
        (assert-true (and done
                       (contains? (substring wizard done (string-length wizard))
                                  "stop_log_window"))
          #:name "Taken down in the last phase, before the last screen")))

    (test "Every Phase Says How Long The Install Has Taken"
      (let ((wizard (script)))
        (assert-true (contains? wizard "elapsed()")
          #:name "There is one way to say a duration")
        (assert-true (contains? wizard "phase $steps")
          #:name "And the phase banner carries it")))

    (test "The Screens Can Be Made Readable Before Anything Else Is Asked"
      ;; A wizard is read before it is answered, and not everybody reads a box
      ;; of coloured glyphs the same way: a screen reader reads a line better
      ;; than a frame, and a low-vision reader reads white on black better than
      ;; green on black.  So the first screen after the welcome is how to draw
      ;; the rest, it changes nothing about what is installed, and the answer is
      ;; kept beside the log so a re-run starts the way the last one was read.
      (let ((wizard (script)))
        (assert-true (contains? wizard "ask_accessibility")
          #:name "There is a question for it")
        (assert-true (contains? wizard "$\"Plain text: one line per question, no boxes\"")
          #:name "Plain text screens are one of the answers")
        (assert-true (contains? wizard "$\"High contrast: white ink on black\"")
          #:name "And high contrast is the other")
        (assert-true (contains? wizard "heks-install-ui")
          #:name "The answer is kept for the next run")
        (assert-true (< (string-contains wizard "ask_accessibility\nask_welcome")
                        (string-contains wizard "ask_mode\nask_layout"))
          #:name "Asked before the wizard, not after it")))

    (test "Every Boxed Screen Says What The Keys Do"
      ;; The buttons are drawn by dialog; what a person cannot see is that Tab
      ;; moves and Escape leaves.  One line at the foot of every screen says it,
      ;; in the same place on each of them.
      (let ((wizard (script)))
        (assert-equal #:expect 6
          #:got (count-with wizard "--hline")
          #:name "Each of the six screens carries the line")
        (assert-true (contains? wizard "Esc = leave")
          #:name "And the line says how to get out of one")))

    (test "The Plain Screens Say Where You Are And How To Take The Default"
      (let ((wizard (script)))
        (assert-true (contains? wizard "empty line keeps it")
          #:name "An input says that an empty line keeps the default")))))

(define* (drive-the-wizard body #:key (name "case") (answers '("ERASE")))
  "Run BODY in bash with the rendered wizard sourced, and return (STATUS . OUTPUT).

The wizard enters through `main' only when it is executed, so sourcing it gives
its functions and none of its questions: `ui_input', `ui_msg', `disk_details'
and `cancel' are replaced here, and everything else - the loop that asks again,
the word that is compared, the failure that is printed - is the code the medium
runs.  @var{answers} is the queue the fake input screen reads, one per line, from
a file rather than from an array: a question is asked inside a command
substitution, and a counter kept there would be incremented in a subshell and
forgotten - which is an infinite loop, not a test."
  (let* ((dir (format #f "/tmp/heks-installer-drive-~a-~a" (getpid) name))
         (wizard (format #f "~a/heks-install" dir))
         (driver (format #f "~a/drive" dir))
         (queue (format #f "~a/answers" dir)))
    (system* "rm" "-rf" dir)
    (catch #t (lambda () (mkdir dir)) (lambda arguments #f))
    (call-with-output-file wizard
                           (lambda (port)
                             (parameterize ((installer-target
                                             (format #f "~a/target" dir))
                                            (installer-log
                                             (format #f "~a/log" dir))
                                            (installer-lock
                                             (format #f "~a/lock" dir))
                                            (installer-payload-dir
                                             (format #f "~a/payload" dir)))
                               (display (installer-script) port))))
    (call-with-output-file queue
                           (lambda (port)
                             (for-each (lambda (answer) (format port "~a\n" answer)) answers)))
    (call-with-output-file driver
                           (lambda (port)
                             (format port "#!/bin/bash
# The wizard's functions without the questions.  `id' and `flock' are stubbed
# because the script refuses to run as anybody but root, and a test is nobody;
# the screens are the answers file, read one line per question.
set -uo pipefail
id() { case \"${1:-}\" in -un|-nu) printf 'root\\n' ;; *) printf 'uid=0\\n' ;; esac; }
flock() { :; }
. \"$1\"
queue=~a
ui_input() {
    local answer
    [ -s \"$queue\" ] || return 1
    answer=\"$(sed -n '1p' \"$queue\")\"
    sed -i '1d' \"$queue\"
    printf '%s\\n' \"$answer\"
}
ui_msg() { printf 'MSG: %s\\n' \"$1\"; }
disk_details() { printf 'vda  32 GiB\\n'; }
cancel() { printf 'CANCELLED\\n'; exit 99; }
~a
"
                                     queue body)))
    (let* ((port (open-input-pipe
                  (format #f "~a ~a ~a 2>&1" (find-bash) driver wizard)))
           (output (get-string-all port))
           (status (close-pipe port)))
      (cons (status:exit-val status) output))))

(define (stopped-suite)
  (suite "What A Stopped Wizard Says"
    (test "A Mistyped Confirmation Is Asked Again, Not Taken As An Exit"
      ;; The screen that erases a disk asks for the disk's name, and any answer
      ;; that is not the word used to end the wizard: the console came back with
      ;; a shell on it, nothing written and nothing said.
      (let* ((result (drive-the-wizard
                      "type_confirm /dev/vda
printf 'CONFIRMED\\n'"
                      #:name "confirmation"
                      #:answers '("yes" "ERASE")))
             (status (car result))
             (output (cdr result)))
        (assert-equal #:expect 0
          #:got status
          #:name "The wizard kept going after the wrong word")
        (assert-true (contains? output "CONFIRMED")
          #:name "The word on the second screen is the confirmation")
        (assert-true (contains? output "MSG:")
          #:name "The screen that came back said something")
        (assert-true (contains? output "'yes'")
          #:name "And named the answer it was given")))

    (test "A Failure Says Why Even With The Log Window Up"
      ;; `console_log' is 0 for as long as the tail box is drawing, and the log
      ;; lines a failure wrote went there: the box was the only witness, and a
      ;; console that becomes a shell prompt has to be told why.
      (let* ((result (drive-the-wizard
                      "console_log=0
die 'line 42: mkfs.btrfs -L heks /dev/mapper/cryptroot'"
                      #:name "failure"
                      #:answers '()))
             (status (car result))
             (output (cdr result)))
        (assert-equal #:expect 1
          #:got status
          #:name "A failure is still a failure")
        (assert-true (contains? output "heks-install: the install stopped: line 42")
          #:name "The console is told what stopped, and where")
        (assert-true (contains? output "heks-install: the whole record is")
          #:name "And where the rest of it is written")))

    (test "Nothing Exits The Wizard Because A Question Was Left"
      (let ((wizard (script))
            (console (image-live-installer-service)))
        (assert-true (not (contains? wizard "not confirmed: nothing was written"))
          #:name "A mistyped confirmation is not an exit any more")
        (assert-true (contains? wizard "the confirmation was answered")
          #:name "The retry names the answer that brought it back")
        (assert-true (contains? wizard "|| cancel")
          #:name "Leaving a screen is a cancel, which says nothing was written")
        (assert-true (contains? console "The install stopped before it finished.")
          #:name "The console says why the shell is there")
        (assert-true (contains? console "/var/log/heks-install.log")
          #:name "It names the record")
        (assert-true (contains? console "--noclear")
          #:name "And the getty keeps it on the screen")))))

(define (preflight-suite)
  (suite "Before The Disk Is Written"
    (test "A Payload That Cannot Be Read Stops The Install Before It Erases"
      ;; The worst shape a failure can have: a disk erased, and then the system
      ;; that was going to go on it turns out to be unreadable.
      (let* ((result (refused-run "broken-payload" 'uefi))
             (status (car result))
             (output (cdr result)))
        (assert-true (not (zero? status))
          #:name "The install does not go on")
        (assert-true (contains? output "cannot be read as a tarball")
          #:name "It says the medium is damaged")
        (assert-true (contains? output "in phase 1 (the payload)")
          #:name "And names the phase it stopped in")
        (assert-true (not (contains? output "parted -s"))
          #:name "Nothing on the disk was written")))

    (test "A Disk Something Is Mounted From Is Refused, With The Mountpoint"
      ;; `wipefs' on a mounted device does not fail: it succeeds, and the kernel
      ;; goes on serving the mount from a table that is no longer on the disk.
      (let* ((result (refused-run "busy-disk" 'uefi #:mounted "/mnt/backup"))
             (status (car result))
             (output (cdr result)))
        (assert-true (not (zero? status))
          #:name "The install does not go on")
        (assert-true (contains? output "is in use")
          #:name "It says the disk is in use")
        (assert-true (contains? output "/mnt/backup")
          #:name "And names the mountpoint that is using it")
        (assert-true (not (contains? output "parted -s"))
          #:name "Nothing on the disk was written")))

    (test "A Target Too Small For The System Is Refused, With Both Numbers"
      ;; A copy that stops halfway is the worst place for an install to stop.
      (let* ((result (refused-run "small-disk" 'uefi #:disk-size 4294967296))
             (status (car result))
             (output (cdr result)))
        (assert-true (not (zero? status))
          #:name "The install does not go on")
        (assert-true (contains? output "leaves")
          #:name "It says what the target leaves for the system")
        (assert-true (contains? output "unpacked")
          #:name "And what the system needs")
        (assert-true (not (contains? output "parted -s"))
          #:name "Nothing on the disk was written")))))

(define (proof-suite)
  (suite "After The Disk Is Written"
    (test "A System With No Kernel Is Not Called Installed"
      (let* ((result (refused-run "no-kernel" 'uefi))
             (status (car result))
             (output (cdr result)))
        (assert-true (not (zero? status))
          #:name "The install does not claim to be finished")
        (assert-true (contains? output "MISSING: a kernel in /boot")
          #:name "The proof names what a booting machine needs and does not have")
        (assert-true (contains? output "'the proof'")
          #:name "And says which phase found it")
        (assert-true (contains? output "the target is unmounted again")
          #:name "The machine is left as a second attempt wants it")))

    (test "An Account With No Password Is Not Called Installed"
      ;; Void's `chage' PAM stack is `pam_permit': `chpasswd' without `-c SHA512'
      ;; walks it, returns 0 and writes nothing, and every prompt goes on refusing
      ;; every password.  This is the check that says so.
      (let* ((result (refused-run "no-password" 'uefi))
             (status (car result))
             (output (cdr result)))
        (assert-true (not (zero? status))
          #:name "The install does not claim to be finished")
        (assert-true (contains? output "MISSING: a password on that account")
          #:name "The proof names the password that was never written")))

    (test "An Account That Never Joined Wheel Is Not Called Installed"
      ;; `usermod -aG' is one of the two commands whose failure the install
      ;; forgives, because a payload with a group this tree does not know must
      ;; not end an install that has already written the disk.  A `%wheel' rule
      ;; for an account that is not in wheel is the file sudo reads and finds
      ;; nobody for - the "not in the sudoers file" a person meets at the first
      ;; `sudo' - so the group is the other half of the proof's question and not
      ;; a footnote to it.
      (let* ((result (refused-run "no-wheel" 'uefi))
             (status (car result))
             (output (cdr result)))
        (assert-true (not (zero? status))
          #:name "The install does not claim to be finished")
        (assert-true (contains?
                      output
                      "MISSING: the sudo rule the administration answer asked for")
          #:name "The proof names the administration right the account does not have")))

    (test "The Clock Is The Link The Install Made, Not A Zone This Medium Has"
      ;; `/etc/localtime` is an absolute link into the new system's own zoneinfo,
      ;; so asking from the medium whether it resolves asks the wrong machine -
      ;; which is how a proof that passed here failed on the build host, whose
      ;; zoneinfo has no Europe/Madrid in it.
      (assert-true (contains? (script) "[ -L \"$target/etc/localtime\" ]")
        #:name "The proof asks for the link, and for the file it may point at"))

    (test "A Real Install Passes The Proof And Says What It Spent"
      (let ((output (output-of 'uefi)))
        (assert-true (contains? output "the proof passes")
          #:name "Every check the proof makes passes on a whole system")
        (assert-true (contains? output "what it spent it on:")
          #:name "The record ends with the phases")
        (assert-true (contains? output "  the disk: ")
          #:name "Each with its own duration")))))

(define (spec)
  ;; Every fake install runs once, in one child process, before any suite: the
  ;; runner runs the files concurrently in fibers, and a fork from a fiber blocks
  ;; the scheduler the other fibers are on.  The cases then read what that child
  ;; left behind - a status and an output per case - so asking for a run never
  ;; forks.
  (run-the-installs!)
  (veritas-run (boot-suite) (mount-suite) (layout-suite) (localization-suite)
    (keymap-suite)
    (catalogue-suite)
    (safety-suite)
    (finish-suite)
    (disk-suite) (extras-suite) (guest-suite) (offline-suite) (network-suite)
    (run-suite)
    (stopped-suite)
    (preflight-suite)
    (proof-suite)
    (hand-holding-suite)))
