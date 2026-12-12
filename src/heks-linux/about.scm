;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; @file{heks-about}: what this machine is, in the words the machine uses for
;; itself.
;;
;; It is the first row of the bar's system menu, and the one question every
;; desktop's first row answers.  It is a small GTK dialog rather than a second
;; Rofi menu: the row that opens it is itself a row of a Rofi menu, and two menus
;; at once would race for the keyboard grab.
;;
;; It was a rendered Bash script: an `awk' for the processor, another for the
;; memory, another for the uptime, a `df', a `uname', and two `sed' calls to take
;; the markup back out for the fallbacks.  Every one of those numbers is a
;; function now, so a case asks what this machine's `/proc/meminfo' means instead
;; of running the window and reading its text - and what the window does is three
;; argv vectors: the dialog, the notification, and the fields on standard
;; output.
;;
;; What the module does not do: it does not invent a field.  A machine whose
;; `/proc' does not answer gets `unknown' there, which is a word a person can
;; read and a promise this program can keep.

;;; Code:

(define-module (heks-linux about)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (heks-linux command)
  #:use-module (heks-linux user-settings)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (about-os-release-file
            about-meminfo-file
            about-uptime-file
            about-unknown
            about-rows
            about-os-name
            about-os-release-name
            about-cpu
            about-cpu-text
            about-memory
            about-memory-text
            about-uptime
            about-uptime-text
            about-startup-disk
            about-startup-disk-text
            about-compositor
            about-row-line
            about-header
            about-text
            about-plain-text
            about-dialog-argv
            about-notification-argv
            about-main))

;; The three files a machine answers with, as parameters: a case binds them to a
;; fixture, and a window opens on the machine's own.
(define about-os-release-file
  (make-parameter "/etc/os-release"))

(define about-meminfo-file
  (make-parameter "/proc/meminfo"))

(define about-uptime-file
  (make-parameter "/proc/uptime"))

;; The word a field says when the machine would not answer.  Not an empty string:
;; a dialog with a blank line in it reads as a bug, and a person who sees
;; `unknown' knows which question to ask next.
(define about-unknown
  (make-parameter "unknown"))

(define (about-file-text path)
  "Return the text of @var{path}, or @code{#f} when it cannot be read.

A file that is not there is not an empty file: the difference is what lets the
window say @code{unknown} instead of pretending nothing is set.
  "
  (and (file-exists? path)
    (catch #t
           (lambda () (call-with-input-file path get-string-all))
           (lambda arguments #f))))

;; ===========================================
;; What the machine says about itself
;; ===========================================

(define (about-os-release-name text)
  "Return the pretty name @var{text} of an @file{/etc/os-release} declares.

The file is @code{KEY=value} lines written for exactly this question, and
@code{PRETTY_NAME} is the one a person recognizes; @code{NAME} is the fallback,
and a machine with no file at all runs GNU/Linux.

@example
(about-os-release-name \"PRETTY_NAME=\\\"Debian GNU/Linux 13 (trixie)\\\"\\n\")
@result{} \"Debian GNU/Linux 13 (trixie)\"
@end example"
  (let* ((fields (map (lambda (line)
                        (let ((equals (string-index line #\=)))
                          (and equals
                            (cons (substring line 0 equals)
                                  (string-trim-both
                                   (substring line (+ equals 1) (string-length line))
                                   #\")))))
                      (string-split (or text "") #\newline)))
         (lookup (lambda (key)
                   (let ((field (find (lambda (candidate)
                                        (and candidate (string=? key (car candidate))))
                                      fields)))
                     (and field (not (string-null? (cdr field))) (cdr field))))))
    (or (lookup "PRETTY_NAME") (lookup "NAME") "GNU/Linux")))

(define (about-os-name)
  "Return the name of the system this machine runs.

@example
(about-os-name)
@result{} \"Void Linux\"
@end example"
  (about-os-release-name (about-file-text (about-os-release-file))))

(define (about-cpu-text cpuinfo)
  "Return the processor @var{cpuinfo} describes, or @code{#f} when it names none.

The first @code{model name} line is the whole question: every core repeats it,
and one core's answer is the machine's.

@example
(about-cpu-text \"model name\\t: AMD Ryzen 7 7840U\\n\")
@result{} \"AMD Ryzen 7 7840U\"
@end example"
  (let ((line (find (lambda (candidate)
                      (string-prefix? "model name" candidate))
                    (string-split (or cpuinfo "") #\newline))))
    (and line
      (let ((colon (string-index line #\:)))
        (and colon
          (let ((value (string-trim-both (substring line (+ colon 1)
                                                    (string-length line)))))
            (and (not (string-null? value)) value)))))))

(define (about-cpu)
  "Return the processor this machine has, by name, or its architecture.

@example
(about-cpu)
@result{} \"AMD Ryzen 7 7840U\"
@end example"
  (or (about-cpu-text (about-file-text "/proc/cpuinfo"))
    (command-output '("uname" "-m"))
    (about-unknown)))

(define (about-memory-text meminfo)
  "Return the memory @var{meminfo} reports, in the words the window shows.

The number is what the machine has *used* of what it has: total minus available,
which is the reading a person opening an About window is after.  Both sides are
printed in GiB with one decimal, because a field that says 15.6 is a field a
person can compare with a shop's memory stick.

@example
(about-memory-text \"MemTotal: 16384000 kB\\nMemAvailable: 9830400 kB\\n\")
@result{} \"6.2 GiB of 15.6 GiB\"
@end example"
  (let* ((fields (map (lambda (line)
                        (let ((colon (string-index line #\:)))
                          (and colon
                            (cons (substring line 0 colon)
                                  (string-trim-both
                                   (substring line (+ colon 1)
                                              (string-length line)))))))
                      (string-split (or meminfo "") #\newline)))
         (kilobytes (lambda (key)
                      (let ((field (find (lambda (candidate)
                                           (and candidate (string=? key (car candidate))))
                                         fields)))
                        (and field
                          (string->number
                           (car (string-split (cdr field) #\space)))))))
         (total (kilobytes "MemTotal"))
         (free (kilobytes "MemAvailable")))
    (and (number? total)
      (> total 0)
      (format #f "~,1f GiB of ~,1f GiB"
              (/ (- total (or free total)) 1048576)
              (/ total 1048576)))))

(define (about-memory)
  "Return the memory this machine reports, or @code{unknown}."
  (or (about-memory-text (about-file-text (about-meminfo-file)))
    (about-unknown)))

(define (about-uptime-text uptime)
  "Return the first field of @file{/proc/uptime}, as what it means to a person.

The file is a number of seconds everywhere, which is why @code{uptime -p} is not
asked: the procps of some distributions has never learned the flag, and a field
that reads @code{unknown} on the machine it is describing is worse than no field
at all.  Days and hours are dropped when they are zero, and the minutes are
always there.

@example
(about-uptime-text \"90061.42 12345.00\\n\")
@result{} \"1 days, 1 hours, 1 minutes\"
@end example"
  (let* ((seconds (and uptime
                    (string->number (car (string-split (string-trim-both uptime)
                                                       #\space)))))
         (whole (and (number? seconds) (inexact->exact (floor seconds)))))
    (and whole
      (let* ((days (quotient whole 86400))
             (hours (quotient (remainder whole 86400) 3600))
             (minutes (quotient (remainder whole 3600) 60)))
        (string-append
         (if (> days 0) (format #f "~a days, " days) "")
         (if (or (> days 0) (> hours 0)) (format #f "~a hours, " hours) "")
         (format #f "~a minutes" minutes))))))

(define (about-uptime)
  "Return how long this machine has been up, or @code{unknown}."
  (or (about-uptime-text (about-file-text (about-uptime-file)))
    (about-unknown)))

(define (about-startup-disk-text df)
  "Return the space left on the root filesystem, as @command{df -h} reports it.

@var{df} is the bread of a @code{df -h /} table - one line per filesystem, the
second one being the root.  The reference's About dialog names a startup disk;
this machine reports what the disk it started from has left, which is the same
question asked where the disk is.

@example
(about-startup-disk-text \"Filesystem Size Used Avail Use% Mounted on\\n\
/dev/nvme0n1p3 476G 120G 340G 27% /\\n\")
@result{} \"340G free of 476G\"
@end example"
  (let* ((lines (remove string-null? (string-split (or df "") #\newline)))
         (root (and (pair? lines) (pair? (cdr lines)) (cadr lines)))
         (fields (and root
                   (remove string-null?
                           (string-split (string-trim-both root) #\space)))))
    (and fields
      (>= (length fields) 4)
      (let ((size (list-ref fields 1))
            (available (list-ref fields 3)))
        (and (not (string-null? available))
          (format #f "~a free of ~a" available size))))))

(define (about-startup-disk)
  "Return the space left on the root filesystem, or @code{unknown}."
  (or (about-startup-disk-text (command-output '("df" "-h" "/")))
    (about-unknown)))

(define (about-compositor)
  "Return the compositor's own version line, or @command{niri}.

The window is the bar's, and the bar this tree renders for a tiling session runs
beside Niri: a machine whose compositor does not answer is a Niri machine that has
not been updated, which is what the old script assumed too.
  "
  (or (command-output '("niri" "--version")) "niri"))

;; ===========================================
;; The window
;; ===========================================

(define (about-rows)
  "Return the window's fields, one @code{(@var{label} . @var{value})} each.

The order is the reference's About dialog: what the machine is made of, what it
is running, and how long for.

@example
(about-rows)
@result{} ((\"Processor\" . \"AMD Ryzen 7 7840U\") (\"Memory\" . \"6.2 GiB of 15.6 GiB\") ...)
@end example"
  (list (cons "Processor" (about-cpu))
        (cons "Memory" (about-memory))
        (cons "Startup Disk" (about-startup-disk))
        (cons "Kernel" (or (command-output '("uname" "-sr")) (about-unknown)))
        (cons "Compositor" (about-compositor))
        (cons "Palette" (symbol->string (heks-linux-palette)))
        (cons "Uptime" (about-uptime))))

(define (about-row-line row markup?)
  "Return @var{row} as one line, with its label bold when @var{markup?}.

The reference's dialog puts the label and the value on one line - the label bold,
the value in the same face and size as everything else - and that is the whole
difference between a dialog that reads and a table of fields.

@example
(about-row-line (cons \"Kernel\" \"6.12.4\") #f)
@result{} \"Kernel  6.12.4\"
@end example"
  (if markup?
    (format #f "<b>~a</b>  ~a" (car row) (cdr row))
    (format #f "~a  ~a" (car row) (cdr row))))

(define (about-header)
  "Return the window's headline: what this machine is, and who is at it.

The name is the desktop's own and not the distribution's: the dialog is about the
desktop a person is sitting in, and the distribution is the second line's news.

The second line is the machine: the distribution, a dash, and whoever is at it.

@example
(about-header)
@result{} \"<span size='x-large'><b>Heks GNU/Linux</b></span>\\n...\"
@end example"
  (format #f "<span size='x-large'><b>Heks GNU/Linux</b></span>
<span size='small'>~a — ~a@~a</span>"
          (about-os-name)
          (or (getenv "USER") (command-output '("id" "-un")) "user")
          (or (gethostname) (about-unknown))))

(define* (about-text #:key (rows (about-rows)))
  "Return the whole dialog's text, as the markup @command{zenity} draws."
  (format #f "~a~%~%~a"
          (about-header)
          (string-join (map (lambda (row) (about-row-line row #t)) rows)
                       "\n")))

(define* (about-plain-text #:key (rows (about-rows)))
  "Return the fields without their markup, for a notification or a terminal.

A notification showing @code{<b>} tags is a fallback that reads as a bug, so the
same rows are written twice rather than stripped back out of the markup.
  "
  (string-join (map (lambda (row) (about-row-line row #f)) rows) "\n"))

(define* (about-dialog-argv text)
  "Return the @command{zenity} command that draws @var{text}.

The width and @option{--no-wrap} are the reference's: the fields are short, and a
dialog that wraps them is a dialog read twice.
  "
  (list "zenity" "--info"
        "--title=About This Heks"
        "--width=420"
        "--no-wrap"
        (format #f "--text=~a" text)))

(define (about-notification-argv text)
  "Return the notification that says what the dialog would have shown."
  (list "fyi" "-i" "applications-system-symbolic" "-a" "Heks Linux"
        "About This Heks"
        text))

(define* (about-main args #:key (port (current-output-port)))
  "Show what this machine is, with the best tool the machine has, and exit 0.

@var{args} is @code{(command-line)} and is not read.

Three answers, in the order of how good they look: the GTK dialog this desktop
uses, started detached so the row that opened it is done with it; the notification
daemon, with the fields and no markup; and the fields on standard output, which is
what a machine with no graphical program at all gets.  The row is never a click
that does nothing.

@example
(about-main '(\"heks-about\"))
@end example"
  (cond
    [(command-on-path? "zenity")
     (command-run (command-spawn-argv (about-dialog-argv (about-text))))
     (exit 0)]
    [(command-on-path? "fyi")
     (command-capture (about-notification-argv (about-plain-text)))
     (exit 0)]
    [else
      (format port "~a~%" (about-plain-text))
      (exit 0)]))

;;; about.scm ends here
