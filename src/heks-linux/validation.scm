;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The check a generated file passes before it reaches its target.
;;
;; A desktop whose failure mode is a black screen is a desktop where the file
;; writing is the cheap half.  Niri already knows how to read its own KDL, and
;; each of the collection's programs already knows how to read its own settings,
;; and both are on the machine that is about to be written to: asking them is a
;; subprocess, and not asking them is a session that does not come back after the
;; next login.
;;
;; So this is a table, not a parser.  Each entry says which file it claims, which
;; program validates it, and how that program is called with a candidate path.
;; A file with no entry is written as before - the check is insurance, not a
;; gate that every new surface has to satisfy before it can exist - and a
;; validator that is not installed is skipped rather than treated as a failure,
;; because a machine without Bálkr can still render a Kitty file.
;;
;; The one check that is not a subprocess is Scheme: every generated `.scm' is
;; read with `read', which catches the mistake that actually happens - a render
;; that ended a list early - without needing the program that will later load it.
;;
;;; Code:

(define-module (heks-linux validation)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (json)
  #:export (validate-config-contents
            validator-for
            program-on-path?))

(define (program-on-path? program)
  "Return @code{#t} when @var{program} can be executed from @env{PATH}."
  (let ((path (or (getenv "PATH") "")))
    (any (lambda (directory)
           (let ((candidate (format #f "~a/~a"
                                    (if (string=? directory "")
                                      "."
                                      directory)
                                    program)))
             (and (file-exists? candidate)
               (not (eq? 'directory (stat:type (stat candidate)))))))
         (string-split path #\:))))

(define (which program)
  "Return @var{program} when it is on @env{PATH}, otherwise @code{#f}.

The empty string is kept as the program rather than the absolute path: the
validators are invoked through @code{open-pipe*}, which searches @env{PATH}
itself, and naming the program is what keeps the diagnostic readable."
  (and (program-on-path? program) program))

(define (read-file-or-empty path)
  "Return what @var{path} holds, or the empty string when it cannot be read."
  (catch #t
         (lambda () (call-with-input-file path get-string-all))
         (lambda (key . args) "")))

(define (run-validator program args contents name)
  "Run @var{program} against @var{contents} written to a scratch file named @var{name}.

The validators take a path, not a standard input stream - `niri validate --config'
and `xmllint --noout' both want a file - so the candidate is written beside the
run and removed afterwards.  The scratch file keeps the name it is checked as:
@command{desktop-file-validate} refuses a path that does not end in
@file{.desktop}, so a temp name of its own would make every desktop entry this
tree writes fail the one check that reads them.  What the program says is what
gets reported: a validator's own message names the line, which is the only part
worth printing beside a file that was not written.

Both of the child's streams go to a second scratch file rather than to string
ports.  @code{system*} hands a port it cannot pass to the child to
@file{/dev/null} - so what was written through a string port never came back -
and leaves that descriptor open in this process, one per port, per run.  A render
validates a hundred files in one process, so that was a hundred descriptors
leaked, and the pipeline's suite ran out of them."
  (let* ((path (format #f "/tmp/heks-validate-~a-~a-~a"
                       (getpid) (random 1000000) (basename name)))
         (report-path (string-append path ".report")))
    (call-with-output-file path
                           (lambda (port) (display contents port)))
    (let ((status
           (call-with-output-file report-path
                                  (lambda (report)
                                    (let ((log (current-error-port)))
                                      (parameterize ((current-output-port report)
                                                     (current-error-port report))
                                        (catch #t
                                               (lambda ()
                                                 (apply system* program
                                                        (append args (list path))))
                                               (lambda (key . details)
                                                 (format log
                                                         "validation: could not run ~a: ~a ~a~%"
                                                         program key details)
                                                 #f)))))))
          (said (read-file-or-empty report-path)))
      (for-each (lambda (file)
                  (catch #t (lambda () (delete-file file)) (lambda _ #f)))
                (list path report-path))
      (and status
        (not (zero? status))
        (or (first-line said)
          (format #f "rejected by ~a" (basename program)))))))

(define (first-line text)
  "Return the first non-empty line of @var{text}, trimmed, or #f."
  (let ((lines (filter (lambda (line) (not (string-null? (string-trim-both line))))
                       (string-split text #\newline))))
    (and (pair? lines) (string-trim-both (car lines)))))

(define (scheme-syntax-problem contents)
  "Return a reason when @var{contents} is not readable as Scheme, else #f.

Reading every form is the read half of what a Guile process does with a dotfile -
settings and bridges - and it is the one check that needs nothing installed."
  (catch #t
         (lambda ()
           (call-with-input-string contents
             (lambda (port)
               (let loop ()
                 (let ((form (read port)))
                   (unless (eof-object? form)
                     (loop))))))
           #f)
         (lambda (key . args)
           (format #f "not readable as Scheme (~a)" key))))

(define (json-syntax-problem contents)
  "Return a reason when @var{contents} is not JSON, else #f."
  (catch #t
         (lambda ()
           (json-string->scm contents)
           #f)
         (lambda (key . args)
           (format #f "not readable as JSON (~a)" key))))

;; The collection's programs all read `settings.scm` from their own directory,
;; and each one can print the settings it resolved without opening a surface.
;; The print flag is what makes the check safe: the bare `--config' would start
;; the program, and a validator that starts a bar is a validator that hangs.
(define modular-settings-programs
  '(("auga-lens" "auga-lens" "--print-config" "--config")
    ("balkr" "balkr" "--print-config" "--config")
    ("gagn" "gagn" "--print-cards" "--config")
    ("gna" "gna" "--print-config" "--config")
    ("hittir" "hittir" "--print-style" "--config")
    ("kveld" "kveld" "--print-config" "--config")
    ("loka" "loka" "--print-settings" "--config")
    ("skyla" "skyla" "--print-config" "--config")
    ("vindauga" "vindauga" "--print-config" "--config")))

(define (modular-settings-program directory)
  "Return the validator arguments for @var{directory}'s @file{settings.scm}.

The directory is part of the question: every one of these programs calls its
file @file{settings.scm}, and only the one inside @file{balkr/} is Bálkr's to
read.  The answer is a list beginning with the program, or @code{#f}."
  (and (string? directory)
    (find (lambda (entry)
            (string-suffix? (format #f "/~a" (car entry)) directory))
          modular-settings-programs)))

(define (validator-for name directory)
  "Return the validator @var{name} in @var{directory} is checked with, or #f.

A validator is @code{(KIND PROGRAM . ARGS)}: @code{scheme} and @code{json} are
in-process, and every other kind names a program that is handed the candidate
file."
  (cond
    [(and (string=? name "settings.scm")
       (modular-settings-program directory))
     => (lambda (entry) (cons 'program (cdr entry)))]
    [(string-suffix? ".kdl" name)
     (list 'program "niri" "validate" "--config")]
    [(string-suffix? ".scm" name)
     (list 'scheme)]
    [(string-suffix? ".json" name)
     (list 'json)]
    [(string-suffix? ".xml" name)
     (list 'program "xmllint" "--noout")]
    [(string-suffix? ".sh" name)
     (list 'program "bash" "-n")]
    ;; A session entry or a desktop launcher: `desktop-file-validate' is the
    ;; check that reads one and exits, and it comes with the desktop
    ;; (`desktop-file-utils'), so a machine without it skips the check the way
    ;; it skips niri's.
    ;;
    ;; A Wayland session entry is the exception, and it is the validator's and
    ;; not this tree's: the Desktop Entry spec gives a session file
    ;; `DesktopNames' - the name the login manager sets XDG_CURRENT_DESKTOP
    ;; from - and desktop-file-validate 0.29 does not know the key, so the one
    ;; file that announces itself is refused for announcing itself.  A launcher
    ;; is judged; a session entry has no reader that can.
    [(and (string-suffix? ".desktop" name)
       (not (and (string? directory)
              (string-suffix? "wayland-sessions" directory))))
     (list 'program "desktop-file-validate")]
    [else #f]))

(define (validate-config-contents name directory contents)
  "Return @code{#f} when @var{contents} may be written as @var{name}, else a reason.

@var{directory} is where the file is going, and is only consulted to tell one
program's @file{settings.scm} from another's.  A validator that is not installed
answers @code{#f}: the check is skipped, not failed, so a machine with only part
of the stack still renders the rest."
  (let ((validator (validator-for name directory)))
    (and validator
      (case (car validator)
        [(scheme) (scheme-syntax-problem contents)]
        [(json) (json-syntax-problem contents)]
        [(program)
         (let ((program (which (cadr validator))))
           (and program
             (run-validator program (cddr validator) contents name)))]
        [else #f]))))

;;; validation.scm ends here
