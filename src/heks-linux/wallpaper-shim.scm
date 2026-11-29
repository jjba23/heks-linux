;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The front end a keybinding runs to choose one picture from the palette's set.
;;
;; Skýla owns the background: it draws it, rotates it, and re-reads its settings
;; file whenever it is saved.  What it does not have is a command-line verb for
;; "set this one", and both a compositor binding and heks-toon's wall view want
;; exactly that.  So this is that verb: it records the choice in the state file
;; the Skýla renderer reads, and re-renders the settings file so the engine
;; picks the new picture up on its own watch.
;;
;; It is a module rather than a generated script because it is logic - which
;; candidate is next, which one is not the one on screen - and logic in a string
;; is logic nobody tests.  The launcher `wallpaper.scm' installs gives it two
;; paths through the environment; everything below is testable in a temporary
;; directory with no session and no compositor.
;;
;; The state file is one absolute path.  It is the single record of the choice:
;; heks-toon reads it to mark the current picture in its grid, and the Skýla
;; renderer reads it back as @code{#:current}.

;;; Code:

(define-module (heks-linux wallpaper-shim)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 rdelim)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux skyla)
  #:export (shim-main
            shim-candidates
            shim-current
            shim-remember!
            shim-step
            shim-random
            main))

(define (shim-list-file)
  (getenv "HEKS_WALLPAPER_LIST"))

(define (shim-state-file)
  (getenv "HEKS_WALLPAPER_STATE"))

(define (shim-candidates)
  "Return the candidate pictures, in the order the list file names them.

A missing list is an empty collection rather than an error: the front end is
reached from a keybinding, and a keybinding that printed a backtrace at a person
would be worse than one that said there is nothing to choose."
  (let ((file (shim-list-file)))
    (if (or (not file) (not (file-exists? file)))
      '()
      (filter (lambda (line)
                (not (string=? line "")))
              (call-with-input-file file
                                    (lambda (port)
                                      (let loop ((lines '()))
                                        (let ((line (read-line port)))
                                          (if (eof-object? line)
                                            (reverse lines)
                                            (loop (cons line lines)))))))))))

(define (shim-current)
  "Return the picture Skýla is showing, or @code{#f}."
  (let ((file (shim-state-file)))
    (if (or (not file) (not (file-exists? file)))
      #f
      (catch #t
             (lambda ()
               (call-with-input-file file
                                     (lambda (port)
                                       (let ((line (read-line port)))
                                         (and (not (eof-object? line))
                                           (not (string=? line ""))
                                           line)))))
             (lambda _ #f)))))

(define (ensure-directory! directory)
  (unless (file-exists? directory)
    (let ((parent (dirname directory)))
      (unless (string=? parent directory)
        (ensure-directory! parent))
      (catch 'system-error
             (lambda () (mkdir directory))
             (lambda _ #t)))))

(define (write-atomically! file contents)
  "Write @var{contents} to @var{file} through a temporary file and a rename."
  (let ((directory (dirname file)))
    (ensure-directory! directory)
    (let* ((port (mkstemp! (string-append file ".XXXXXX")))
           (temporary (port-filename port)))
      (set-port-encoding! port "UTF-8")
      (display contents port)
      (close-port port)
      (chmod temporary #o600)
      (rename-file temporary file))))

(define (reload-engine!)
  "Re-render Skýla's settings so the running engine reads the new picture.

Skýla watches its own settings file; a render is what a save is.  A failure is
reported and swallowed: the state file is already written, and the next `maak
install-skyla' renders the same choice."
  (catch #t
         (lambda ()
           (install-skyla-config)
           #t)
         (lambda (key . args)
           (format (current-error-port)
                   "heks-wallpaper: could not re-render Skýla's settings: ~a~%"
                   key)
           #f)))

(define (shim-remember! path)
  "Record @var{path} as the picture Skýla should show.

The state file is replaced rather than appended, and the write is atomic for the
same reason every other write in this tree is: the engine may re-read the file
the instant it changes."
  (let ((state (shim-state-file)))
    (when state
      (write-atomically! state (string-append path "\n")))
    (reload-engine!)
    path))

(define (shim-step step)
  "Return the candidate @var{step} places after the current one, wrapping.

The walk is over the palette's own set, sorted, so `next' after the last picture
is the first one and calling it twice never lands on the picture already on
screen by accident."
  (let* ((candidates (shim-candidates))
         (count (length candidates))
         (current (shim-current)))
    (cond
      [(zero? count) #f]
      [(not current) (first candidates)]
      [else
        (let ((index (list-index (lambda (candidate)
                                   (string=? candidate current))
                                 candidates)))
          (list-ref candidates
                    (modulo (+ (or index 0) step) count)))])))

(define (shim-random)
  "Return a candidate other than the one on screen.

The entropy comes from @code{/dev/urandom} and falls back to the clock: a
shuffle that repeats the current picture is a key that looks broken."
  (let* ((candidates (shim-candidates))
         (count (length candidates)))
    (cond
      [(zero? count) #f]
      [else
        (let* ((seed (catch #t
                            (lambda ()
                              (call-with-input-file "/dev/urandom"
                                                    (lambda (port)
                                                      (let ((bytes (get-bytevector-n port 4)))
                                                        (+ (* 256 (bytevector-u8-ref bytes 0))
                                                           (bytevector-u8-ref bytes 1))))))
                            (lambda _ (car (cdr (current-time))))))
               (first-pick (list-ref candidates (modulo seed count)))
               (current (shim-current)))
          (if (and (> count 1) (string=? first-pick current))
            (list-ref candidates (modulo (1+ seed) count))
            first-pick))])))

(define (shim-main args)
  "Run one wallpaper command; return an exit status.

The vocabulary is the previous engine's - @code{random}, @code{next},
@code{prev}, @code{restore}, @code{set PATH}, @code{current}, @code{list} - so
a keybinding or a program that called it keeps working after the port.
@code{restore} re-renders the settings without changing the choice."
  (let ((command (if (null? args) "random" (car args))))
    (cond
      [(member command '("-h" "--help" "help"))
       (format #t "heks-wallpaper [random|next|prev|restore|set PATH|current|list]\n")
       0]
      [(string=? command "current")
       (let ((current (shim-current)))
         (format #t "~a~%" (or current ""))
         (if current 0 1))]
      [(string=? command "list")
       (for-each (lambda (candidate)
                   (format #t "~a~%" candidate))
                 (shim-candidates))
       0]
      [(string=? command "restore")
       (reload-engine!)
       0]
      [(string=? command "set")
       (cond
         [(null? (cdr args))
          (format (current-error-port) "heks-wallpaper: set needs a path~%")
          2]
         [(not (file-exists? (cadr args)))
          (format (current-error-port)
                  "heks-wallpaper: no such wallpaper: ~a~%" (cadr args))
          1]
         [else
           (shim-remember! (cadr args))
           (format #t "wallpaper: ~a~%" (cadr args))
           0])]
      [else
        (let ((choice (cond
                        [(string=? command "random") (shim-random)]
                        [(string=? command "next") (shim-step 1)]
                        [(string=? command "prev") (shim-step -1)]
                        [else #f])))
          (cond
            [(not choice)
             (format (current-error-port) "heks-wallpaper: unknown command: ~a~%"
                     command)
             2]
            [else
              (shim-remember! choice)
              (format #t "wallpaper: ~a~%" choice)
              0]))])))

(define (main args)
  "Entry point for @command{heks-wallpaper}; @var{args} is @code{(command-line)}."
  (exit (shim-main (cdr args))))

;;; wallpaper-shim.scm ends here
