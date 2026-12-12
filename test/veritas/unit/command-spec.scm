;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux command), the one place this tree runs a program.
;;
;; Every case here runs something.  The module exists because a string assertion
;; cannot see the argument vector a program was handed: a name with a space in it
;; becomes two arguments when a shell reads the line, and the failure is invisible
;; in the source.  So the cases run real programs and read what arrived - a
;; @command{printf} whose format shows each argument is a program that says how
;; many words it was given.
;;
;; What a substring assertion would have passed: @code{command-line-text} reads
;; correctly for an argument with a space in it, and that is the call which runs
;; nothing.  The case that matters is the one that runs it.

;;; Code:

(define-module (veritas unit command-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux command)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 textual-ports)
  #:export (spec))

(define command-test-suite
  (suite "command test suite"
    (test "A Program Is Found On The Path Or It Is Not"
      (assert-true (command-on-path? "sh") #:name "sh is on every path")
      (assert-true (not (command-on-path? "heks-no-such-program-anywhere"))
        #:name "a program that is not there is not found"))

    (test "A Word The Shell Would Leave Alone Is Not Quoted"
      (assert-equal #:expect "/dev/vda3"
        #:got (command-word "/dev/vda3")
        #:name "a device path reads as it is")
      (assert-equal #:expect "/usr/share/kbd/keymaps/i386/qwerty/us.map.gz"
        #:got (command-word "/usr/share/kbd/keymaps/i386/qwerty/us.map.gz")
        #:name "slashes, dots and dashes need no quoting"))

    (test "A Word With A Space In It Is One Word"
      (assert-equal #:expect "'My Documents'"
        #:got (command-word "My Documents")
        #:name "a path with a space is quoted")
      (assert-equal #:expect "'it'\\''s'"
        #:got (command-word "it's")
        #:name "a quote inside a word is closed, escaped and reopened")
      (assert-equal #:expect "''"
        #:got (command-word "")
        #:name "an empty word is still a word"))

    (test "The Record Reads Like The Command That Ran"
      (assert-equal #:expect "mount /dev/vda2 '/mnt/my boot'"
        #:got (command-line-text '("mount" "/dev/vda2" "/mnt/my boot"))
        #:name "the record quotes what a person would have had to quote"))

    (test "The Exit Status Is The Program's Own"
      (assert-equal #:expect 0
        #:got (command-run '("sh" "-c" "exit 0"))
        #:name "a program that succeeds answers zero")
      (assert-equal #:expect 3
        #:got (command-run '("sh" "-c" "exit 3"))
        #:name "a program's own status is the one the caller checks"))

    (test "An Argument Reaches The Program As One Word"
      (assert-equal #:expect '(0 . "[two words]")
        #:got (command-capture '("printf" "[%s]" "two words"))
        #:name "the space is inside the argument, not between two of them")
      (assert-equal #:expect '(0 . "[one][two]")
        #:got (command-capture '("printf" "[%s]" "one" "two"))
        #:name "two arguments are two words - the format says which happened"))

    (test "Capturing Reads What The Program Printed"
      (assert-equal #:expect '(0 . "hi")
        #:got (command-capture '("printf" "hi"))
        #:name "the output and the status travel together")
      (assert-equal #:expect '(1 . "")
        #:got (command-capture '("sh" "-c" "exit 1"))
        #:name "a failure still answers with what it printed")
      (assert-equal #:expect 127
        #:got (car (command-capture '("heks-no-such-program-anywhere")))
        #:name "a program that is not there is a failure, not a crash"))

    (test "A Failure On Standard Error Is Not The Answer"
      (assert-equal #:expect "out\n"
        #:got (cdr (command-capture '("sh" "-c" "echo out; echo err >&2")))
        #:name "standard error does not land in the captured output"))

    (test "A Probe That Failed Is Not An Empty Answer"
      (assert-equal #:expect "hi"
        #:got (command-output '("printf" "hi\n"))
        #:name "the newline a line-oriented program ends with is dropped")
      (assert-true (not (command-output '("false")))
        #:name "a probe that failed answers #f, not an empty string")
      (assert-equal #:expect "not here"
        #:got (command-output '("printf" "not here"))
        #:name "a probe that answered answers"))

    (test "A Program That Reads Its List From Stdin Is Handed One"
      ;; Rofi's `-dmenu' reads its rows on standard input, and a menu written in
      ;; Scheme has to hand them over.  The break a text assertion cannot see: a
      ;; capture that inherits stdin looks identical and waits for a keyboard
      ;; nobody is at.
      (assert-equal #:expect '(0 . "hello\n")
        #:got (command-capture '("sh" "-c" "read x; echo \"$x\"")
                               #:input "hello\n")
        #:name "The program reads what it was handed")
      (assert-equal #:expect '(0 . "a\nb\n")
        #:got (command-capture '("cat") #:input "a\nb\n")
        #:name "Every line of it, in order")
      (assert-equal #:expect '(0 . "")
        #:got (command-capture '("cat") #:input "")
        #:name "Empty input is a closed stdin, not an inherited one")
      (assert-equal #:expect '(0 . "out\n")
        #:got (command-capture '("sh" "-c" "echo out; echo err >&2")
                               #:input "")
        #:name "And the noise the program printed is still silenced"))

    (test "A Program That Is Spawned Is Started In A Session Of Its Own"
      ;; The break: a menu's row run in the foreground keeps writing into the
      ;; pipe Rofi reads its rows from, and a hook's player dies when the hook
      ;; exits.  The shell line is one constant; the command after it is a list.
      (assert-equal #:expect
        '("sh" "-c" "exec setsid \"$@\" >/dev/null 2>&1 &" "heks"
          "skyla" "pick")
        #:got (command-spawn-argv '("skyla" "pick"))
        #:name "Nothing printed, and nothing inherits the caller's pipe")
      (assert-equal #:expect
        '("sh" "-c" "exec setsid \"$@\" >'/tmp/my log' 2>&1 &" "heks"
          "mpv" "--no-video" "https://example/radio.opus")
        #:got (command-spawn-argv '("mpv" "--no-video"
                                    "https://example/radio.opus")
                                  #:log "/tmp/my log")
        #:name "A log with a space in it is one word for the shell that opens it"))

    (test "A List Of Lines Has No Blank Rows"
      (assert-equal #:expect '("a" "b")
        #:got (command-lines '("printf" "a\n\nb\n"))
        #:name "the blank line between two rows is not a row")
      (assert-equal #:expect '()
        #:got (command-lines '("true"))
        #:name "a program that printed nothing is a list of nothing"))

    (test "A Program Whose Output Is A Log File Says So There"
      ;; The break: a caller that wants both streams kept - the theme render, whose
      ;; failure notification points a person at the file - reached for a shell
      ;; line with a redirection in it.  The status is still the program's, and the
      ;; file holds what it said on both streams.
      (let ((log (format #f "~a/command-spec-~a.log"
                         (or (getenv "TMPDIR") "/tmp") (getpid))))
        (dynamic-wind
          (lambda () #f)
          (lambda ()
            (assert-equal #:expect 0
              #:got (command-run-to-file
                     (list "sh" "-c" "echo out; echo err >&2")
                     log)
              #:name "The status is the program's, as command-run answers it")
            (assert-equal #:expect "out\nerr\n"
              #:got (call-with-input-file log get-string-all)
              #:name "And both streams landed in the file, in order"))
          (lambda ()
            (catch #t (lambda () (delete-file log)) (lambda keys #f))))))))

(define (spec)
  (veritas-run command-test-suite))
