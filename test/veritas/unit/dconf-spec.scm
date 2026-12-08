;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux dconf): the nested setting flattener and the
;; writer script contents.

;;; Code:

(define-module (veritas unit dconf-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux dconf)
  #:use-module (heks-linux user-settings)
  #:export (spec))

;; A small stand-in for a generated dconf settings tree.
(define dconf-fixture
  (list (list "/org/gnome/desktop/interface"
              (cons 'gtk-key-theme "'Emacs'")
              (cons 'cursor-size 24)
              (cons 'enable-animations 'true))))

(define expected-dconf-writer-commands
  (list
   (string-append "echo \"/org/gnome/desktop/interface/gtk-key-theme --> 'Emacs'\""
                  " && dconf write \"/org/gnome/desktop/interface/gtk-key-theme\""
                  " \"'Emacs'\"")
   (string-append "echo \"/org/gnome/desktop/interface/cursor-size --> 24\""
                  " && dconf write \"/org/gnome/desktop/interface/cursor-size\""
                  " \"24\"")
   (string-append "echo \"/org/gnome/desktop/interface/enable-animations --> true\""
                  " && dconf write \"/org/gnome/desktop/interface/enable-animations\""
                  " \"true\"")))

(define (render-dconf-settings)
  "Render every Heks Linux dconf key as one newline separated string."
  (string-join (mk-nested-dconf-writer-commands (heks-linux-dconf-settings))
               "\n"))

(define (rendered? fragment)
  "Whether @var{fragment} appears in the rendered dconf writer commands."
  (not (eq? #f (string-contains (render-dconf-settings) fragment))))

(define dconf-test-suite
  (suite "dconf test suite"
    (test "mk-nested-dconf-writer-commands"
      (assert-equal #:got (mk-nested-dconf-writer-commands
                           dconf-fixture)
        #:expect expected-dconf-writer-commands
        #:name
        "Nested settings should flatten into dconf write commands"))

    (test "Heks settings are namespaced and complete"
      (assert-true (rendered? "\"/heks-linux/lang\"")
        #:name
        "The language should be written under /heks-linux")
      (assert-true (rendered? "\"/heks-linux/palette\"")
        #:name "The palette should be exported to dconf")
      (assert-true (rendered? "\"/heks-linux/mono-font\"")
        #:name "The mono font should be exported to dconf"))

    (test "caps-to-ctrl follows its parameter"
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-caps-to-ctrl? #f))
                                   (render-dconf-settings))
                                 "/heks-linux/caps-to-ctrl\" \"false\"")))
        #:name
        "Disabling caps-to-ctrl must write false, not a hardcoded true")
      (assert-true (not (eq? #f (string-contains
                                 (parameterize ((heks-linux-caps-to-ctrl? #t))
                                   (render-dconf-settings))
                                 "/heks-linux/caps-to-ctrl\" \"true\"")))
        #:name
        "Enabling caps-to-ctrl must write true"))))

(define (writing-the-settings)
  (suite "The Writer, Executed"
    (test "Every Setting Reaches Dconf As One Typed Argument"
      ;; The break: a value that a shell re-splits.  The generated lines quoted
      ;; the values and the paths, and this is the case that says so: each write
      ;; is one path argument and one value argument, whatever the value holds.
      (let* ((machine (test-machine "dconf-writer"))
             (script (parameterize ((heks-linux-clone-dir "~/my code")
                                    (heks-linux-palette 'nord))
                       (render-script! machine "write-heks-linux-dconf-settings"
                                       (dconf-writer-script))))
             (run (machine-run machine script '()
                               #:stubs '(("dconf" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The writer runs")
        (let ((writes (filter (lambda (call)
                                (equal? (car call) "dconf"))
                              (machine-calls machine))))
          (assert-equal #:expect (apply + (map length
                                               (flatten-dconf-settings
                                                (heks-linux-dconf-settings))))
            #:got (length writes)
            #:name "One write per setting the tree declares")
          (assert-true (not (eq? #f (member '("dconf" "write" "/heks-linux/palette"
                                              "'nord'")
                                            writes)))
            #:name "The palette is written as the quoted value dconf reads")
          (assert-true (not (eq? #f (member '("dconf" "write" "/heks-linux/clone-dir"
                                              "'~/my code'")
                                            writes)))
            #:name "A path with a space in it stays one argument"))))

    (test "Running It By Hand Says What It Is Setting"
      ;; The echo before each write is the reason this program is readable: it
      ;; is what a person runs to see what a machine is set to.
      (let* ((machine (test-machine "dconf-trace"))
             (script (render-script! machine "write-heks-linux-dconf-settings"
                                     (dconf-writer-script)))
             (run (machine-run machine script '()
                               #:stubs '(("dconf" "exit 0")))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The writer runs")
        (assert-true (not (eq? #f (string-contains (cdr run) "/heks-linux/lang --> ")))
          #:name "Each key is named on the way past")))))

(define (spec)
  (veritas-run dconf-test-suite (writing-the-settings)))
