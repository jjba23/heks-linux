;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for the update engine, and for the channels reader it leans on.
;;
;; What is worth pinning here is the table: five package managers, each with the
;; program that has to exist, the query that answers what would change and the
;; commands that change it.  A manager with no check command is a manager whose
;; update cannot be previewed, and a manager with no program is one a machine
;; does not have - both are reported rather than guessed.
;;
;; The reader is fed text instead of a forge, so the suite stays hermetic: what
;; is asserted is which pin belongs to which channel, not whether codeberg is up.

;;; Code:

(define-module (veritas unit updates-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux update)
  #:use-module (heks-linux pins)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define scratch-dir
  (format #f "/tmp/heks-updates-spec-~a" (getpid)))

(define pinned-channels-text
  (string-append "(list (channel\n"
                 "        (name 'guix)\n"
                 "        (url \"https://codeberg.org/guix/guix.git\")\n"
                 "        (branch \"master\")\n"
                 "        (commit \"e65da4f38f68390dba0b2799b7d4651b84ec76cc\"))\n"
                 "      (channel\n"
                 "        (name 'jointhefreeworld)\n"
                 "        (url \"https://github.com/jjba23/guix-jointhefreeworld\")\n"
                 "        (branch \"trunk\")\n"
                 "        (commit \"4f92c2d14bdf692aba3d63a616563f6ae7093165\")))\n"))

(define (pinned-channels-file)
  (catch #t (lambda () (mkdir scratch-dir)) (lambda _ #f))
  (let ((path (format #f "~a/channels.scm" scratch-dir)))
    (call-with-output-file path
                           (lambda (port) (display pinned-channels-text port)))
    path))

(define (manager-table-suite)
  (suite "The manager table"
    (test "Six Sources, Each Named Once"
      (let ((names (map manager-name update-managers)))
        (assert-equal #:expect 6
          #:got (length names)
          #:name "The machine is updated from six sources")
        (assert-equal #:expect (length names)
          #:got (length (delete-duplicates names))
          #:name "Two entries for one manager is one entry too many")))
    (test "Every Manager Names A Program And A Label"
      (assert-equal #:expect '()
        #:got (filter (lambda (manager)
                        (or (null? (manager-programs manager))
                          (not (string? (manager-label manager)))))
                      update-managers)
        #:name "A manager without a program cannot be run"))
    (test "The Order Is Stable"
      ;; xbps first because it is the path, and apt beside the other
      ;; distribution manager: a machine has one of the two, and the other is
      ;; skipped for want of its program.  The editor is last because it is not a
      ;; package manager: it is one program built from its own branch.
      (assert-equal #:expect '(xbps apt flatpak nix guix emacs)
        #:got (map manager-name update-managers)
        #:name "The table is read top to bottom, not raced"))
    (test "The Editor Is Updated From Its Own Tree"
      ;; The editor is master's, built by the recipe the medium ran, so an update
      ;; is a fetch and a recompile of the tree that recipe left behind - and the
      ;; check is what says whether there is anything to recompile.
      (let ((entry (find (lambda (manager)
                           (eq? 'emacs (manager-name manager)))
                         update-managers)))
        (assert-true (if entry #t #f)
          #:name "The editor is in the table")
        (assert-true (and entry (contains? (manager-label entry) "master"))
          #:name "And its label says which branch it follows")
        (assert-true (and entry
                       (any (lambda (argv)
                              (contains? (string-join argv " ")
                                         "heks-emacs-build rebuild"))
                            (manager-commands entry)))
          #:name "The update is the build script's rebuild")
        (assert-true (and entry
                       (any (lambda (argv)
                              (contains? (string-join argv " ")
                                         "HEAD..FETCH_HEAD"))
                            (manager-check entry)))
          #:name "And the check asks the tree what master has that it does not")
        (assert-true (and entry
                       (any (lambda (argv)
                              (contains? (string-join argv " ")
                                         "no build tree"))
                            (manager-check entry)))
          #:name "A machine whose editor came from the medium is told so, not a git error")))

    (test "The Guix Check Names The Option Heks-Pins Has"
      ;; The update table asks heks-pins what the channels are behind by, and
      ;; the check used a subcommand heks-pins has no spelling for: it answered
      ;; "unknown option check" and the Guix row said nothing to do.
      (let ((entry (find (lambda (manager) (eq? 'guix (manager-name manager)))
                         update-managers)))
        (assert-true (if (member '("heks-pins" "--check" "--only"
                                   "guix-channel")
                                 (manager-check entry))
                       #t
                       #f)
          #:name "The check is heks-pins' own --check with the channel kind")))

    (test "A Manager That Succeeds Is Reported Done"
      ;; The status table is a list of rows; a lookup by manager name that did
      ;; not find the row left every state #f, and every update printed "?" and
      ;; failed after the work had already been done.
      (let* ((state (format #f "/tmp/heks-updates-spec-~a" (getpid)))
             (port (open-output-string))
             (fake (manager 'fake
                            #:label "Fake"
                            #:programs '("true")
                            #:check '(("true"))
                            #:commands '(("true"))))
             (managed
              (with-environment
                (list (cons "XDG_STATE_HOME" state))
                (lambda ()
                  (update-all #:only '(fake) #:managers (list fake)
                              #:port port)))))
        (when (file-exists? state) (system* "rm" "-rf" state))
        (list
         (assert-true managed
           #:name "A manager that succeeded makes the update succeed")
         (assert-true (contains? (get-output-string port) "fake done")
           #:name "And the report says it finished"))))))

(define (channel-reader-suite)
  (suite "Channel pins"
    (test "A Channels File Yields One Pin Per Channel"
      (let ((pins (channel-pins (pinned-channels-file))))
        (assert-equal #:expect 2
          #:got (length pins)
          #:name "Two channels, two pins")
        (assert-equal #:expect '("guix" "jointhefreeworld")
          #:got (map pin-name pins)
          #:name "The names come from the file")
        (assert-equal #:expect 'guix-channel
          #:got (pin-kind (car pins))
          #:name "A channel is a channel pin")))
    (test "The Commit Is The Version"
      (assert-equal #:expect "e65da4f38f68390dba0b2799b7d4651b84ec76cc"
        #:got (pin-current (car (channel-pins (pinned-channels-file))))
        #:name "A channel pin is held at a commit"))
    (test "The Remote Is Unknown Until Asked"
      (assert-equal #:expect 'unknown
        #:got (pin-status (car (channel-pins (pinned-channels-file))))
        #:name "Reading a file does not ask the network"))))

(define (spec)
  (veritas-run
    (manager-table-suite)
    (channel-reader-suite)))
