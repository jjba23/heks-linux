;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux polkit): the rule that makes the administration
;; group an administrator at the desk.
;;
;; The file is JavaScript for polkit's engine.  Where gjs is installed - it is the
;; engine polkitd itself uses - the rule is loaded against a mock and asked the
;; questions polkit asks; what is left for a machine without it is the shape: the
;; actions the rule names, that it names nothing else, and that every name it
;; declares is one JavaScript can read.  The last one is not pedantry: a hyphen
;; in a name is a parse error, and a rule that does not parse grants nothing
;; while the dialog goes on asking.

;;; Code:

(define-module (veritas unit polkit-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux polkit)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (how-many haystack needle)
  "Return how many times @var{needle} occurs in @var{haystack}."
  (let loop ((start 0) (count 0))
    (let ((at (string-contains haystack needle start)))
      (if at
        (loop (+ at (string-length needle)) (+ count 1))
        count))))

(define (slurp path)
  "Return the whole of @var{path} as a string."
  (call-with-input-file path get-string-all))

;; gjs is polkit's JavaScript engine, so the rule can be loaded and asked the
;; questions polkit asks rather than only read for the strings it was built from.
;; A rule polkitd cannot parse is a rule that grants nothing, and it fails where
;; nobody looks - the daemon's log - so the parse is a test of its own.
(define gjs-mock
  "var registered = [];
var polkit = { Result: { YES: \"yes\" },
               addRule: function (rule) { registered.push(rule); } };")

(define gjs-checks
  "function subject(groups) {
    return { isInGroup: function (group) { return groups.indexOf(group) !== -1; } };
}
var admin = subject([\"wheel\"]);
var guest = subject([\"users\"]);
var answers = registered.map(function (rule) {
    return [
        rule({ id: \"org.freedesktop.login1.power-off\" }, admin),
        rule({ id: \"org.freedesktop.login1.reboot-multiple-sessions\" }, admin),
        rule({ id: \"org.freedesktop.NetworkManager.network-control\" }, admin),
        rule({ id: \"org.freedesktop.policykit.exec\" }, admin),
        rule({ id: \"org.freedesktop.login1.power-off\" }, guest)
    ];
});
print(JSON.stringify(answers));")

(define (gjs-available?)
  "Return @code{#t} when the suite can run the rule instead of reading it."
  (catch 'system-error
         (lambda ()
           (zero? (status:exit-val
                   (system* "sh" "-c" "command -v gjs >/dev/null 2>&1"))))
         (lambda arguments #f)))

(define (behaviour-suite)
  (suite "The rule under JavaScript"
    (test "It Loads, And Answers Only Its Own Two Families"
      (let* ((path (format #f "/tmp/heks-polkit-spec-~a.js" (getpid)))
             (harness (format #f "~a\n~a\n~a"
                              gjs-mock (polkit-wheel-rules) gjs-checks)))
        (call-with-output-file path
                               (lambda (port) (display harness port)))
        (let* ((port (open-input-pipe (format #f "gjs ~a" path)))
               (out (string-trim-both (get-string-all port)))
               (status (close-pipe port)))
          (delete-file path)
          (assert-equal #:expect 0
            #:got (status:exit-val status)
            #:name "The file is a script gjs loads, not text that looks like one")
          (assert-equal #:expect "[[\"yes\",\"yes\",\"yes\",null,null]]"
            #:got out
            #:name (string-append "Power and the network answer yes for an "
                                  "administrator; anything else, and a guest, "
                                  "answer nothing")))))))

(define (rules-suite)
  (suite "The administration rule"
    (test "It Is polkit's, And Says So"
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "polkit.addRule")
          #:name "The file registers a rule")
        (assert-true (contains? text (polkit-rules-path))
          #:name "And names itself where it is installed")))
    (test "Both Distributions' Administrator Groups Are Named"
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "\"wheel\"")
          #:name "Void's administrator is in wheel")
        (assert-true (contains? text "\"sudo\"")
          #:name "Debian's is in sudo")
        (for-each (lambda (group)
                    (assert-true (contains? text (format #f "~s" group))
                      #:name (format #f "~a is one of the groups the rule reads"
                                     group)))
                  (polkit-admin-groups))))
    (test "Every Power Action Is Granted"
      (let ((text (polkit-wheel-rules)))
        (assert-equal #:expect '()
          #:got (filter (lambda (action) (not (contains? text action)))
                        (polkit-power-actions))
          #:name "Power off, reboot, suspend, hibernate and both sleeps")
        (assert-equal #:expect 6
          #:got (length (filter (lambda (action)
                                  (contains? action "-multiple-sessions"))
                                (polkit-power-actions)))
          #:name "Each with the spelling polkit asks when a second account is on")
        (assert-true (contains? text "heksPowerActions.indexOf(action.id)")
          #:name "And the rule is what reads the list")))
    (test "The Network Is One Right, Not A Menu Of Them"
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "heksNetworkPrefix")
          #:name "The prefix the rule matches is named")
        (assert-true (contains? text "indexOf(heksNetworkPrefix) === 0")
          #:name "And matched from its start, so a look-alike action is not it")))
    (test "The Virtual Machines Are The Administrator's Too"
      ;; libvirt asks polkit before it lets a client talk to the system daemon,
      ;; and its own rule answers the `libvirt' group - which an account that
      ;; installed this desktop is not in.  The same account that turns the
      ;; machine off starts its guests, or `virt-manager' is a window that asks
      ;; for a password nobody set.
      (let ((text (polkit-wheel-rules)))
        (assert-true (contains? text "heksVirtualisationPrefix")
          #:name "The prefix the rule matches is named")
        (assert-true (contains? text "indexOf(heksVirtualisationPrefix) === 0")
          #:name "And matched from its start, so a look-alike action is not it")
        (assert-true (contains? text (polkit-virtualisation-prefix))
          #:name "The namespace is libvirt's own")))
    (test "Every Name It Declares Is A JavaScript Identifier"
      ;; A hyphen is not an identifier character in any ECMAScript grammar, so
      ;; `var heks-admin-groups' is a file polkitd refuses to parse - and a rule
      ;; that does not parse grants nothing, silently, which is the one failure
      ;; this feature cannot have.  The suite asks the text, not the author.
      (let* ((text (polkit-wheel-rules))
             (names (fold-matches (make-regexp "var ([^ =]+) =")
                                  text
                                  '()
                                  (lambda (match names)
                                    (cons (match:substring match 1) names)))))
        (assert-true (pair? names)
          #:name "The rule declares its lists as variables")
        (assert-equal #:expect '()
          #:got (filter (lambda (name)
                          (not (string-match "^[A-Za-z_][A-Za-z0-9_]*$" name)))
                        names)
          #:name "And every one of them is a name JavaScript can read")))
    (test "Nothing Else Is Granted"
      ;; Two grants, one per family, and a `null' on every other path: a third
      ;; `polkit.Result.YES' is a right this rule was not meant to give.
      (let ((text (polkit-wheel-rules)))
        (assert-equal #:expect 3 #:got (how-many text "polkit.Result.YES")
          #:name "The rule answers yes three times, in the three branches")
        (assert-equal #:expect 2 #:got (how-many text "return null;")
          #:name "And no opinion everywhere else, so the distribution's rule stands")
        (assert-true (not (contains? text "polkit.Result.AUTHENTICATION_REQUIRED"))
          #:name "It does not ask for a password itself: that is the next rule's")
        (assert-true (contains? text "subject.isInGroup")
          #:name "The subject's groups are the only thing it reads about them")))))

(define (install-suite)
  (suite "Installing It"
    (test "The File Lands Where polkit Reads It"
      (let* ((dir (format #f "/tmp/heks-polkit-spec-~a" (getpid)))
             (path (format #f "~a/~a" dir (polkit-rules-filename))))
        (system* "rm" "-rf" dir)
        (install-polkit-rules #:dir dir)
        (assert-true (file-exists? path)
          #:name "The file is written")
        (assert-equal #:expect (polkit-wheel-rules) #:got (slurp path)
          #:name "With the text the renderer returned")
        (assert-equal #:expect 420
          #:got (logand #o777 (stat:mode (stat path)))
          #:name "0644: polkitd drops its privileges before it reads the file")
        (assert-equal #:expect "/etc/polkit-1/rules.d/49-heks-wheel.rules"
          #:got (polkit-rules-path)
          #:name "And the path is the one both mediums write to")
        (system* "rm" "-rf" dir))))
  (test "The Task Installs What The Module Renders"
    ;; The task is the one place that spells the privileged paths, and the
    ;; module is the one place that knows them: this is the assertion that
    ;; keeps a rename in one from leaving the other pointing at a file
    ;; nothing renders - or at a predictable name under /tmp, which root would
    ;; install for whoever wrote it.
    (let ((task (slurp "maak.scm")))
      (assert-true (contains? task (polkit-rules-path))
        #:name "The target the task installs to is the module's path")
      (assert-true (contains? task ".cache/heks-linux/polkit")
        #:name "And it stages in the private directory, not a name under /tmp")
      (assert-true (string-suffix? ".cache/heks-linux/polkit"
                                   (polkit-staging-dir))
        #:name "Which is the directory the module names"))))

(define (spec)
  ;; The behavioural case runs where gjs is; the rest of the suite is the same
  ;; either way, so a machine without it still holds the rule to its shape.
  (apply veritas-run
         (append (list (rules-suite) (install-suite))
                 (if (gjs-available?) (list (behaviour-suite)) '()))))
