;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux packages nix).
;;
;; The declaration is data and the installable is one string, so the tests are
;; about those two: an attribute that is not an attribute is refused before it
;; can reach a command line, the prefix is added in exactly one place, and the
;; union is sorted, duplicate-free and reads the category parameters at call
;; time.  Nothing here runs `nix': the suite is hermetic, and the profile is
;; someone's machine rather than the repository.

;;; Code:

(define-module (veritas unit nix-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux packages nix)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (contains? text fragment)
  "Return @code{#t} when @var{text} has @var{fragment} in it."
  (not (eq? #f (string-contains text fragment))))

(define (attributes packages)
  (map nix-package-attribute packages))

(define (attributes-sorted? names)
  (or (null? names)
    (every (lambda (a b)
             (string<=? a b)) names
           (cdr names))))

(define (contains-attribute? names name)
  (not (eq? #f
            (member name names))))

(define (declaration-suite)
  (suite "Package Declarations"
    (test "An Attribute Becomes A Package"
      (assert-true (nix-package? (nix-package "nil"))
        #:name "A declaration produces a package record")
      (assert-equal #:expect "yaml-language-server"
        #:got (nix-package-attribute (nix-package
                                      "yaml-language-server"))
        #:name "The attribute is kept as written"))
    (test "Symbols And Strings Are Both Accepted"
      (assert-equal #:expect "nil"
        #:got (nix-package-attribute (nix-package 'nil))
        #:name "A symbol is coerced to the attribute string")
      (assert-true (string? (nix-package-attribute (nix-package
                                                    "hfsprogs")))
        #:name "Attributes are always strings"))
    (test "Dotted Attribute Paths Are Allowed"
      (assert-true (nix-attribute? "python3Packages.yaml")
        #:name "A set attribute is a valid attribute")
      (assert-true (nix-attribute? "libfoo-unstable")
        #:name "A hyphen is part of an attribute name"))
    (test "Malformed Attributes Are Rejected"
      (assert-equal #:expect #f
        #:got (nix-attribute? "")
        #:name "An empty attribute is not an attribute")
      (assert-equal #:expect #f
        #:got (nix-attribute? "-O2")
        #:name "An attribute may not look like an option")
      (assert-equal #:expect #f
        #:got (nix-attribute? "nixpkgs#nil")
        #:name "The installable prefix is not part of it")
      (assert-error (lambda ()
                      (nix-package "two words"))
        #:name "The constructor refuses whitespace")
      (assert-error (lambda ()
                      (nix-package "nil!"))
        #:name "The constructor refuses punctuation"))))

(define (installable-suite)
  (suite "Installables"
    (test "The Installable Is This Project's Flake"
      (assert-equal #:expect ".#nil"
        #:got (nix-installable (nix-package "nil"))
        #:name
        "An attribute becomes an attribute of the flake at the root")
      (assert-equal #:expect 1
        #:got (length (filter (lambda (character)
                                (char=? character #\#))
                              (string->list
                               (nix-installable
                                (nix-package "nil")))))
        #:name
        "The attribute carries no prefix of its own"))
    (test "A Priority Reaches The Command Line"
      ;; Two packages can ship the same file - kotlin and
      ;; kotlin-language-server both carry lib/annotations-13.0.jar - and
      ;; `nix profile add' refuses the second one unless it is told which copy
      ;; wins.  The declaration says so, so the installer does not have to know
      ;; which pairs collide.
      (assert-equal #:expect
        '("profile" "add" ".#kotlin-language-server" "--priority" "6")
        #:got (nix-add-args (nix-package "kotlin-language-server"
                                         #:priority 6))
        #:name
        "A declared priority becomes the flag `nix profile add' takes")
      (assert-equal #:expect '("profile" "add" ".#nil")
        #:got (nix-add-args (nix-package "nil"))
        #:name "A package with no priority adds no flag")
      (assert-error (lambda ()
                      (nix-package "nil" #:priority "high"))
        #:name "A priority that is not a number is refused")
      (assert-error (lambda ()
                      (nix-package "nil" #:priority 0))
        #:name "A priority is a positive number"))
    (test "The Two Experimental Commands Are On For Every Command"
      ;; `nix profile' and the flake are experimental: a machine whose
      ;; /etc/nix/nix.conf does not say so answers every task with a sentence
      ;; about a feature rather than about a package.  The flags travel with the
      ;; argv, so the tasks do not depend on that file being right - and the
      ;; image's own copy of it is what makes a person's `nix' work by hand.
      (assert-equal #:expect
        '("nix" "--extra-experimental-features" "nix-command flakes"
          "profile" "list")
        #:got (nix-argv "profile" "list")
        #:name "The features come before the subcommand they enable")
      (assert-equal #:expect
        '("nix" "--extra-experimental-features" "nix-command flakes"
          "profile" "add" ".#nil")
        #:got (apply nix-argv (nix-add-args (nix-package "nil")))
        #:name "And an install is the same vector plus its arguments"))
    (test "Every Install Is Given A Deadline"
      ;; A store that stops answering is an install that never finishes: the
      ;; setup that runs it has a desktop to hand over and thirty packages queued
      ;; behind the one that stalled.  Half an hour is a large binary fetched
      ;; from the cache on a link that works, and `-k' takes back a command that
      ;; does not answer its SIGTERM either.
      (assert-equal #:expect
        '("timeout" "-k" "60" "1800" "nix" "--extra-experimental-features"
          "nix-command flakes" "profile" "add" ".#nil")
        #:got (nix-bounded-argv
               (apply nix-argv (nix-add-args (nix-package "nil"))))
        #:name "The install runs behind `timeout', with the deadline in seconds")
      (assert-true (< 900 nix-install-deadline)
        #:name "And the deadline is a generous one: a package can be a build"))))

;;; What `nix profile list' prints, with an element from the registry and one
;;; from a checkout: that difference is the whole question the installer asks,
;;; because the first was pinned by nothing and has to be replaced from the
;;; flake at the root.
(define profile-listing
  (string-append "Name:               gifski\n"
                 "Flake attribute:    legacyPackages.x86_64-linux.gifski\n"
                 "Original flake URL: flake:nixpkgs\n"
                 "Locked flake URL:   https://example.org/nixpkgs.tar.zst\n"
                 "Store paths:        /nix/store/abc-gifski-1.34.0\n"
                 "\n"
                 "Name:               lambdock\n"
                 "Flake attribute:    packages.x86_64-linux.lambdock\n"
                 "Original flake URL: /nix/store/def-source\n"
                 "Locked flake URL:   git+https://example.org/lambdock?rev=123\n"
                 "Store paths:        /nix/store/ghi-lambdock-0.3.3\n"))

(define (profile-suite)
  (suite "The Profile"
    (test "Elements Are Read With Their Origin"
      (assert-equal #:expect '(("gifski" . "flake:nixpkgs")
                               ("lambdock" . "/nix/store/def-source"))
        #:got (nix-profile-elements profile-listing)
        #:name
        "A name and the flake it came from, in the order the listing prints them")
      (assert-equal #:expect '()
        #:got (nix-profile-elements "")
        #:name "A profile that lists nothing answers with nothing"))

    (test "An Element Name Tells You Its Attribute"
      ;; `nix profile add' appends -1, -2 ... when the name is taken, so the
      ;; migration from the registry leaves a profile holding gifski and
      ;; gifski-1 at once.  Both provide gifski.
      (assert-equal #:expect "gifski"
        #:got (nix-profile-name "gifski-1")
        #:name "A numbered element is the attribute it numbers")
      (assert-equal #:expect "gifski"
        #:got (nix-profile-name "gifski")
        #:name "An unnumbered element is its own attribute")
      (assert-equal #:expect "lambdock"
        #:got (nix-profile-name "lambdock")
        #:name
        "A hyphen in the name itself is not a number and is left alone")
      (assert-equal #:expect "python3.11-foo"
        #:got (nix-profile-name "python3.11-foo")
        #:name "So is a digit that is not at the end")
      (assert-equal #:expect "nil"
        #:got (nix-profile-name "nil-12")
        #:name "A suffix of several digits is still a suffix"))

    (test "Copies Of One Package Are Found By Attribute"
      (let ((present '(("gifski" . "flake:nixpkgs")
                       ("gifski-1" . "/nix/store/abc-source")
                       ("lambdock" . "/nix/store/def-source"))))
        (assert-equal #:expect
          '(("gifski" . "flake:nixpkgs")
            ("gifski-1" . "/nix/store/abc-source"))
          #:got (nix-profile-elements-of present "gifski")
          #:name "Both copies of gifski should come back, with their origins")
        (assert-equal #:expect '()
          #:got (nix-profile-elements-of present "undmg")
          #:name "A package the profile does not hold answers with nothing")))

    (test "The Listing Keeps The Feature List One Argument"
      ;; `syscall' runs its line through a shell, so a command built by joining an
      ;; argument vector is a command whose words can split.  The feature list is
      ;; two words and one flag: unquoted, nix read `flakes' as its subcommand and
      ;; answered that it was not one - so a machine whose profile was complete
      ;; printed an error where the listing should have been, and the installer
      ;; treated every package as missing.
      (assert-true (contains? (nix-profile-command) "'nix-command flakes'")
        #:name "The two feature words reach nix as one argument")
      (assert-equal #:expect '()
        #:got (remove (lambda (word)
                        (contains? (nix-profile-command) word))
                      '("'nix'" "'profile'" "'list'"))
        #:name "And every other word is quoted, so none of them can split"))

    (test "The Bold A Coloured Listing Adds Is Not Part Of The Name"
      ;; `nix profile list' prints each element in bold whether or not its
      ;; output is a terminal, `NO_COLOR' and `TERM=dumb' do not stop it, and
      ;; there is no `--color' flag.  A name read with the escape still on it
      ;; matches no attribute, so the installer saw an empty profile and tried
      ;; to install everything again - which is the one thing `nix profile add'
      ;; refuses.
      (let ((escaped (string-append "Name:               \x1b[1mgifski\x1b[0m\n"
                                    "Original flake URL: flake:nixpkgs\n")))
        (assert-equal #:expect '(("gifski" . "flake:nixpkgs"))
          #:got (nix-profile-elements escaped)
          #:name
          "A bolded name should be read as the name, not as its decoration")
        (assert-equal #:expect "gifski"
          #:got (nix-profile-name (caar (nix-profile-elements escaped)))
          #:name "And it should be found by attribute like any other")))))

(define (catalog-suite)
  (suite "Catalog"
    (test "The Union Is Sorted And Duplicate-Free"
      (let* ((packages (heks-linux-nix))
             (names (attributes packages)))
        (assert-true (attributes-sorted? names)
          #:name "Packages are sorted by attribute")
        (assert-equal #:expect (length names)
          #:got (length (delete-duplicates names))
          #:name "No attribute is declared twice")))
    (test "Every Entry Is Installable"
      (assert-true (every (compose nix-attribute? nix-package-attribute)
                          (heks-linux-nix))
        #:name "Every attribute passes the form check"))
    (test "The Language Servers Are Declared"
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "yaml-language-server")
          #:name "YAML is covered where the distribution is not")
        (assert-true (contains-attribute? names "nil")
          #:name "Nix is covered")
        (assert-true (contains-attribute? names "marksman")
          #:name "Markdown is covered")
        (assert-true (contains-attribute?
                      names "vscode-langservers-extracted")
          #:name "JSON, CSS and HTML arrive in one package")))
    (test "The Disk-Image Readers Are Declared"
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "undmg")
          #:name "A .dmg can be unpacked")
        (assert-true (contains-attribute? names "hfsprogs")
          #:name "The HFS+ volume can be inspected")))

    (test "The Rust Tooling No Distribution Carries Is Declared"
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "rust-analyzer")
          #:name "The editor's Rust server is pinned by the flake")
        (assert-true (contains-attribute? names "clippy")
          #:name "The linter is there without a toolchain to add it to")
        (assert-true (contains-attribute? names "rustfmt")
          #:name "So is the formatter")
        (assert-true (contains-attribute? names "cargo-nextest")
          #:name "The test runner is declared")
        (assert-true (contains-attribute? names "cargo-watch")
          #:name "And the watcher")))

    (test "The JVM Tooling No Distribution Carries Is Declared"
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "kotlin")
          #:name "The Kotlin compiler is declared")
        (assert-true (contains-attribute? names "kotlin-language-server")
          #:name "And its language server")
        (assert-true (contains-attribute? names "jdt-language-server")
          #:name "And the Java language server the editor asks")
        (assert-true (contains-attribute? names "clojure-lsp")
          #:name "Clojure's server is declared too")))

    (test "The Database Tooling The Store Can Resolve Is Declared"
      ;; A profile is built from every attribute in the list, so one the store
      ;; cannot resolve stops the profile rather than the package.  mycli, usql
      ;; and duckdb are therefore named and commented in the list, and this case
      ;; holds them out as deliberately as it holds the rest in.
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "pgcli")
          #:name "The PostgreSQL shell is declared")
        (assert-true (contains-attribute? names "dbeaver-bin")
          #:name "The GUI client is declared")
        (assert-true (contains-attribute? names "sqlite-utils")
          #:name "And the SQLite command line")
        (assert-equal #:expect '()
          #:got (filter (lambda (name) (contains-attribute? names name))
                        '("mycli" "usql" "duckdb"))
          #:name "And the three the store cannot resolve stay out of the profile")))

    (test "The Scheme Tooling No Distribution Carries Is Declared"
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "chicken")
          #:name "A second Scheme implementation is available")
        (assert-true (contains-attribute? names "guile-lib")
          #:name "Guile gets the library the distribution does not package")
        (assert-true (contains-attribute? names "guile-ssh")
          #:name "And its SSH module")))

    (test "The Language Servers No Distribution Carries Are Declared"
      ;; A buffer is only as good as the server behind eglot, and neither
      ;; distribution packages these.
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "typescript-language-server")
          #:name "The TypeScript server is declared")
        (assert-true (contains-attribute? names "typescript")
          #:name "The compiler its server drives is declared with it")
        (assert-true (contains-attribute? names "pyright")
          #:name "The Python server is declared")
        ;; No distribution packages the Bash server, so the flake carries it.
        (assert-true (contains-attribute? names "bash-language-server")
          #:name "The Bash server is declared where it still exists")
        (assert-true (contains-attribute? names "mesonlsp")
          #:name "Meson's server is declared for lambdock")
        (assert-true (contains-attribute? names "cmake-language-server")
          #:name "And CMake's")))

    (test "The Python Tooling No Distribution Carries Is Declared"
      (let ((names (attributes (heks-linux-nix))))
        (assert-true (contains-attribute? names "ruff")
          #:name "The formatter and linter the doctor asks for is declared")))

    (test "The Utilities No Distribution Carries Are Declared"
      (let ((names (attributes (heks-linux-nix))))
        ;; OpenTofu, not Terraform: Terraform has been under the BUSL since
        ;; 1.6 and is unfree, which this flake does not carry.  OpenTofu is the
        ;; MPL fork with the same CLI, and Emacs reaches it through
        ;; `terraform-command'.
        (assert-true (contains-attribute? names "opentofu")
          #:name "The Terraform-compatible toolchain is declared")
        (assert-true (contains-attribute? names "mongosh")
          #:name "The MongoDB shell is declared")))))

(define (override-suite)
  (suite "Overrides"
    (test "Category Parameters Are Read At Call Time"
      (parameterize ((heks-linux-disk-image-nix '()))
        (assert-equal #:expect #f
          #:got (contains-attribute?
                 (attributes (heks-linux-nix)) "undmg")
          #:name "An emptied category is observed")))
    (test "An Extra Package Joins The Union"
      (parameterize ((heks-linux-language-server-nix
                      (cons (nix-package "zls")
                            (heks-linux-language-server-nix))))
        (assert-true (contains-attribute?
                      (attributes (heks-linux-nix)) "zls")
          #:name "A machine can add a server of its own")))))

(define (install-cases)
  (suite "A Store That Says No"
    (test "A Package That Will Not Install Is Named, And The Rest Go In"
      ;; The failure that matters is the one that must not stop the script: a
      ;; store whose attribute will not build is one entry in a profile, and the
      ;; setup that runs this has already rendered a desktop.  Walk the list to
      ;; its end, name what failed once on stderr, and answer it to the caller.
      (let* ((tried '())
             (refused "b-two")
             (said (open-output-string))
             (answer
              (parameterize ((current-error-port said))
                (install-nix-package-list
                 (list (nix-package "a-one")
                       (nix-package refused)
                       (nix-package "c-three"))
                 #:available? #t
                 #:sleep (lambda (seconds) #f)
                 #:install (lambda (package)
                             (let ((attribute (nix-package-attribute package)))
                               (set! tried (cons attribute tried))
                               (not (string=? attribute refused))))))))
        (assert-equal #:expect '("a-one" "b-two" "c-three")
          #:got (sort (delete-duplicates tried) string<?)
          #:name "Every package was still offered after one was refused")
        (assert-equal #:expect '("b-two")
          #:got answer
          #:name "The one that failed is the answer, not an error")
        (assert-true (contains? (get-output-string said) "b-two did not install")
          #:name "And it is said on stderr, once")
        (assert-true (contains? (get-output-string said) "maak install-nix-packages")
          #:name "With the command that finishes it")))

    (test "A Package That Stalls Is Asked Twice More, And Then Left Behind"
      ;; `nix profile add' of one attribute that will not finish - a daemon that
      ;; stopped answering, a download that never lands - is the whole task
      ;; waiting: the store is asked again twice, and a package that still says
      ;; no is one entry skipped out of thirty.
      (let* ((tries '())
             (said (open-output-string))
             (answer
              (parameterize ((current-output-port said))
                (install-nix-package-list
                 (list (nix-package "slow")
                       (nix-package "quick"))
                 #:available? #t
                 #:sleep (lambda (seconds) #f)
                 #:install (lambda (package)
                             (let ((attribute (nix-package-attribute package)))
                               (set! tries (cons attribute tries))
                               (string=? attribute "quick")))))))
        (assert-equal #:expect 3
          #:got (length (filter (lambda (attribute)
                                  (string=? attribute "slow"))
                                tries))
          #:name "The one that stalled is tried once and twice more")
        (assert-equal #:expect '("slow")
          #:got answer
          #:name "And then skipped, with the rest of the list installed")
        (assert-true (contains? (get-output-string said) "slow did not install: attempt 1 of 3")
          #:name "The record says which package is being asked again")))

    (test "A Machine With No Store Is A Line, Not A Failure"
      ;; The desktop's programs are Guix's and the distribution's; the store is
      ;; the tooling.  A setup on a machine without it must carry on.
      (let ((said (open-output-string)))
        (assert-equal #:expect '()
          #:got (parameterize ((current-error-port said))
                  (install-nix-package-list (list (nix-package "pgcli"))
                                            #:available? #f))
          #:name "Nothing failed, and nothing was installed")
        (assert-true (contains? (get-output-string said) "nix is not installed")
          #:name "The record says why the profile is short")))))

(define (spec)
  (veritas-run (install-cases)
    (declaration-suite)
    (installable-suite)
    (profile-suite)
    (catalog-suite)
    (override-suite)))
