;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux image).
;;
;; The build is a directory of shell scripts and a package list, so what can be
;; checked is what a reader of those files would check: that the packages name a
;; session rather than a distribution's idea of one, that the prompt on the
;; image is the one (heks-linux greeter) names, that the services are enabled
;; the way Void enables them, and that nothing from the openSUSE era survives.
;; No test here has run void-mklive; that is what a build machine is for.

;; IMPORTANT contributor note:
;;
;; `assert-true' and friends are *pure constructors*: they return a closure
;; that the veritas runner later applies to a context.  When such a call sits in
;; a non-final position of a body (typically inside a `let'), its return value
;; is unused and Guile's optimizer deletes the call entirely, so the assertion
;; silently never runs.  Always pass assertions as direct arguments to `test',
;; as this file does.

;;; Code:

(define-module (veritas unit image-spec)
  #:use-module (veritas veritas)
  #:use-module (heks-linux image)
  #:use-module (heks-linux render)
  #:use-module (heks-linux containers)
  #:use-module (heks-linux polkit)
  #:use-module (heks-linux emacs)
  #:use-module (heks-linux greeter)
  #:use-module (heks-linux grub)
  #:use-module (heks-linux logging)
  #:use-module (heks-linux boot)
  #:use-module (heks-linux platform)
  #:use-module (heks-linux services)
  #:use-module (heks-linux snapshots)
  #:use-module (heks-linux upgrade)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux model)
  #:use-module (heks-linux packages collection)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in the string @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (mentions-any? text needles)
  "Return the first of @var{needles} that occurs in @var{text}, or @code{#f}."
  (find (lambda (needle) (contains? text needle)) needles))

(define (occurrences text needle)
  "Return how many times @var{needle} occurs in @var{text}."
  (let loop ((at 0) (count 0))
    (let ((found (string-contains text needle at)))
      (if found
        (loop (+ found (string-length needle)) (+ count 1))
        count))))

(define (name-character? char)
  "Return @code{#t} when @var{char} can be part of a shell variable's name."
  (or (char-alphabetic? char) (char-numeric? char) (char=? char #\_)))

(define (shell-variables-read text)
  "Return every variable @var{text} reads by bare name, without duplicates.

@code{${name:-default}} is left out: the default answers @code{set -u}, so that
form cannot stop a script.  @code{$1} and @code{$@} are not names and are left
out with it."
  (let loop ((index 0) (found '()))
    (let ((at (string-index text #\$ index)))
      (if at
        (let ((next (and (< (+ at 1) (string-length text))
                      (string-ref text (+ at 1)))))
          (cond
            ;; ${name} is a read; ${name:-default} is a read that cannot be
            ;; unbound, so only the first form is one.
            [(and next (char=? next #\{))
             (let* ((start (+ at 2))
                    (stop (string-index text #\} start))
                    (body (and stop (substring text start stop)))
                    (colon (and body (string-index body #\:)))
                    (name (and body (substring body 0 (or colon (string-length body))))))
               (loop (min (string-length text) (1+ (or stop at)))
                     (if (and name (> (string-length name) 0)
                           (not colon)
                           (every name-character? (string->list name)))
                       (cons name found)
                       found)))]
            [(and next (name-character? next) (not (char-numeric? next)))
             (let ((stop (or (string-index text
                                           (lambda (char) (not (name-character? char)))
                                           (+ at 1))
                           (string-length text))))
               (loop stop (cons (substring text (+ at 1) stop) found)))]
            [else (loop (+ at 1) found)]))
        (reverse (delete-duplicates found))))))

(define (shell-variables-set text)
  "Return every name @var{text} gives a value: an assignment, a `for', a `read'."
  (delete-duplicates
   (append (fold-matches "(^|[^A-Za-z_0-9-])([A-Za-z_][A-Za-z_0-9]*)=" text '()
                         (lambda (match found)
                           (cons (match:substring match 2) found)))
           (fold-matches "for[ \t]+([A-Za-z_][A-Za-z_0-9]*)[ \t]+in" text '()
                         (lambda (match found)
                           (cons (match:substring match 1) found)))
           (fold-matches "read[ \t]+(-[a-zA-Z]+[ \t]+)*([A-Za-z_][A-Za-z_0-9]*)" text '()
                         (lambda (match found)
                           (cons (match:substring match 2) found))))))

;; The names bash itself answers for: a script that reads one of these is not
;; reading something nobody set.
(define bash-provided-variables
  '("BASH_COMMAND" "EUID" "HOME" "IFS" "LINENO" "OLDPWD" "PATH" "PPID" "PWD"
    "RANDOM" "SECONDS" "SHELL" "UID" "USER"))

(define (shell-code-only text)
  "Return @var{text} with its comments cut away.

A `#' begins a comment where a word begins, and the shell reads nothing after it,
so a `$name' there is documentation and not a read.  Stripping it keeps a comment
that names a variable from being reported as an unbound one.

shortcut: a `#' inside a quoted string is cut as well; the build's scripts quote
none, and a mistake here can only hide a read, never invent one."
  (let loop ((index 0) (start 0) (lines '()))
    (let ((newline (string-index text #\newline index)))
      (let* ((line (substring text start (or newline (string-length text))))
             (hash (string-index line #\#))
             (kept (if (and hash
                         (or (zero? hash)
                           (char-whitespace? (string-ref line (1- hash)))))
                     (substring line 0 hash)
                     line))
             (lines (cons kept lines)))
        (if newline
          (loop (1+ newline) (1+ newline) lines)
          (string-join (reverse lines) "\n"))))))

(define (unbound-variables text)
  "Return the variables @var{text} reads and never sets.

The configuration phase runs inside the target with @code{set -u}, and it is
written by a renderer: a name it reads and the renderer forgets to give it stops
the build in the middle of a phase, after an hour of downloads, with
@code{home: unbound variable} and nothing else to say.  A test that only asks
whether the script parses (`bash -n') answers yes to that one."
  (let* ((code (shell-code-only text))
         (set (shell-variables-set code)))
    (filter (lambda (name)
              (not (or (member name set) (member name bash-provided-variables))))
            (shell-variables-read code))))

(define (packaged? name)
  "Return @code{#t} when the image carries @var{name}, exactly."
  (not (eq? #f (member name (image-packages)))))

(define (text-of name)
  "Return the rendered contents of @var{name} from the build."
  (let ((entry (assoc name (image-description))))
    (and entry (cdr entry))))

(define (all-build-text)
  "Return every file the build is made of, concatenated.

The failure this guards against is a leftover: a word from the old build in a
script nobody reads, which the next person copies into the new one."
  (string-join (map cdr (image-description)) "\n"))

(define (payload-paths-consumed)
  "Return every distinct path under the payload directory config.sh reads.

Inside the chroot the script installs the desktop's files from
@file{/usr/local/lib/heks-linux}, so the renderer has to have put them there:
a path the script names and the payload does not carry stops the build at that
phase, with nobody watching."
  (let ((prefix "/usr/local/lib/heks-linux/"))
    (let loop ((text (image-config-script)) (found '()))
      (let ((at (string-contains text prefix)))
        (if at
          (let* ((tail (substring text (+ at (string-length prefix))))
                 (stop (or (string-index
                            tail
                            (lambda (char)
                              (not (or (char-alphabetic? char)
                                     (char-numeric? char)
                                     (memv char '(#\- #\_ #\. #\/ #\+))))))
                         (string-length tail)))
                 (path (substring tail 0 stop)))
            (let ((full (string-append prefix path)))
              (loop tail
                    (if (or (string-null? path) (member full found))
                      found
                      (cons full found)))))
          (reverse found))))))

;; ===========================================
;; The suites
;; ===========================================

(define (package-cases)
  "Return the cases for the package list."
  (list (assert-true (packaged? "base-system")
          #:name "Void's own base is the base")
        (assert-true (packaged? "dracut")
          #:name "The initramfs generator is Void's")
        ;; dracut strips the initramfs only when `strip' is on PATH, and the
        ;; kernel's own post-install hook is what runs it.  Without binutils the
        ;; build says `Could not find strip' and the medium carries an image of
        ;; every module and all of the firmware that nothing has shrunk.
        (assert-true (packaged? "binutils")
          #:name "And the stripper its own hook looks for")
        (assert-true (packaged? (image-kernel))
          #:name "The kernel is the one the parameter names")
        ;; Void's kernel packages carry their version, so a pinned one ages out
        ;; and the image keeps booting a kernel the repository has moved past.
        ;; `linux-mainline' is the metapackage void-packages points at the newest
        ;; mainline kernel, and it is one word that does not need a bump.
        (assert-equal #:expect "linux-mainline"
          #:got (image-kernel)
          #:name "The image follows Void's newest mainline kernel")
        (assert-true (packaged? "niri")
          #:name "The compositor is on the image")
        ;; The clipboard, its history and the two typing tools the bar's menu
        ;; reaches for: a medium that carries the desktop and not these has a
        ;; Mod+V and a File menu that answer nothing.
        (assert-true (packaged? "wl-clipboard")
          #:name "The clipboard is on the image")
        (assert-true (packaged? "cliphist")
          #:name "So is the history hittir's clipboard mode reads")
        (assert-true (packaged? "clipman")
          #:name "And the history the fallback bar reads")
        (assert-true (packaged? "wtype")
          #:name "The bar's menu can type into a Wayland window")
        (assert-true (packaged? "xdotool")
          #:name "And into an X11 one")
        (assert-true (packaged? "greetd")
          #:name "The login daemon is on the image")
        (assert-true (packaged? "tuigreet")
          #:name "The prompt is the terminal greeter, which needs no GPU")
        (assert-true (packaged? "guile")
          #:name "The language the desktop is written in is on the image")
        ;; The medium takes the session, desktop, cli and font sets and not the
        ;; dev one, so a tool a person is told is on the PATH has to live in a
        ;; set the medium carries: `github-cli' fell through exactly there, and
        ;; a fresh install had no `gh' until a task was run by hand.
        (assert-true (packaged? "github-cli")
          #:name "The GitHub CLI is on the medium, not only in the dev set")
        ;; The tree's own `.envrc' is read by direnv, and a person who boots the
        ;; medium and clones the repository with nothing to read it has a file
        ;; that does nothing.
        (assert-true (packaged? "direnv")
          #:name "The medium carries the loader the tree's .envrc needs")
        ;; The bar's About tile, the palette picker's progress and the agent menu
        ;; all send their notifications through fyi: a medium without it has
        ;; menus whose clicks report nothing.
        (assert-true (packaged? "fyi")
          #:name "The medium carries the notification sender its menus call")
        ;; The sandbox's backend is a program the medium has to carry: the runner
        ;; refuses to start without it, so a medium without it advertises a
        ;; sandbox and has none.
        (assert-true (packaged? "bubblewrap")
          #:name "The sandbox's backend is on the medium, not only in the dev set")
        ;; Without an agent, polkit has nobody to ask: every elevation a desktop
        ;; program requests is refused with nothing on screen, which is a
        ;; machine whose graphical prompts do nothing.
        (assert-true (packaged? "polkit-gnome")
          #:name "The authentication agent is on the medium")
        (assert-true (packaged? "nix")
          #:name "The shell comes from Nix, so the store is on the image")
        (assert-true (packaged? "git")
          #:name "The build clones the checkouts with the image's own git")
        ;; The editor's recipe removes its build dependencies recursively, and
        ;; xbps takes what nothing else needs: a runtime library that only an
        ;; installed `-devel' package pulled in would go with it.  Naming them
        ;; on the image's own list is what makes them installed by name, which
        ;; is the one thing `xbps-remove -R' leaves alone.
        (assert-true (packaged? "libgccjit")
          #:name "The image names native compilation's library, so no clean takes it")
        (assert-true (packaged? "tree-sitter")
          #:name "And the parser library the editor links")
        (assert-true (packaged? "curl")
          #:name "And fetches with the image's own curl")
        (assert-true (packaged? "wget")
          #:name "The Guix installer downloads its key and tarball with wget")
        (assert-true (packaged? "gnupg")
          #:name "And verifies the download with gpg")
        (assert-true (packaged? "cryptsetup")
          #:name "The image can open a LUKS2 volume")
        ;; Non-free is enabled by a package: `void-repo-nonfree' adds the
        ;; repository to xbps's configuration, so an install that carries it
        ;; can take the microcode, the firmware and the drivers main does not.
        (assert-true (packaged? "void-repo-nonfree")
          #:name "Void's non-free repository is enabled on the image")
        (assert-true (packaged? "chrony")
          #:name "The clock is kept right from the first boot")
        (assert-true (packaged? "btrfs-progs")
          #:name "And make and mount the BTRFS inside it")
        (assert-true (packaged? "grub-x86_64-efi")
          #:name "The bootloader the encrypted layout uses is on the image")
        ;; Void split GRUB by target until 2.12, when the i386-pc modules moved
        ;; into `grub' itself and `grub-i386-pc' stopped being published: xbps
        ;; answers the name with "not found in repository pool" and the install
        ;; stops there.
        (assert-true (not (packaged? "grub-i386-pc"))
          #:name "And no package the repository has stopped publishing is named")
        (assert-true (packaged? "dosfstools")
          #:name "The EFI system partition can be formatted")
        (assert-true (packaged? "e2fsprogs")
          #:name "The unencrypted /boot partition can be formatted")
        (assert-true (packaged? "efibootmgr")
          #:name "And its firmware entry written")
        (assert-true (packaged? "parted")
          #:name "The installer writes the partition table with it")
        (assert-true (packaged? "dialog")
          #:name "And draws its menus with it")
        ;; A card without its firmware is a device that never appears, and
        ;; nothing on a live medium can know which card the machine has.
        (assert-true (packaged? "linux-firmware")
          #:name "The firmware every network card loads is on the medium")
        (assert-true (packaged? "wpa_supplicant")
          #:name "And the supplicant NetworkManager joins wireless with")
        (assert-true (packaged? "grub")
          #:name "GRUB's BIOS modules are there for the MBR second")
        (assert-true (not (packaged? "gdm"))
          #:name "There is no display manager: greetd is the greeter")
        (assert-true (not (packaged? "gnome-shell"))
          #:name "There is no GNOME on a curated image")
        (assert-true (not (packaged? "zypper"))
          #:name "And no openSUSE package manager")))

(define (greeter-cases)
  "Return the cases for the login prompt.

The image does not carry a prompt of its own: it carries what
(heks-linux greeter) names, and the file greetd reads."
  (list (assert-true
          (contains?
           (text-of (image-config-script-filename))
           "install -m 644 /usr/local/lib/heks-linux/greetd.toml /etc/greetd/config.toml")
          #:name "The image installs the greeter's own file where greetd reads it")
        (assert-true
          (contains?
           (text-of (image-config-script-filename))
           "install -m 644 /usr/local/lib/heks-linux/tuigreet.toml /etc/tuigreet/config.toml")
          #:name "The prompt's own settings are installed where tuigreet reads them")
        (assert-true (contains? (greetd-config) "command = \"tuigreet --cmd")
          #:name "And the file starts the terminal prompt with the session as its one argument")
        (assert-true (packaged? "tuigreet")
          #:name "The terminal prompt is on the image")
        (assert-true (not (packaged? "gtkgreet"))
          #:name "There is no GTK greeter: the prompt has no compositor to draw in")
        (assert-true (packaged? "cage")
          #:name "cage stays for the medium's own window on tty2, and not for the prompt")))

(define (launcher-cases)
  "Return the cases for what the renderer leaves the two build programs.

The build itself - mkrootfs, the packages, the payload, `config.sh' in the chroot,
the packing, and mklive for the medium - is @code{(heks-linux image build)}'s, and
`image-build-spec' runs it against stubs.  What this file renders is the launcher
and the settings the program cannot read for itself, and those are what these cases
are about: a description that does not say which version it is, which
architecture, which repository, or which kernel arguments is a launcher that starts
a build with the wrong answer to one of them."
  (let ((rootfs (image-rootfs-script))
        (iso (image-iso-script))
        (prefix (format #f "~a-~a" image-name (image-version))))
    (list
     (assert-true (string-prefix? "#!/usr/bin/env bash" rootfs)
       #:name "The installed system's script is a launcher")
     (assert-true (string-prefix? "#!/usr/bin/env bash" iso)
       #:name "And so is the medium's")
     (assert-true (contains? rootfs "heks-linux image build")
       #:name "Both name the module the build lives in")
     (assert-true (contains? iso "heks-linux image build")
       #:name "The medium's names it too")
     (assert-true (contains? rootfs "root/usr/local/lib/heks-linux/src")
       #:name "And the payload path the modules travel at")
     (assert-true (contains? rootfs "HEKS_GUILE")
       #:name "With a way to say which interpreter to use")
     (assert-true (contains? rootfs "time-machine --channels")
       #:name "And a fallback through the tree's own pinned channels")
     (assert-true (contains? rootfs "manifest-render.scm")
       #:name "In the render manifest, not the development one")
     (assert-true (contains? rootfs (format #f "~a" (xbps-arch)))
       #:name "The architecture is the one the platform module names")
     (assert-true (contains? iso (xbps-repository))
       #:name "And the repository is Void's")
     (assert-true (contains? rootfs (format #f "~s" prefix))
       #:name "The artefact's name comes from the version this tree is at")
     (assert-true (contains? iso (format #f "~s" prefix))
       #:name "And the medium's too")
     ;; plymouthd starts in the initramfs whenever the plymouth module is in it,
     ;; and the command line is the only switch: `getargbool 1
     ;; plymouth.enable' is what dracut asks.  The medium carries the package, so
     ;; a medium booted without this is a black screen on a machine whose
     ;; graphics cannot draw, which is the machine a medium is most often booted
     ;; on.
     (assert-true (contains? iso (format #f "~s" plymouth-kernel-argument))
       #:name "The medium asks for its passphrase on the console")
     ;; A medium of one's own asks for more than that: `rd.overlay=' is what
     ;; makes a live stick keep its changes, `nomodeset' what a machine whose
     ;; graphics the medium does not know needs.  They belong in the same
     ;; setting, so a boot does not start with a menu edit.
     (assert-true (contains?
                   (parameterize ((image-kernel-arguments
                                   (string-append plymouth-kernel-argument
                                                  " rd.overlay=LABEL=heks-overlay")))
                     (image-iso-script))
                   "plymouth.enable=0 rd.overlay=LABEL=heks-overlay")
       #:name "And a medium built with more arguments carries them")
     (assert-true (contains? iso (string-join (image-live-services) " "))
       #:name "The services handed to mklive are the medium's own")
     (assert-true (contains? iso (heks-linux-language))
       #:name "And the language the session is set to")
     (assert-true (string? (assoc-ref (image-description) "config.sh"))
       #:name "The build carries a configuration phase"))))

(define (service-cases)
  "Return the cases for the init system.

Void has runit, so a service is a symlink into the supervisor's directory.  Not
into /var/service: that path is a chain of symlinks into /run, which is empty
while a chroot is being built, so linking through it fails and stops the build.
What must not appear is the systemd spelling: a script that calls systemctl on a
runit machine is a script that did nothing and said nothing."
  (let ((config (image-config-script)))
    (list (assert-true (contains? config "ln -sfn /etc/sv/greetd /etc/runit/runsvdir/default/")
            #:name "The login daemon is enabled the runit way")
          ;; greetd owns the first console, and Void's getty for that console is
          ;; a second program writing to the same screen: two prompts are no
          ;; prompt.  The other consoles keep theirs, which is what makes
          ;; Ctrl+Alt+F4 a login with a shell on it.
          (assert-true (contains? config
                                  "rm -f /etc/runit/runsvdir/default/agetty-tty1")
            #:name "The getty on greetd's console is stopped")
          (assert-true (not (contains? config "agetty-tty4"))
            #:name "And the consoles greetd does not take keep their getty")
          (assert-true (contains? config
                                  "ln -sfn /etc/sv/NetworkManager /etc/runit/runsvdir/default/")
            #:name "And so is the network")
          ;; A clock that started from the firmware's idea of the time fails
          ;; every certificate check - the store's first fetch included - with
          ;; an error about TLS rather than about the time.
          (assert-true (contains? config "ln -sfn /etc/sv/chronyd /etc/runit/runsvdir/default/")
            #:name "And the clock, before anything verifies a certificate")
          (assert-true (not (contains? config "/var/service"))
            #:name "And nothing links through /var/service, which a chroot does not have")
          (assert-true (contains? (image-setup-script)
                                  "[ -x \"/etc/sv/$service/run\" ]")
            #:name "The Guix daemon's service is written: its installer knows only systemd")
          (assert-true (contains? (image-setup-script)
                                  "ln -sfn \"/etc/sv/$service\" /etc/runit/runsvdir/default/")
            #:name "And both are linked where runit reads them, so a reboot starts them")
          (assert-true (contains? (image-setup-script)
                                  "for service in guix-daemon nix-daemon")
            #:name "Nix's included, which arrives with its package disabled")
          (assert-true (not (contains? config "systemctl"))
            #:name "Nothing calls systemctl")
          (assert-true (not (contains? config "zypper"))
            #:name "Nothing calls zypper")
          (assert-true (not (contains? config "kiwi"))
            #:name "And nothing mentions KIWI"))))

;;; The account the image builds is in wheel, and wheel is only half of a
;;; permission: sudoers has to carry a line for it, and Void's sudo ships that
;;; line commented out - as `# %wheel ALL=(ALL:ALL) ALL' in the version this image
;;; carries, with tabs in older ones.  A machine whose account cannot sudo is a
;;; machine whose own tasks stop at the first one, because every install path in
;;; this tree runs `sudo xbps-install' or `sudo apt-get'.  So the rule is a file
;;; this tree writes, in the include directory sudo documents, and sudo is on the
;;; image for the rule to mean anything.
(define (admin-cases)
  "Return the cases for the account's administration right."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-admin-spec-~a" (getpid))))
         (rule (format #f "~a/root~a" directory (image-wheel-sudoers-path)))
         (text (and (file-exists? rule) (call-with-input-file rule get-string-all)))
         (config (image-config-script))
         (polkit (format #f "~a/root~a" directory (polkit-rules-path)))
         (polkit-text (slurp-or-empty polkit))
         (subuid (format #f "~a/root~a" directory (containers-subuid-path)))
         (subgid (format #f "~a/root~a" directory (containers-subgid-path))))
    (list (assert-true (packaged? "sudo")
            #:name "The image carries sudo, which every install task in this tree runs")
          (assert-true (contains? text "%wheel ALL=(ALL:ALL) ALL")
            #:name "And the payload carries the wheel rule, so the account can administer")
          (assert-true (not (contains? text "NOPASSWD"))
            #:name "It asks for the account's own password, not a NOPASSWD rule")
          (assert-equal #:expect 288
            #:got (stat:perms (stat rule))
            #:name "0440, the mode sudo accepts for a sudoers file")
          ;; The render runs as the account that built the medium, and `cp -a'
          ;; keeps that ownership: sudo skips an include directory that is not
          ;; root's without a word (toke.c: "A missing or insecure include dir is
          ;; not a fatal error"), so the rule is in the tarball and never read -
          ;; and the installed account is told it is not in the sudoers file with
          ;; the file right there.
          (assert-true (contains? config
                                  (format #f "check_path ~s" (image-wheel-sudoers-path)))
            #:name "And the build checks that it is in the image it packs")
          ;; The other right the account has at the desk: polkit decides whether
          ;; the power menu and the network applet may act, and the rule that
          ;; answers without a dialog is the file this tree writes.
          (assert-true (contains? polkit-text "polkit.addRule")
            #:name "And the payload carries the administrator's polkit rule")
          (assert-true (contains? polkit-text "\"wheel\"")
            #:name "That names wheel, which this medium's account is in")
          (assert-equal #:expect 420 #:got (stat:perms (stat polkit))
            #:name "0644, readable by the account polkitd drops to")
          (assert-true (contains? config
                                  (format #f "check_path ~s" (polkit-rules-path)))
            #:name "And the build checks for it, as it checks for sudoers")
          ;; The ids a rootless container maps: without a line for the account,
          ;; `podman run' and distrobox stop at "cannot find UID mapping".
          (assert-equal #:expect (containers-subordinate-ids (image-user))
            #:got (slurp-or-empty subuid)
            #:name "And the payload carries the account's subordinate user ids")
          (assert-equal #:expect (containers-subordinate-ids (image-user))
            #:got (slurp-or-empty subgid)
            #:name "And the same range for its group ids")
          (assert-equal #:expect 420 #:got (stat:perms (stat subuid))
            #:name "0644, the mode the shadow tools read")
          (assert-true (contains? config
                                  (format #f "check_path ~s" (containers-subuid-path)))
            #:name "And the build checks for the file it packs"))))

(define (slurp-or-empty path)
  "Return @var{path}'s contents, or the empty string when it is not there.

A case that reads a file the build did not write fails on the assertion that
names it rather than on an exception that says nothing about the image."
  (if (file-exists? path)
    (call-with-input-file path get-string-all)
    ""))

(define (write-text-file! path contents)
  "Write @var{contents} to @var{path}, making the directory above it."
  (system* "mkdir" "-p" (dirname path))
  (call-with-output-file path (lambda (port) (display contents port))))

(define (tree-files root)
  "Return every file below @var{root}, named relative to it."
  (let walk ((relative "") (base root))
    (append-map
     (lambda (name)
       (let ((rel (if (string-null? relative)
                    name
                    (format #f "~a/~a" relative name)))
             (full (format #f "~a/~a" base name)))
         (if (eq? 'directory (stat:type (lstat full)))
           (walk rel full)
           (list rel))))
     (scandir base
              (lambda (name) (not (member name '("." ".."))))))))

(define (model-artefact? path)
  "Return @code{#t} when @var{path} is a file only a machine with the model has."
  (any (lambda (needle) (contains? path needle))
       '(".gguf" "llama-server" "heks-model" "model.sock" "runner.version"
         ".local/share/heks-linux/model" ".local/state/heks-linux/model")))

(define (write-model-fixture! root)
  "Write a fake installed model under @var{root} and return its three paths.

A case that asks the medium about a builder with the model needs the runner,
its stamp and a tier's weights and stamp: those are what
@code{(model-installed?)} reads, and the files are empty stubs."
  (let* ((tier (model-tier-named 'default))
         (weights (format #f "~a/weights" root))
         (runner (format #f "~a/runner" root))
         (stamp (format #f "~a/runner.version" root)))
    (write-text-file! (format #f "~a/llama-b~a/llama-server"
                              runner (model-runner-version))
                      "#!/bin/sh\n")
    (write-text-file! stamp (model-runner-version))
    (write-text-file! (format #f "~a/~a" weights (model-tier-weights tier)) "")
    (write-text-file! (format #f "~a/~a.version" weights
                              (model-tier-weights tier))
                      (model-tier-digest tier))
    (list weights runner stamp)))

;;; A machine installed from this medium boots into a session before it has a
;;; store to render one with: `heks-setup' is what writes every file of the
;;; desktop, and it needs Guix first - which needs a network.  So the image
;;; carries the three files a session cannot do without, rendered at build time
;;; by the same modules that render the rest, and the account's home gets them
;;; before its first login.  They are not a second source of truth: they are the
;;; same renderer's output, and `heks-render' writes every one of them again for
;;; the machine it actually is.
(define (editor-cases)
  "Return the cases for the editor the medium carries.

The desktop is built around GNU Emacs, and the release Void packages is not the
one this tree runs: the medium builds master in its configuration phase and
carries the recipe, so the system installed from it rebuilds the editor with the
command the build itself ran."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-editor-spec-~a" (getpid))))
         (payload (format #f "~a/root/usr/local/lib/heks-linux" directory))
         (config (image-config-script))
         (script (slurp-or-empty (format #f "~a/~a" payload
                                         (emacs-build-script-filename))))
         (keep-at (string-contains script "#:keep "))
         (keep-start (and keep-at (+ keep-at (string-length "#:keep "))))
         (keep-end (and keep-start (string-contains script "#:flags " keep-start)))
         ;; The launcher is one single-quoted shell word, so the Scheme quote in
         ;; its expression is written `'\'''.  Undo that before reading it back.
         (keep (and keep-start keep-end
                 (cadr (read (open-input-string
                              (string-replace-substring
                               (substring script keep-start keep-end)
                               "'\\''" "'")))))))
    (list
     (assert-true (file-exists? (format #f "~a/~a" payload
                                        (emacs-build-script-filename)))
       #:name "The medium carries the recipe that builds the editor")
     (assert-true (contains? script (emacs-source-url))
       #:name "Which fetches Emacs from the GNU project's own repository")
     (assert-true (contains? config "phase \"the editor")
       #:name "The configuration phase builds it, not a package list")
     (assert-true (contains? config (emacs-build-script-filename))
       #:name "By running the recipe the payload carries")
     (assert-true (contains? config (format #f "~a/bin/emacs" (emacs-prefix)))
       #:name "And the phase is not over until the editor answers")
     ;; The chroot's PATH is the caller's, so `command -v emacs' tested whether
     ;; /usr/local/bin happened to be on the build host's PATH: it answered no on
     ;; a medium whose editor was installed and could run.
     (assert-true (not (contains? config "command -v emacs"))
       #:name "Asked of the binary the recipe installed, not of a PATH")
     ;; The image's copy of the recipe cleans the build dependencies away, and
     ;; git is one of them - but git also clones the checkouts the next phase
     ;; names, so the recipe this medium carries must not take it.  The launcher
     ;; carries the packages the caller keeps as `#:keep', so the assertion is
     ;; that list: the clean is the build list minus it, and a name in it is a
     ;; name the recipe will not remove.
     (assert-equal #:expect (image-packages)
       #:got keep
       #:name "And its clean keeps the packages this medium declares")
     (assert-true (if (member "git" keep) #t #f)
       #:name "And its clean keeps the git the phase after it clones with"))))

(define (download-cases)
  "Return the cases for what runs while the editor compiles.

The editor is an hour of every core and the two clones the image also needs are
minutes of network, and the two want opposite things from the machine.  So the
clones start first, in subshells of their own, and are joined after the editor:
the phase is one wall clock, not the sum of two.
"
  (let ((config (image-config-script)))
    (list
     ;; `&' binds to a single command, so a block of three clones backgrounded
     ;; line by line runs two of them in the foreground and reports the third.
     (assert-true (contains? config "checkouts=$!")
       #:name "The checkouts are started in the background")
     (assert-true (contains? config "collection=$!")
       #:name "And so is the wallpaper collection")
     (assert-true (contains? config "(\nclone_checkout ")
       #:name "In a subshell, so every clone in the block is backgrounded")
     (assert-true (< (string-contains config "heks-emacs-build build")
                     (string-contains config "wait \"$checkouts\""))
       #:name "And they are joined after the editor, not before it")
     (assert-true (< (string-contains config "heks-emacs-build build")
                     (string-contains config "wait \"$collection\""))
       #:name "Both of them")
     (assert-true (contains? config "chown -R ")
       #:name "What they cloned belongs to the account, not to root")
     ;; A clone that stalls is `wait' that never answers, and the phase it
     ;; blocks is the last one of the build: the editor is done, the log says
     ;; nothing new, and the build is still there in the morning.
     (assert-true (contains? config "timeout 900 git clone")
       #:name "Every clone is given a deadline, so a stalled download cannot hang the build")
     (assert-true (contains? config "for attempt in 1 2 3")
       #:name "And is asked again, because the forge is not always the one that failed")
     (assert-true (contains? config "die \"$name did not clone")
       #:name "A checkout that never arrives names itself in the record"))))

(define (first-home-cases)
  "Return the cases for the home the image carries."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-first-home-spec-~a" (getpid))))
         (home (format #f "~a/root/usr/local/lib/heks-linux/~a"
                       directory (image-home-dir)))
         (config (image-config-script))
         (card (format #f "~a/.config/heill/settings.scm" home))
         (bar (format #f "~a/.config/balkr/settings.scm" home))
         (picker (format #f "~a/.local/bin/heks-theme-menu" (image-user-home)))
         (niri (format #f "~a/.config/niri/config.kdl" home))
         (start (format #f "~a/.local/bin/heks-session-start" home)))
    (list (assert-true (file-exists? niri)
            #:name "The compositor's configuration travels with the image")
          (assert-true (contains? (slurp-or-empty niri) "binds {")
            #:name "With the keybindings: a session with none is a black screen")
          (assert-true (contains? (slurp-or-empty niri) "spawn-sh-at-startup")
            #:name "And the programs a session starts with")
          (assert-true (file-exists? (format #f "~a/.config/kitty/kitty.conf" home))
            #:name "The terminal's own settings are there: the first window is this desktop's")
          (assert-true (file-exists? (format #f "~a/.config/balkr/settings.scm" home))
            #:name "And the bar's, for the account that will start it")
          (assert-true (file-exists?
                        (format #f "~a/.config/auga-lens/settings.scm" home))
            #:name "The overlays' settings travel too: the key HUD and the volume card")
          (assert-true (file-exists? (format #f "~a/.config/gagn/settings.scm" home))
            #:name "The desktop cards' settings travel too")
          (assert-true (file-exists? (format #f "~a/.config/gna/settings.scm" home))
            #:name "So do the notification daemon's")
          (assert-true (file-exists? (format #f "~a/.config/hittir/settings.scm" home))
            #:name "And the launcher's")
          (assert-true (file-exists? (format #f "~a/.config/kveld/settings.scm" home))
            #:name "And the night light's")
          (assert-true (file-exists? (format #f "~a/.config/loka/settings.scm" home))
            #:name "And the lock screen's")
          (assert-true (file-exists? (format #f "~a/.config/skyla/settings.scm" home))
            #:name "And the wallpaper engine's")
          ;; The first thing a session says is heill's card, and heill with no
          ;; file of this tree's draws its own built-in screen - a greeting and
          ;; three rows about Guile and Wayland.  The card travels with the home
          ;; for the bar's reason: a first login is before any store, and a
          ;; machine whose setup never finished never renders on the machine at
          ;; all, so the file the medium carries is the only one there is.
          (assert-true (file-exists? card)
            #:name "The welcome card travels, not heill's built-in screen")
          (assert-true (contains? config
                                  (format #f "check_path ~s"
                                          (image-home-path
                                           ".config/heill/settings.scm")))
            #:name "And the build refuses an image that packed without it")
          ;; The wizard's prose is translated at runtime - `$"..."' is gettext -
          ;; and the catalogue it reads is compiled here, into the payload both
          ;; media carry: a medium without these files is a medium in English
          ;; however the language question was answered.
          (assert-true
            (file-exists? (format #f "~a/root/usr/share/locale/es/LC_MESSAGES/~a.mo"
                                  directory "heks-linux"))
            #:name "The wizard's Spanish catalogue travels with the payload")
          (assert-true
            (every (lambda (language)
                     (file-exists?
                      (format #f "~a/root/usr/share/locale/~a/LC_MESSAGES/~a.mo"
                              directory language "heks-linux")))
                   (image-locales))
            #:name "And so does every language the tree lists")
          ;; The picker's row is an absolute path into the *account's* home, and
          ;; the payload is rendered into a scratch directory: a file that named
          ;; the directory it was rendered in would hand the machine a path that
          ;; exists on nobody's disk.  The bar's palette glyph is the same row
          ;; through the same function.
          (assert-true (contains? (slurp-or-empty card) picker)
            #:name "The card's picker row names the account's own script")
          (assert-true (contains? (slurp-or-empty bar) picker)
            #:name "And so does the bar's, which is the same command")
          ;; Every startup line the payload's configuration names is a verb of
          ;; this program, and a machine whose payload has the config and not the
          ;; program is a login that starts nothing.
          (assert-true (file-exists? start)
            #:name "The session's start program travels with the image")
          ;; The engine's settings name pictures, and a picture that is not there
          ;; is a black background on the first login.  The collection travels
          ;; with the medium, so the desktop is dressed before the machine has
          ;; asked a network for anything.
          (assert-true (contains? (image-config-script)
                                  (format #f "~a/.config/digital-art-dreams"
                                          (image-user-home)))
            #:name "The medium carries the collection the engine rotates")
          ;; The rest of the session's surfaces travel with the same promise: a
          ;; first login that opens a second session, shows a notification, or
          ;; draws a toolkit window is one where those files are already there.
          ;; Without them the session starts and every surface wears the
          ;; toolkit's or the program's own defaults instead of this desktop.
          (assert-true (file-exists? (format #f "~a/.config/labwc/rc.xml" home))
            #:name "The stacking session's compositor has its configuration")
          (assert-true (file-exists? (format #f "~a/.config/labwc/autostart" home))
            #:name "And the programs it starts with, or it draws an empty desktop")
          (assert-true (file-exists? (format #f "~a/.config/mako/config" home))
            #:name "A notification is this desktop's, not mako's default box")
          (assert-true (file-exists? (format #f "~a/.config/gtk-3.0/settings.ini" home))
            #:name "GTK 3 wears the palette in the first window it draws")
          (assert-true (file-exists? (format #f "~a/.config/gtk-4.0/settings.ini" home))
            #:name "And so does GTK 4")
          ;; GTK reads dconf before a settings file, and nothing on this desktop
          ;; manages dconf: the session runs these two writers, so the scripts
          ;; have to be in the account the session starts in.
          (assert-true (file-exists?
                        (format #f "~a/.local/bin/write-gtk-dconf-settings" home))
            #:name "The toolkit's dconf writer is there for the session to run")
          (assert-true (file-exists?
                        (format #f "~a/.local/bin/write-heks-linux-dconf-settings" home))
            #:name "And the settings writer beside it")
          (assert-true (file-exists? (format #f "~a/.config/lambdock/settings.scm" home))
            #:name "The dock's definition travels, so the dock is this desktop's")
          (assert-true (file-exists? (format #f "~a/.config/waybar/config.jsonc" home))
            #:name "And the fallback bar's, for a machine without the shell")
          (assert-true (contains? config
                                  (format #f "check_path ~s"
                                          (image-home-path ".config/labwc/rc.xml")))
            #:name "And the build checks the stacking session's file, not only the tiling one")
          (assert-true (contains? config
                                  (format #f "check_path ~s"
                                          (image-home-path ".config/lambdock/settings.scm")))
            #:name "And the dock's, which the session starts when it is installed")
          ;; The build renders this tree's defaults, not the builder's desktop: a
          ;; machine's own overrides live in its $XDG_CONFIG_HOME, and an image
          ;; that carried them would be somebody's palette handed to everybody.
          (assert-true (contains? config "the account's own files")
            #:name "The configuration phase gives them to the account")
          ;; The account is the image's own, so its home is rendered into the
          ;; script rather than left to a variable: `$home' is what the scripts
          ;; that are handed an account read, and here nothing would set it.
          (assert-true (contains? config
                                  (format #f "cp -a /usr/local/lib/heks-linux/home/. ~s"
                                          (string-append (image-user-home) "/")))
            #:name "By copying them into its home, where a session reads them")
          (assert-true (contains? config
                                  (format #f "chown -R ~a:users ~s"
                                          (image-user) (image-user-home)))
            #:name "Owned by the account: a file root kept is one the session cannot write")
          (assert-equal #:expect '()
            #:got (unbound-variables config)
            #:name "And every variable it reads is one it sets, which `set -u' answers for")
          (assert-true (contains? config
                                  (format #f "check_path ~s"
                                          (image-home-path ".config/niri/config.kdl")))
            #:name "And the build checks the payload carries them"))))

(define (logging-cases)
  "Return the cases for the machine's log.

Void ships no syslog daemon, and every service Void ships hands its output to
`vlogger', which is syslog(3): with nothing on /dev/log those lines are thrown
away rather than shown, so a machine can be logged into and impossible to
diagnose.  What does reach the console - the one greetd draws the prompt on - is
the kernel's own printk, and every daemon that falls back to /dev/kmsg.  These
cases hold the build to both halves: a syslog to write to, and a console
loglevel that keeps the kernel off the prompt."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-logging-spec-~a" (getpid))))
         (config (image-config-script))
         (sysctl (format #f "~a/root~a" directory (console-sysctl-path)))
         (snapshot-log (format #f "~a/root/etc/sv/~a/log/run"
                               directory (snapshot-filename))))
    (list (assert-true (packaged? "socklog-void")
            #:name "The syslog Void documents for runit is on the image")
          (assert-true (contains? config
                                  "ln -sfn /etc/sv/socklog-unix /etc/runit/runsvdir/default/")
            #:name "The daemon on /dev/log is enabled the runit way")
          (assert-true (contains? config
                                  "ln -sfn /etc/sv/nanoklogd /etc/runit/runsvdir/default/")
            #:name "And so is the one that forwards the kernel's ring buffer to it")
          (assert-true (file-exists? sysctl)
            #:name "The console loglevel is a rendered drop-in, not a hand edit")
          (assert-true (contains? (console-sysctl) "kernel.printk = 3 4 1 7")
            #:name "It keeps errors, warnings, notices and the boot's chatter off the screen")
          (assert-true (contains? (console-sysctl) "/etc/sysctl.d")
            #:name "The file says where it is read from")
          (assert-true (contains? config
                                  (format #f "check_path ~s" (console-sysctl-path)))
            #:name "The build checks that it is in the image it packs")
          (assert-true
            (contains? config
                       (format #f
                               "useradd -m -G wheel,video,audio,input,kvm,plugdev,~a"
                               logging-group))
            #:name "And the account that owns the machine can read /var/log/socklog")
          ;; A service of this tree's that talks without a log/run talks on the
          ;; console greetd is drawing on: the daily snapshot says so when it
          ;; fails, and that is once a day for the life of the machine.
          (assert-true (file-exists? snapshot-log)
            #:name "The snapshot service has a log service of its own")
          (assert-true (contains? (log-service (snapshot-filename))
                                  "exec vlogger -t heks-snapshot -p daemon")
            #:name "Which hands its lines to syslog with the service's name on them")
          (assert-true (catch #t
                              (lambda ()
                                (log-service "not a name; rm -rf /")
                                #f)
                              (lambda (key . args) #t))
            #:name "A tag that is not a service name is refused, not interpolated"))))

(define (session-list-cases)
  "Return the cases for the sessions the prompt lists.

F3 at the prompt reads /usr/share/wayland-sessions as the greeter's own account
and starts the chosen entry's Exec line.  So the list is three promises at once:
the entries are system files, the commands are the ones that start a session on
runit, and both sessions this tree offers are in it.  niri's packaged entry is
the reason the middle one has to be checked - its Exec is `niri-session', a
wrapper that looks for a service manager and exits without starting the
compositor when it finds none."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-sessions-spec-~a" (getpid))))
         (config (image-config-script)))
    (list (assert-true (packaged? "labwc")
            #:name "The floating session's compositor is on the image")
          (append-map
           (lambda (session)
             (let* ((filename (greeter-session-filename session))
                    (path (format #f "~a/~a" greeter-session-dir filename))
                    (rendered (format #f "~a/root~a" directory path))
                    (entry (greeter-session-entry session)))
               (list (assert-true (file-exists? rendered)
                       #:name (format #f "~a is rendered into the payload" filename))
                     (assert-true (contains? entry (format #f "Exec=~a" (cadr session)))
                       #:name (format #f "~a starts its session itself" (car session)))
                     (assert-true (not (contains? entry "niri-session"))
                       #:name (format #f "~a does not hand the session to a service manager"
                                      (car session)))
                     (assert-true (contains? config (format #f "check_path \"~a\"" path))
                       #:name (format #f "The build checks that ~a is in the image it packs"
                                      filename))
                     (assert-true (contains? config
                                             (format #f "check_command ~a" (caddr session)))
                       #:name (format #f "And that ~a is installed" (car session))))))
           greeter-sessions)
          ;; The packages' entries go, before the prompt reads the directory: one
          ;; is a lie about how the session starts and the other is the same
          ;; session offered twice.
          (assert-true (contains? (image-sessions-core-service)
                                  "rm -f /usr/share/wayland-sessions/niri.desktop")
            #:name "niri's packaged entry is removed at stage 1")
          (assert-true (contains? (image-sessions-core-service)
                                  "rm -f /usr/share/wayland-sessions/labwc.desktop")
            #:name "And so is labwc's, which is the entry this tree already lists")
          (assert-true (file-exists? (format #f "~a/root/etc/runit/core-services/~a"
                                             directory
                                             (image-sessions-core-service-filename)))
            #:name "The script that does it is in the payload"))))

(define (session-cases)
  "Return the cases for how the desktop is rendered.

The rendering is not part of the build any more: the image carries the tools, and
`heks-setup' builds the stores and renders the home on the machine that will use
it.  These cases follow the work to its new home rather than dropping it."
  (let ((setup (image-setup-script))
        (render (image-payload-script)))
    (list (assert-true (contains? setup "runuser -u \"$user\" -- bash -lc")
            #:name "The desktop is rendered as the account, not as root")
          ;; Guix's installer reads one answer per question and stops a console
          ;; install dead at the first one nobody is sitting in front of.  The
          ;; answers travel on stdin, in the order the installer asks them, and
          ;; the last is the no: this desktop's shell belongs to heks-bash, not
          ;; to a block the Guix installer appends to every .bashrc.
          (assert-true (contains? setup
                                  "printf '\\ny\\ny\\ny\\ny\\nn\\n' | bash \"$guix_installer\"")
            #:name "The Guix installer is given its answers, not a keyboard")
          (assert-true (contains? setup "exec </dev/null")
            #:name "And nothing after it can wait for one")
          ;; The first thing it asks is whether there is a network at all: a
          ;; machine installed offline runs this by hand, and ten minutes of
          ;; failing downloads reads as a broken setup rather than one with no
          ;; way to reach the stores.
          (assert-true (contains? setup "no network: guix and nix arrive over it")
            #:name "A machine with no network is told so in one sentence")
          ;; And it asks that question the way the wizard does.  Ping used to be
          ;; the only probe here, and ping is what a hotel, a campus or an ISP
          ;; that filters ICMP refuses while the machine is online: the setup
          ;; died at this phase on such a network, so the stores, the tooling and
          ;; the render were skipped and the machine kept the home the medium
          ;; carried - a desktop that looks installed and has nothing in it.
          (assert-true (contains? setup "nmcli -t -f STATE general")
            #:name "The connection NetworkManager made is the first answer")
          (assert-true (contains? setup "curl -fsS")
            #:name "An HTTPS request answers where ICMP is filtered")
          (assert-true (contains? setup "online || die 'no network")
            #:name "And the decision is one question, not one ping")
          ;; The medium carries the home this tree rendered at build time, and
          ;; this is where an installed machine gets it: before the network
          ;; phase, because that phase is where a machine with no network stops,
          ;; and a desktop that needs no download is the point of carrying it.
          ;; Nothing is clobbered - a file the account already has is the newer
          ;; one, and the render below writes every one of them again.
          ;;
          ;; Not with `cp -n', which is the obvious way to say that and the way
          ;; that stopped a first boot: a coreutils release reads `-n' as
          ;; `--update=none-fail', which diagnoses every file it skips and
          ;; returns failure for it, and `set -e' turns that into a stopped
          ;; phase - the machine keeps a home that was copied and loses the
          ;; render, the applications and the shell that come after.
          (assert-true (contains? setup
                                  "tar -C /usr/local/lib/heks-linux/home -cf - .")
            #:name "The medium's home is handed to the account")
          (assert-true (contains? setup
                                  "tar -C \"$home\" -xf - --skip-old-files")
            #:name "Copying what the account does not have, keeping what it does")
          (assert-true (not (contains? setup "cp -an"))
            #:name "Not with cp -n, whose skip is a failure on that coreutils")
          (assert-true (< (string-contains setup "--skip-old-files")
                          (string-contains setup "phase 'the network'"))
            #:name "Before the network phase, which is where an offline machine stops")
          ;; And the check at the end holds the render to the same surfaces: a
          ;; render that wrote the tiling session and stopped there would pass a
          ;; check that only named it.
          (assert-true (contains? setup "check_path \"$home/.config/labwc/rc.xml\"")
            #:name "The setup checks the second session's configuration")
          (assert-true (contains? setup "check_path \"$home/.config/lambdock/settings.scm\"")
            #:name "And the dock's")
          ;; Guix's installer builds as an unprivileged user through newuidmap and
          ;; newgidmap.  Debian puts those in a package of its own, so a Debian
          ;; installed by Debian's installer has neither, and the setup stops at
          ;; "Missing commands: newgidmap" having installed nothing - the exact
          ;; failure the Debian page's first step exists to prevent.
          (assert-true (contains? setup "command -v newgidmap")
            #:name "The setup asks for the mapping tools the Guix installer needs")
          ;; Guix's installer opens with a check of the commands it needs, and
          ;; the four it names when they are missing - groupadd, groupdel,
          ;; useradd and userdel - are the four that live in /usr/sbin.  `su'
          ;; without `-' hands root the account's PATH, and a Debian account's
          ;; PATH has no /usr/sbin in it, so the setup stopped at "Missing
          ;; commands" before it installed anything.  Root's own directories are
          ;; put in front rather than inherited from whatever shell started it.
          (assert-true (contains? setup "/usr/sbin:/usr/bin:/sbin:/bin")
            #:name "And root's PATH, so the commands it checks are found")
          ;; The applications the keys open are the wizard's checklist, which a
          ;; machine finished here never saw: the setup installs the same default
          ;; in its two halves.  The distribution's packages are the machine's and
          ;; root installs them - as the account they went through sudo, which is
          ;; a password prompt nobody at a first boot can answer - and the Flatpak
          ;; ones are the account's.
          (assert-true (contains? setup "task_as_root install-apps -- packages")
            #:name "The setup installs the distribution's applications as root")
          (assert-true (contains? setup "maak install-apps -- flatpak")
            #:name "And the Flatpak ones as the account")
          ;; The shell and the editor too: two checkouts of their own, and this
          ;; path never sees the wizard's checklist.
          (assert-true (contains? setup "maak install-shell-emacs")
            #:name "And the shell and the editor it is built around")
          (assert-true (contains? setup "\"$user\" -- bash -lc \\
    \"cd \\\"\\$HOME")
            #:name "As the account: half of them are that account's Flatpaks")
          (assert-true (contains? setup
                                  "apt-get install -y --no-install-recommends uidmap")
            #:name "And installs Debian's package for them when apt is the manager")
          (assert-true (contains? setup "echo 'pulling the pinned channels'")
            #:name "The long steps say when they start, so a slow one reads as slow")
          ;; Void packages nix itself, so its daemon lives in /usr/bin and
          ;; /nix/var/nix/profiles/default is the empty directory the official
          ;; installer would have filled.  Naming that path started nothing and
          ;; the store it should have started never answered: the daemon is the
          ;; one this machine carries, whatever path it is at.
          (assert-true (contains? setup "command -v nix-daemon")
            #:name "The Nix daemon is found on the machine, not assumed to be in a profile")
          (assert-true (not (contains? setup "/nix/var/nix/profiles/default/bin/nix-daemon"))
            #:name "And not named by the path only Nix's own installer makes")
          (assert-true (contains? setup "pull --channels=channels.scm")
            #:name "From the pinned channels, not from whatever is current")
          ;; `guix' on a PATH is not yet a thing for an account that has never
          ;; pulled: the binaries are named, so a machine where /etc/profile.d
          ;; was not read is a machine where the pull still happens.
          (assert-true (contains? setup
                                  "/var/guix/profiles/per-user/root/current-guix/bin/guix")
            #:name "Root's guix is named by path, not found on a PATH")
          (assert-true (contains? setup
                                  ".config/guix/current/bin/guix install")
            #:name "And the account's own is what installs into its profile")
          (assert-true (contains? setup "/usr/local/bin/heks-render \"$user\"")
            #:name "The setup hands the rendering to the one renderer")
          ;; The renderer is a program of its own now - `(heks-linux render)`,
          ;; with its own cases for the order, the flags and the argv - so what
          ;; this suite asks of it is that it is wired in: a launcher the setup can
          ;; run with an account, and the modules it loads in the payload it reads
          ;; them from.
          (assert-true (contains? render "(use-modules (heks-linux render))")
            #:name "The renderer is a launcher for the module that renders")
          (assert-true (contains? render (format #f "-L ~a/src" (image-payload-path)))
            #:name "And it finds the modules in the payload")
          ;; The account is an argument, and the image's own is the default: a
          ;; medium that runs it by hand renders for the account it built.
          (assert-equal #:expect (image-user)
            #:got (render-default-user)
            #:name "The renderer's default account is the image's own"))))

(define (home-copy-cases)
  "Return the cases for handing the medium's home to the account.

The failure these pin happened on a machine installed from the medium: the
desktop's files were copied, every file the account already had was reported
skipped, and the phase died on the copy's exit status - so the render, the
applications and the shell never ran, and the machine looked installed with
almost nothing on it.  The command the script runs has to pass with files it
left alone, and it has to leave them alone."
  (let* ((dir (format #f "/tmp/heks-home-copy-~a" (getpid)))
         (src (string-append dir "/src"))
         (dst (string-append dir "/dst"))
         (line (or (find (lambda (each)
                           (contains? each "tar -C /usr/local/lib/heks-linux/home"))
                         (string-split (image-setup-script) #\newline))
                 ""))
         (command (string-replace-substring
                   line "/usr/local/lib/heks-linux/home" src)))
    (for-each (lambda (path) (unless (file-exists? path) (mkdir path)))
              (list dir src dst))
    (for-each (lambda (path contents)
                (call-with-output-file path
                                       (lambda (port) (display contents port))))
              (list (string-append src "/fresh")
                    (string-append src "/kept")
                    (string-append dst "/kept"))
              '("new" "new" "old"))
    (list
     (assert-equal #:expect 0
       #:got (status:exit-val
              (system* "bash" "-c"
                       (format #f "set -euo pipefail; home=~a; ~a" dst command)))
       #:name "The copy passes with a file it left alone")
     (assert-equal #:expect "old"
       #:got (call-with-input-file (string-append dst "/kept") get-string-all)
       #:name "The account's own file is the one that stayed")
     (assert-true (file-exists? (string-append dst "/fresh"))
       #:name "And a file it did not have arrived"))))

(define (package-sets-manager managers)
  "Return what the rendered manager function answers with MANAGERS on PATH.

The function is run rather than read: whether a machine answers with `xbps' or
`apt' is a question about the machine, and these stubs are the machine.  A fresh
directory per answer, so one case's stubs are not the next one's manager."
  (let* ((dir (format #f "/tmp/heks-setup-manager-spec-~a-~a"
                      (getpid)
                      (if (null? managers) "none" (string-join managers "-"))))
         (bin (format #f "~a/bin" dir))
         (script (format #f "~a/detect.sh" dir)))
    (unless (file-exists? dir) (mkdir dir))
    (unless (file-exists? bin) (mkdir bin))
    (for-each (lambda (name)
                (let ((path (format #f "~a/~a" bin name)))
                  (unless (file-exists? path)
                    (call-with-output-file path
                                           (lambda (port) (display "#!/bin/sh\n" port)))
                    (chmod path #o755))))
              managers)
    (call-with-output-file script
                           (lambda (port)
                             (display (image-package-sets-manager) port)
                             (newline port)
                             (display "package_sets_task" port)
                             (newline port)))
    (let* ((port (open-input-pipe (format #f "PATH=~a /bin/sh ~a" bin script)))
           (text (get-string-all port)))
      (close-pipe port)
      (string-trim-both text))))

(define (packages-cases)
  "Return the cases for the package sets, the store, and the order they run in.

The sets are what a machine whose install had no network is most missing, and
they share nothing with the store but the network: the two are started together
and waited for before the render, so the wall clock is the longer of them rather
than their sum.  These cases hold the script to that order, to the tags that keep
one record readable when two jobs write it, and to the two failures being what
they are - a line for a package set that did not install, a stop for a pull that
did not happen.

They also hold the sets to the machine's own manager rather than the medium's:
the task is chosen when the script runs, because the script also runs on a
machine whose disk another distribution's installer wrote."
  (let* ((setup (parameterize ((init-system 'runit)) (image-setup-script)))
         (sets (string-contains setup "maak \"$task\""))
         (pull (string-contains setup "pull --channels=channels.scm"))
         (render (string-contains setup "heks-render")))
    (list
     (assert-true (contains? setup "phase 'the packages and the store'")
       #:name "The two jobs are a phase of their own")
     (assert-true (contains? setup "command -v xbps-install")
       #:name "The manager is asked where it is, not read from the medium")
     (assert-true (contains? setup "printf 'install-apt\\n'")
       #:name "And both managers this tree has a backend for are its answers")
     (assert-equal #:expect "install-xbps"
       #:got (package-sets-manager '("xbps-install"))
       #:name "A Void machine answers with the task its manager has")
     (assert-equal #:expect "install-apt"
       #:got (package-sets-manager '("apt-get"))
       #:name "A Debian one answers with apt's, from the same script")
     (assert-equal #:expect ""
       #:got (package-sets-manager '())
       #:name "A machine with neither answers with nothing")
     (assert-true (and sets pull (< sets pull))
       #:name "The package sets start before the pinned channels are pulled")
     (assert-true (and pull render (< pull render))
       #:name "And the render waits for both of them")
     (assert-true (contains? setup "'s/^/[packages] /'")
       #:name "Each job's output is tagged, because two of them share the record")
     (assert-true (contains? setup "wait \"$packages_job\"")
       #:name "The package sets are waited for")
     (assert-true (contains? setup "wait \"$store_job\"")
       #:name "And so is the pull")
     (assert-true (contains? setup
                             "the package sets did not install: run maak $task")
       #:name "A set that did not install is a line, not a dead setup")
     (assert-true (contains? setup "the pinned channels were not pulled")
       #:name "A pull that did not happen stops it, because nothing after can render")
     ;; The reason a pull failed is in the job's own lines - a name the channel
     ;; does not carry, a substitute that would not come down, a disk with no room
     ;; - and the person reading the failure is at a console with no pager.  The
     ;; last of them are printed above the line that stops the setup, rather than
     ;; left in a file the message makes them go and find.
     (assert-true (contains? setup "grep -F '[store]' \"$LOG\" | tail -n 8")
       #:name "And the store's own last lines are on the screen with it"))))

;; --- the two jobs, as they run ----------------------------------------------
;;
;; The cases above read the script; these run the phase.  Its two commands are
;; replaced by stubs on the PATH that say when they ran and take a moment about
;; it, which is what makes "at once" a fact about the clock rather than a claim
;; about the source.

(define (stub-script name)
  "Return the shell of a stub called @var{name} that says when it ran."
  (format #f "#!/bin/sh
printf '~a start %s\\n' \"$(date +%s%N)\" >> \"$HEKS_TIMES\"
sleep 0.6
printf '~a end %s\\n' \"$(date +%s%N)\" >> \"$HEKS_TIMES\"
[ ! -e \"$HEKS_FAIL/~a\" ]
" name name name))

(define (job-intervals text)
  "Return each call the stubs recorded as @code{(name start . end)}.

A stub opens an interval when it starts and closes it when it ends, so two
intervals that overlap are two commands that ran at once - which is the claim
these cases make, rather than one about the source."
  (let loop ((lines (filter (lambda (line) (not (string-null? line)))
                            (string-split text #\newline)))
             (open '())
             (done '()))
    (if (null? lines)
      (reverse done)
      (let* ((parts (string-split (car lines) #\space))
             (name (car parts))
             (phase (cadr parts))
             (stamp (string->number (caddr parts))))
        (if (string=? phase "start")
          (loop (cdr lines) (cons (cons name stamp) open) done)
          (let ((began (assoc name open)))
            (loop (cdr lines)
                  (remove (lambda (each) (eq? each began)) open)
                  (if began
                    (cons (cons name (cons (cdr began) stamp)) done)
                    done))))))))

(define (intervals-overlap? one other)
  "Return @code{#t} when the two @code{(name start . end)} call at once."
  (and (< (cadr one) (cddr other)) (< (cadr other) (cddr one))))

(define (install-stubs dir)
  "Write the three stubs the phase calls into @var{dir} and return it."
  (for-each (lambda (name)
              (let ((path (format #f "~a/~a" dir name)))
                (call-with-output-file path
                                       (lambda (port)
                                         (display (stub-script name) port)))
                (chmod path #o755)))
            '("maak" "runuser" "xbps-install"))
  dir)

(define (setup-jobs-phase)
  "Return the shell of the setup script's two-job phase, as it renders.

The phase asks the machine for its manager and the stubs below are what answers:
an `xbps-install' on the PATH is a Void machine, and the task it runs is named
from the same answer the machine gives - which is what makes these cases run the
choice rather than read it."
  (let* ((script (parameterize ((init-system 'runit))
                   (image-setup-script)))
         (from (string-contains script "phase 'the packages and the store'"))
         (to (and from (string-contains (substring script from)
                                        "phase 'the desktop'"))))
    (if to (substring script from (+ from to)) "")))

(define* (run-setup-jobs dir #:key (fail '()))
  "Run the two-job phase with @var{dir}'s stubs, and return its exit status.

@var{fail} names the stubs that answer failure.  The harness is the script's own
preamble and nothing else: the phase runs under the same `set -euo pipefail',
the same `log', `phase' and `die', and two stubs that write to one record."
  (let* ((bin (format #f "~a/bin" dir))
         (times (format #f "~a/times" dir))
         (log (format #f "~a/log" dir))
         (markers (format #f "~a/fail" dir)))
    (unless (file-exists? dir) (mkdir dir))
    (unless (file-exists? bin)
      (mkdir bin)
      (install-stubs bin))
    (unless (file-exists? markers) (mkdir markers))
    (for-each (lambda (name)
                (call-with-output-file (format #f "~a/~a" markers name)
                                       (lambda (port) (display "" port))))
              fail)
    (status:exit-val
     (system* "bash" "-c"
              (format #f "set -euo pipefail
export HEKS_TIMES=~a HEKS_FAIL=~a
PATH=~a:\"$PATH\"
LOG=~a
log() { printf '[heks-setup] %s\\n' \"$*\" | tee -a \"$LOG\"; }
phase() { log ''; log \"========== $* ==========\"; }
die() { log \"FAILED: $*\"; log \"the whole record is $LOG\"; exit 1; }
home=~a
user=testuser
guix_root=/stub/guix
mkdir -p \"$home/Hacking/heks-linux\"
~a
log 'the phase finished'
" times markers bin log (format #f "~a/home" dir) (setup-jobs-phase))))))

(define (setup-login-phase)
  "Return the setup script's login phase, as it renders.

One block of shell, and the harness below runs it on a scratch tree: what these
cases assert is what the phase does to a machine, not what a string says."
  (let* ((script (parameterize ((init-system 'runit)) (image-setup-script)))
         (from (string-contains script "phase 'the login'"))
         (to (and from (string-contains (substring script from)
                                        "phase \"the desktop's files\""))))
    (if to (substring script from (+ from to)) "")))

(define* (run-login-phase dir #:key (answer #f) (config? #t))
  "Run the login phase on @var{dir}'s scratch tree, and return its exit status.

@var{answer} is the record the installer leaves in
@file{/etc/heks-linux/autologin}: @code{#f} for a machine nobody answered for,
the account's name for the answer yes, and an empty file for the answer no.  The
phase's input is @file{/dev/null}, which is what a first boot has: a question
that waited for somebody there would be a machine that never finishes booting."
  (let* ((bin (format #f "~a/bin" dir))
         (home (format #f "~a/home" dir))
         (log (format #f "~a/log" dir))
         (answer-file (format #f "~a/etc/heks-linux/autologin" dir))
         (config (format #f "~a/etc/greetd/config.toml" dir)))
    (system* "mkdir" "-p" bin home (dirname config) (dirname answer-file))
    (for-each (lambda (stub)
                (let ((path (format #f "~a/~a" bin (car stub))))
                  (call-with-output-file path
                                         (lambda (port)
                                           (display (cdr stub) port)))
                  (chmod path #o755)))
              ;; /bin/sh, not /bin/bash: the pinned shell is a Guix container
              ;; where bash is on the PATH and not at that path.
              '(("runuser" . "#!/bin/sh\nshift 3\nexec \"$@\"\n")
                ("chown" . "#!/bin/sh\nprintf '%s\\n' \"$*\" >> \"$HEKS_CHOWN_LOG\"\n")))
    (when config?
      (unless (file-exists? config)
        (call-with-output-file config
                               (lambda (port)
                                 (display (string-join
                                           '("[terminal]" "vt = 1" ""
                                             "[default_session]"
                                             "command = \"tuigreet\""
                                             "user = \"_greeter\"")
                                           "\n")
                                          port)
                                 (newline port)))))
    (when answer
      (call-with-output-file answer-file
                             (lambda (port) (display answer port))))
    (status:exit-val
     (system* "bash" "-c"
              (format #f "set -euo pipefail
# A first boot has no keyboard: the phase is asked without one.
exec </dev/null
PATH=~a:\"$PATH\"
LOG=~a
export HEKS_CHOWN_LOG=~a
log() { printf '[heks-setup] %s\\n' \"$*\" | tee -a \"$LOG\"; }
phase() { log ''; log \"========== $* ==========\"; }
die() { log \"FAILED: $*\"; log \"the whole record is $LOG\"; exit 1; }
user=testuser
home=~a
login_answer_file=~a
greetd_config_path=~a
~a
log 'the phase finished'
" bin log (format #f "~a/chown-log" dir) home answer-file config
                      (setup-login-phase))))))

(define (read-if-there path)
  "Return what @var{path} holds, or the empty string when it is not there."
  (if (file-exists? path)
    (call-with-input-file path get-string-all)
    ""))

(define (autologin-cases)
  "Return the cases for the login that asks for no password.

The answer is one file, and every path to it ends here: the Void installer writes
the account's name into it, Debian's own installer asks nothing so the question is
asked by whoever runs the setup on a terminal, and this is what turns the answer
into the two files the machine reads - greetd's table, and the account's own
setting so a render afterwards agrees."
  (let* ((dir (format #f "/tmp/heks-setup-autologin-~a" (getpid)))
         (script (parameterize ((init-system 'runit)) (image-setup-script)))
         (unanswered (format #f "~a/unanswered" dir))
         (unanswered-status (run-login-phase unanswered))
         (answered (format #f "~a/answered" dir))
         (answered-status (run-login-phase answered #:answer "testuser\n"))
         (config (read-if-there (format #f "~a/etc/greetd/config.toml" answered)))
         (settings (read-if-there
                    (format #f "~a/home/.config/heks-linux/greeter-settings.scm"
                            answered)))
         (chowns (read-if-there (format #f "~a/chown-log" answered)))
         ;; The installer runs this once and a person may run it again: the
         ;; table appended twice is a file greetd refuses to start with.
         (again-status (run-login-phase answered #:answer "testuser\n"))
         (config-again (read-if-there
                        (format #f "~a/etc/greetd/config.toml" answered)))
         (settings-again (read-if-there
                          (format #f "~a/home/.config/heks-linux/greeter-settings.scm"
                                  answered))))
    (list
     (assert-true (contains? (setup-login-phase)
                             "Should %s log in without a password?")
       #:name "The setup asks the question on a terminal")
     (assert-true (< (or (string-contains script "phase 'the login'") 1000000)
                     (or (string-contains script "phase 'the network'") 0))
       #:name "Before the network, so a machine with none is still answered")
     (assert-equal #:expect 0 #:got unanswered-status
       #:name "A machine nobody answered for finishes the phase")
     (assert-true (contains? (read-if-there (format #f "~a/log" unanswered))
                             "the login asks for a password")
       #:name "And says so, without waiting for a keyboard that is not there")
     (assert-true (not (contains? (read-if-there
                                   (format #f "~a/etc/greetd/config.toml"
                                           unanswered))
                                  "initial_session"))
       #:name "The prompt stays the login of a machine that answered nothing")
     (assert-equal #:expect 0 #:got answered-status
       #:name "The answer yes finishes the phase")
     (assert-true (contains? config "[initial_session]")
       #:name "greetd is given the table that starts a session before the prompt")
     (assert-true (contains? config "user = \"testuser\"")
       #:name "As the account the answer names")
     (assert-true (contains? config
                             (format #f "command = \"~a\"" (greeter-session)))
       #:name "Running the session the prompt's own default is")
     (assert-true (contains? config "[default_session]")
       #:name "And the prompt is still what the machine falls back to")
     (assert-true (contains? settings "(greeter-autologin-user \"testuser\")")
       #:name "The account's own settings name it, so a render agrees")
     (assert-true (contains? chowns "greeter-settings.scm")
       #:name "The settings file is handed to the account, not left to root")
     (assert-true (contains? (read-if-there (format #f "~a/log" answered))
                             "the phase finished")
       #:name "And the phase runs to its end")
     (assert-equal #:expect 0 #:got again-status
       #:name "A second run finishes too")
     (assert-equal #:expect 1
       #:got (occurrences config-again "[initial_session]")
       #:name "And greetd's table is written once, not once per run")
     (assert-equal #:expect 1
       #:got (occurrences settings-again "(greeter-autologin-user")
       #:name "The account's setting is written once too"))))

(define (jobs-cases)
  "Return the cases that run the two jobs, rather than read them."
  (let* ((dir (format #f "/tmp/heks-setup-jobs-~a" (getpid)))
         (times (lambda () (if (file-exists? (format #f "~a/times" dir))
                             (call-with-input-file (format #f "~a/times" dir)
                                                   get-string-all)
                             "")))
         (log-of (lambda () (if (file-exists? (format #f "~a/log" dir))
                              (call-with-input-file (format #f "~a/log" dir)
                                                    get-string-all)
                              "")))
         (status (run-setup-jobs dir))
         (calls (job-intervals (times)))
         (sets (filter (lambda (call) (string=? (car call) "maak")) calls))
         (store (filter (lambda (call) (string=? (car call) "runuser")) calls)))
    (list
     (assert-equal #:expect 0 #:got status
       #:name "The phase passes when both jobs do")
     (assert-true (pair? sets)
       #:name "The package sets ran")
     (assert-true (pair? store)
       #:name "And the store did too")
     (assert-true
       (any (lambda (installing)
              (any (lambda (pulled) (intervals-overlap? installing pulled))
                   store))
            sets)
       #:name "At the same time: the sets were still going when the pull ran")
     (assert-true (contains? (log-of) "the phase finished")
       #:name "And the phase finished")
     ;; A package set that fails is a line in the record: the desktop renders
     ;; without it, and the command to run is named.
     (let ((failed (run-setup-jobs dir #:fail '("maak"))))
       (append
        (list
         (assert-equal #:expect 0 #:got failed
           #:name "A failed package set does not stop the setup")
         (assert-true (contains? (log-of)
                                 "the package sets did not install: run maak install-xbps")
           #:name "It is named, with the command that finishes it"))
        ;; A pull that fails leaves nothing to render, so the setup stops - after
        ;; both jobs have been waited for, so the record says what each did.
        (let ((pulled (run-setup-jobs dir #:fail '("runuser"))))
          (list
           (assert-equal #:expect 1 #:got pulled
             #:name "A failed pull stops the setup")
           (assert-true (contains? (log-of)
                                   "the pinned channels were not pulled")
             #:name "With a line that says which half failed"))))))))

(define (store-cases)
  "Return the cases for the two stores the desktop is built from.

A store is three things and all three can be missing: the settings that let its
commands run, a daemon that answers while the machine is on, and the link that
makes runit start that daemon again after a reboot.  These cases hold the build
and the setup to the three, because a desktop whose shell cannot be installed
after the first reboot is one that worked once, on the day it was installed."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-stores-spec-~a" (getpid))))
         (setup (image-setup-script))
         (nix-conf (format #f "~a/root/etc/nix/nix.conf" directory)))
    (list
     ;; The setup clones the three checkouts when the machine has none, and the
     ;; run that failed cloned one from a forge that answered 504: the upstream is
     ;; the forge this tree lives on, and the names are the three this tree keeps.
     (assert-equal #:expect "https://github.com/jjba23"
       #:got (image-upstream)
       #:name "The checkouts come from the forge this tree lives on")
     (assert-true (contains? setup
                             "git clone https://github.com/jjba23/heks-bash.git")
       #:name "And the shell's checkout is cloned from it")
     ;; A checkout the medium carried has the task list of the day the medium was
     ;; built, and the tasks a setup runs are the checkout's own: the machine that
     ;; needs heks-bash's `install-ble-sh' is the one that has never heard of it.
     (assert-true (contains? setup
                             "git -C \\\"\\$HOME/Hacking/heks-bash\\\" pull --ff-only")
       #:name "A checkout that is there is fast-forwarded before its tasks run")
     ;; Void's `nix' package writes a nix.conf with the build users group in it
     ;; and nothing else, so `nix profile add .#balkr' - the command every task
     ;; that installs the bar runs - stops with a message about an
     ;; experimental feature.  The file is the image's, so a fresh install has
     ;; it before anything asks the store for a package.
     (assert-true (file-exists? nix-conf)
       #:name "The payload carries /etc/nix/nix.conf")
     (assert-true
       (and (file-exists? nix-conf)
         (contains? (call-with-input-file nix-conf get-string-all)
                    "experimental-features = nix-command flakes"))
       #:name "With the two features `nix profile' and the flake need")
     (assert-true (contains? setup "experimental-features = nix-command flakes")
       #:name "And a machine installed before the file was carried gets the line")
     ;; The daemon is started by hand while the setup runs, in a chroot with no
     ;; init; the link is what makes the next boot start it again.
     (assert-true (contains? setup "for service in guix-daemon nix-daemon")
       #:name "Both daemons are enabled at boot, not only started once")
     (assert-true (contains? setup "check_service guix-daemon")
       #:name "The setup checks the link it made for Guix")
     (assert-true (contains? setup "check_service nix-daemon")
       #:name "And the one Void's package never makes")
     (assert-true (contains? setup "check_store guix")
       #:name "And that each store answers when it is asked")
     (assert-true (contains? setup "check_store nix")
       #:name "Both of them")
     ;; A daemon started with a client's environment is the bug this phase had.
     ;; A login shell exports NIX_REMOTE=daemon for the `nix' command, and a
     ;; daemon that inherits it resolves its own store to the socket it is about
     ;; to bind - "daemon socket path ... is the same as the store's socket
     ;; path; this will fail" - and answers nothing afterwards, which leaves a
     ;; machine whose every session install fails on a store that is there.
     (assert-true (contains? setup "env -u NIX_REMOTE")
       #:name "The daemon is started without the client's NIX_REMOTE")
     (assert-true (contains? setup "-u NIX_DAEMON_SOCKET_PATH")
       #:name "And without an inherited socket, state or store directory")
     (assert-true (contains? setup "start_service nix-daemon")
       #:name "On the machine itself runit starts it, not a second copy")
     (assert-true (contains? setup "in_chroot || ! command -v sv")
       #:name "And the chroot is told apart from the machine by its own inodes")
     ;; The question a store answers is not "is there a socket file": it is
     ;; whether a client can ask it for something.  Nix's socket path follows
     ;; settings a machine may have changed, so the client is pointed at the
     ;; daemon rather than at a path this tree would have to guess.
     (assert-true (contains? setup "--store daemon store ping")
       #:name "The store is asked, not a socket looked at")
     (assert-true (not (contains? setup "/nix/var/nix/daemon-socket"))
       #:name "And its socket path is not guessed here")
     (assert-true (contains? setup "guix_answers && answers=yes")
       #:name "The last phase asks that question too, not for a version string")
     ;; The machine that could not finish the desktop finishes it itself: the core
     ;; service the installer leaves is removed here, when the stores, the render
     ;; and the links are all there.
     (assert-true (contains? setup
                             "rm -f \"/etc/runit/core-services/50-heks-firstboot.sh\"")
       #:name "A finished setup removes the first boot's own attempt")
     (assert-true (< (string-contains setup "desktop is not finished")
                     (string-contains setup "rm -f \"/etc/runit/core-services"))
       #:name "Only after the phase decided everything is there")
     ;; Guix 1.5 warns that a channel with an introduction "is not trusted"
     ;; unless it is one of the channels the account trusts, or one the running
     ;; guix already has: on a fresh machine the installer's guix has the
     ;; official one only, so the first pull after a disk is written says so.
     ;; The account's trusted list is the checkout's channels.scm, written
     ;; before the pull; /etc/guix/channels.scm is the same list as the
     ;; machine's default, so a bare `guix pull' keeps the pins instead of
     ;; falling back to Guix's master alone.
     (assert-true (contains? setup
                             "/etc/guix/channels.scm")
       #:name "The pinned channels are the machine's own default")
     (assert-true (contains? setup
                             ".config/guix/trusted-channels.scm")
       #:name "And the account trusts the collection before it pulls it")
     ;; The installer is one shell script fetched from one of two hosts, and the
     ;; host that publishes it is not the host to fetch it from: Savannah
     ;; answered nothing at all on a machine with a working network, and a run
     ;; died on it after a minute of waiting.  So the mirror is tried first and
     ;; Savannah second - it is where the script is published, which makes it the
     ;; fallback when a mirror lags - and a dead host costs seconds, not a
     ;; timeout.
     (assert-true
       (contains?
        setup
        "https://codeberg.org/guix/guix/raw/branch/master/etc/guix-install.sh")
       #:name "The Guix installer comes from the mirror Guix pushes to")
     (assert-true (< (string-contains setup "https://codeberg.org/guix/guix/raw")
                     (string-contains setup "https://git.savannah.gnu.org/cgit/guix.git/plain"))
       #:name "Before Savannah, which publishes the script and is the fallback")
     (assert-true (contains? setup "--connect-timeout 10")
       #:name "A host that does not answer is given ten seconds, not eighty")
     ;; A download that stopped halfway is a script that runs half of itself: the
     ;; last line of an installer is where the install is, so `bash -n' is what
     ;; says the file is a whole program before it is given root's shell.
     (assert-true (contains? setup "bash -n \"$guix_installer\"")
       #:name "And a download that is not a whole script is never run")
     (assert-true (contains? setup "no guix installer could be fetched")
       #:name "With every mirror failing, the setup says which command to run again"))))

(define (finish-cases)
  "Return the cases for the two phases that decide the work is done.

There are two now: the build asks whether the image carries what it promises -
the session, the disk tools and the commands that finish the job - and
`heks-setup' asks whether the desktop it rendered is actually there."
  (let ((config (image-config-script))
        (setup (image-setup-script)))
    (list ;; The installer leaves the guest answer in a file rather than in a
     ;; sentence; the setup is what reads it, and what takes it away once the
     ;; packages are on the machine.
     (assert-true (contains? setup "/etc/heks-linux/vm-guest-tools")
       #:name "The setup honours the guest tools the installer was asked for")
     ;; A machine whose desktop was finished at its first boot asked at the
     ;; prompt that was there, because the answer becomes greetd's table only
     ;; here - and the setup is run by a first-boot service, so the person who
     ;; logged in at that prompt is reading the log to find out what happens
     ;; next.  Saying "the login prompt offers" to a machine that just answered
     ;; yes is a sentence that sends them to look for a prompt the next boot
     ;; will not draw.
     (assert-true (contains? setup "reboot to start $login_user's session without a password")
       #:name "The last line names the session the next boot starts, not the prompt")
     (assert-true (contains? setup "task_as_root install-vm-guest")
       #:name "By running the task that installs them, as root")
     (assert-true (contains? config "is it ready?")
       #:name "The build ends by asking whether it is finished")
     (assert-true (contains? config "$missing thing(s) missing")
       #:name "And refuses an image that is not")
     (assert-true (contains? config
                             "check_path \"/etc/greetd/config.toml\" \"the login prompt\"")
       #:name "The prompt's own file is checked too")
     (assert-true (contains?
                   config
                   "check_path \"/etc/tuigreet/config.toml\" \"the way the prompt looks\"")
       #:name "And the file the prompt draws itself with")
     ;; The phrase with the apostrophe is what used to end a single-quoted
     ;; message early and swallow the checks written after it.  Both scripts
     ;; name it now - the image carries the compositor's own file, and the
     ;; setup checks the one it rendered - and both quote it as one
     ;; double-quoted word, which is what makes the apostrophe harmless.
     (assert-true (contains?
                   config
                   (format #f "check_path ~s ~s"
                           (image-home-path ".config/niri/config.kdl")
                           "the compositor's configuration, before a store can render it"))
       #:name "The build expects the compositor's file, in a message that cannot end a quote")
     (for-each (lambda (command)
                 (assert-true (contains? config (string-append "check_command " command))
                   #:name (string-append command " is checked")))
               image-required-commands)
     ;; The rendered files are the setup's promise, and the message with the
     ;; apostrophe moved with them: "the compositor's configuration" inside
     ;; single quotes ends the quote early and swallows the checks after it.
     (assert-true (contains? setup "the compositor's configuration")
       #:name "The setup checks the desktop it rendered")
     (assert-true (contains? setup "check_path \"$home/")
       #:name "In the home of the account it was given")
     (for-each (lambda (command)
                 (assert-true (contains? setup (string-append "check_command " command))
                   #:name (string-append command " is checked after the setup")))
               image-rendered-commands))))

(define (installer-cases)
  "Return the cases for the installer the medium carries.

The medium has to be able to put its own system on a disk without a network: a
wizard, a partitioner, and the rootfs it unpacks.  Order matters here too - the
account is created before the desktop is rendered into its home, and the rootfs
is checked before the ISO is built around it."
  (let ((config (image-config-script))
        (iso (text-of "build-iso.sh")))
    (list (assert-true (contains? config "useradd")
            #:name "The build creates the account it renders the desktop into")
          (assert-true (< (string-contains config "useradd")
                          (string-contains config "runuser -u heks"))
            #:name "The account exists before anything runs as it")
          (assert-true (contains? config "heks-install")
            #:name "The installed system carries the installer too")
          ;; Void's shadow package gives every account tool the `chage' PAM
          ;; stack, whose password line is `pam_permit'; shadow's chpasswd walks
          ;; PAM unless it is handed a crypt method, so a stock Void machine
          ;; answers `chpasswd user:password' with success and changes nothing.
          ;; The payload carries shadow's own file, and /etc/pam.d is in its
          ;; `conf_files', so a package upgrade leaves it in place.
          (assert-true (contains? (image-chpasswd-pam) "password\tinclude\t\tsystem-auth")
            #:name "The payload carries shadow's chpasswd stack and password line")
          (assert-true (contains? config "check_path \"/etc/pam.d/chpasswd\"")
            #:name "And the build checks that it is in the image it packs")
          ;; The installer renames the account the desktop was rendered for, so
          ;; the re-render has to be told which account to render for: a program
          ;; with one account compiled into it renders a home nobody owns.
          (assert-true (contains? (image-payload-script) "(render-main)")
            #:name "The re-render reads the account it is given")
          (assert-true (contains? (image-setup-script) "heks-render \"$user\"")
            #:name "And the setup passes it the account's name")
          ;; The stores are not in the image, so the thing that starts them is
          ;; the setup, and it starts them before it renders anything.
          (assert-true (let ((started (string-contains (image-setup-script)
                                                       "both stores answer"))
                             (rendered (string-contains (image-setup-script)
                                                        "phase 'the desktop'")))
                         (and started rendered (< started rendered)))
            #:name "The stores are started before the desktop is rendered")
          (assert-true (contains? (image-setup-script) "a store did not come up")
            #:name "And a store that does not answer stops the setup")
          ;; `sv' is on every Void machine, so its presence says nothing about
          ;; whether a supervisor is running: the first boot runs this script
          ;; from stage 1, and runsvdir is what stage 2 starts.  A service
          ;; linked a second ago is one runsvdir has not picked up either,
          ;; which is also the race a person runs `heks-setup' into by hand.
          ;; Asked once, `sv start' answered nothing and the setup died with
          ;; guix already installed - no render, no applications, no shell, no
          ;; editor - so the question is asked until the supervisor answers it.
          (assert-true (contains? (image-setup-script) "sv start \"$1\"")
            #:name "A service is asked of the supervisor in a retry, not once")
          (assert-true (not (contains? (image-setup-script)
                                       "'runit did not start guix-daemon'"))
            #:name "And never asked once and given up on")
          ;; The store's *pin* is the machine's: the medium installs Guix itself -
          ;; one signed binary tarball, unpacked into /gnu/store - and never pulls
          ;; the channels, which are several gigabytes and belong to the machine
          ;; that keeps them.  A first boot with a network does the pull, and
          ;; `heks-setup' finds the install already done.
          (assert-true (not (contains? config "current/bin/guix pull"))
            #:name "The build installs the store and pulls no channels")
          (assert-true (contains? config "guix-install.sh")
            #:name "The medium carries Guix, from the project's own installer")
          (assert-true (contains?
                        config
                        "if [ -x /var/guix/profiles/per-user/root/current-guix/bin/guix ]")
            #:name "And asks whether it is already there before fetching it")
          (assert-true (contains? config ".bash_profile")
            #:name "The account's login shell reads its own rc")
          ;; The medium carrying the system it installs - the rootfs tarball
          ;; linked into its payload, and the sentence a build without one says
          ;; instead - is `image-build-spec''s, which runs the program.
          (assert-true (contains? iso
                                  (format #f "~s"
                                          (format #f "~a-~a" image-name
                                                  (image-version))))
            #:name "The medium is named after the version the build is at"))))

(define (live-cases)
  "Return the cases for what the live medium is, as opposed to what it installs.

A medium exists to install: it boots into the wizard on the console, carries the
document a person reads when they drop to a shell, and keeps both out of the
system it writes to a disk."
  (let ((service (image-live-installer-service))
        (quickstart (image-quickstart))
        (directory (install-image-config
                    #:dir (format #f "/tmp/heks-image-live-spec-~a" (getpid)))))
    (list (assert-true (if (member "greetd" (image-live-services)) #t #f)
            #:name "The prompt is enabled on the console of its own the medium gives it")
          ;; mklive enables the services it is handed before it copies the
          ;; payload, so a service of this tree's own is a name it refuses - and
          ;; the build stopped on exactly that.  The medium still quits its
          ;; splash: the link travels in the payload's own half.
          (assert-true (not (member "plymouth-quit" (image-live-services)))
            #:name "A service of this tree's is never handed to mklive")
          (assert-true (equal? "/etc/sv/plymouth-quit"
                               (readlink
                                (format #f "~a/~a/etc/runit/runsvdir/default/plymouth-quit"
                                        directory (image-live-payload-dir))))
            #:name "And its runlevel link is in the payload the medium carries")
          (assert-true (string-prefix? "#!/bin/sh" service)
            #:name "The tty1 service starts with its interpreter, not a blank line")
          (assert-true (contains? service "heks-install")
            #:name "tty1 runs the installer")
          ;; elogind, and every daemon that logs before there is a syslog to
          ;; write to, logs to /dev/kmsg; the kernel prints that on the console
          ;; the wizard draws on, and one line of it leaves the first screen half
          ;; drawn.  The console loglevel belongs to the kernel, not to a tty, so
          ;; lowering it here silences every kmsg writer on both consoles the
          ;; medium draws on - and dmesg still keeps everything.
          (assert-true (contains? service "dmesg -n 3")
            #:name "And silences the kernel console it draws on")
          (assert-true (contains? service "exec agetty")
            #:name "And gives the console back when it exits")
          (assert-true (contains? quickstart "sudo heks-install")
            #:name "The quickstart says how to install")
          (assert-true (contains? quickstart "US keyboard")
            #:name "And warns about the keyboard the passphrase is typed on")
          (assert-true (contains? quickstart "Alt+F2")
            #:name "And says how to reach the medium's window")
          ;; The document and the command that shows it belong to the installed
          ;; system too: they are written into the payload the rootfs build copies.
          (assert-true (contains? (format #f "~a" (image-quickstart)) "heks-help")
            #:name "The quickstart names the command that opens it")
          (assert-true (string? (assoc-ref (image-description) "config.sh"))
            #:name "The build carries a configuration phase")
          ;; The medium's own session, on a console of its own: the installer is
          ;; tty1 and the window is tty2, so the prompt greetd draws is a third
          ;; console rather than a second program on one of those two.
          (let ((live (format #f "~a/~a" directory (image-live-payload-dir))))
            (assert-true (contains? (format #f "~a" (image-quickstart)) "F7")
              #:name "The quickstart says which console the session is on")
            (let ((config (format #f "~a/etc/greetd/config.toml" live)))
              (assert-true (and (file-exists? config)
                             (contains? (call-with-input-file config
                                                              get-string-all)
                                        (format #f "vt = ~a" (image-live-greeter-vt))))
                #:name "The prompt is on the console the medium gives it")
              ;; The live medium logs its own account in: there is no password a
              ;; live medium could keep, and the session is what somebody booting
              ;; the medium is there for.  The prompt is still the file's other
              ;; table, so a session that ends falls back to asking.
              (assert-true (contains? (call-with-input-file config
                                                            get-string-all)
                                      (format #f "user = \"~a\"" (image-live-user)))
                #:name "The live account is started before the prompt, with no password")
              (assert-true (contains? (call-with-input-file config
                                                            get-string-all)
                                      "[default_session]")
                #:name "And the prompt is still what the machine falls back to"))
            (let ((home-service (format #f "~a/etc/runit/core-services/~a"
                                        live (image-live-home-filename))))
              (assert-true (file-exists? home-service)
                #:name "The live account's home is the medium's own core service")
              (assert-true (access? home-service X_OK)
                #:name "Which stage 1 runs, so it is a program")
              (assert-true (contains? (call-with-input-file home-service
                                                            get-string-all)
                                      (format #f "~a/~a" (image-payload-path)
                                              (image-home-dir)))
                #:name "It copies the home the build rendered")
              (assert-true (contains? (call-with-input-file home-service
                                                            get-string-all)
                                      (image-live-user))
                #:name "Into the live account, which is the one the prompt logs in"))))))

(define (medium-console-cases)
  "Return the cases for who owns the medium's consoles.

Void's agetty services are symlinks into agetty-generic, and mklive copies the
payload into the target with @command{cp -rfpP}, which follows a symlink at the
*destination*: a payload that shipped @file{etc/sv/agetty-tty1/run} did not
replace tty1's service, it overwrote the one script every console shares.  All
six then ran the installer - each redirected at tty1 - and each logged the live
account in when the installer died: six logins in the first second of stage 2,
which started logind through dbus before the supervised one had the name.  From
then on elogind restarted every second and said so on the kernel console, over
the wizard and over what the person at the keyboard was typing.

The other half of it is the environment: runsv starts a service with a PATH and
nothing else, and the installer draws with dialog, which exits before the first
screen when TERM is not set.  That is why the medium booted to a shell instead of
the wizard.

A console now belongs to one service - the wizard on tty1, the window on tty2 -
and the getty on that console is parked with a @file{down} file rather than
replaced: the file is new, so the copy that follows a destination symlink cannot
touch the script the other consoles share."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-console-spec-~a" (getpid))))
         (live (format #f "~a/~a" directory (image-live-payload-dir)))
         (consoles (image-live-consoles))
         (service (image-live-installer-service))
         (gui (image-live-gui-service))
         (menu (image-live-gui-menu)))
    (list (assert-true (contains? service "TERM=")
            #:name "The installer is given a terminal type, because runsv gives it none")
          (assert-true (contains? gui "XDG_RUNTIME_DIR=")
            #:name "And the window is given the socket directory a compositor needs")
          ;; One console, one owner.  A getty beside a wizard is two readers of
          ;; one keyboard, which is what the medium did on all six consoles.
          (assert-equal #:expect '()
            #:got (remove (lambda (console)
                            (and (file-exists?
                                  (format #f "~a/etc/sv/~a/run" live (cdr console)))
                              (file-exists?
                               (format #f "~a/etc/sv/agetty-~a/down" live (car console)))
                              (equal? (format #f "/etc/sv/~a" (cdr console))
                                      (false-if-exception
                                       (readlink
                                        (format #f "~a/etc/runit/runsvdir/default/~a"
                                                live (cdr console)))))))
                          consoles)
            #:name "Every console owns a service, parks its getty and is started")
          (assert-equal #:expect '()
            #:got (filter (lambda (console)
                            (file-exists?
                             (format #f "~a/etc/sv/agetty-~a/run" live (car console))))
                          consoles)
            #:name "And none of them writes over the getty script every console shares")
          (assert-true (contains? gui "cage -s")
            #:name "The window is a compositor's, and Alt+F1 still reaches the installer")
          ;; A machine the kernel does not drive - a VM with no DRM device - must
          ;; not leave a compositor respawning on tty2: the console's getty is
          ;; what it gets instead.
          (assert-true (and (contains? gui "/dev/dri/card")
                         (contains? gui "exec agetty"))
            #:name "And a machine with no device to draw on gets the console back")
          ;; The window is a launcher now: the menu it draws is real Scheme in
          ;; the payload, and its own cases in live-menu-spec run it.  What is
          ;; worth asserting here is that the launcher finds the module and the
          ;; palette, since a launcher with a path one directory short is a
          ;; window onto a Guile error.
          (assert-true (contains? menu "(use-modules (heks-linux live-menu))")
            #:name "The window is a launcher for the module that draws it")
          (assert-true (contains? menu (format #f "-L ~a/src" (image-payload-path)))
            #:name "And it finds the payload the medium carries the modules in")
          (assert-true (contains? menu (format #f "~a/~a" (image-share-dir)
                                               (image-dialog-theme-filename)))
            #:name "And the palette the wizard is drawn with")
          ;; Live only: what an installed machine keeps is not a menu of the
          ;; medium's choices, and a file that reaches a disk is one nobody can
          ;; remove.
          (assert-true (not (file-exists?
                             (format #f "~a/~a/usr/local/lib/heks-linux/~a"
                                     directory (image-payload-dir)
                                     (image-live-gui-filename))))
            #:name "The window is the medium's alone: a disk never gets it")
          (assert-true (file-exists?
                        (format #f "~a/root/usr/local/lib/heks-linux/src~a"
                                directory "/heks-linux/live-menu.scm"))
            #:name "The modules the window loads travel in the payload"))))

(define (install-default-cases)
  "Return the cases for the boot entry that installs, and the live boot beside it.

The medium exists to put the system on a disk, so its boot menu's first entry is
that: `Install Heks GNU/Linux` boots it with `heks.install=1`, and a stage-1 core
service parks the login prompt and the window so the installer has the screen.
The live session is still one entry below, for a machine that wants to look at
the desktop first.
"
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-install-spec-~a" (getpid))))
         (live (format #f "~a/~a" directory (image-live-payload-dir)))
         (mode-service (format #f "~a/etc/runit/core-services/~a"
                               live (image-live-mode-filename)))
         (mode-contents (call-with-input-file mode-service get-string-all)))
    (list (assert-equal #:expect "heks.install=1"
            #:got (image-install-kernel-argument)
            #:name "The install entry's kernel argument has one spelling")
          (assert-true (file-exists? mode-service)
            #:name "The medium has a stage-1 service for the boot it was given")
          (assert-true (access? mode-service X_OK)
            #:name "Which stage 1 runs, so it is a program")
          (assert-true (contains? mode-contents "/proc/cmdline")
            #:name "It reads which entry the boot loader ran")
          (assert-true (contains? mode-contents (image-install-kernel-argument))
            #:name "And looks for the install entry's own argument")
          (assert-true (contains? mode-contents "/etc/sv/greetd/down")
            #:name "An install boot parks the login prompt")
          (assert-true (contains? mode-contents
                                  (format #f "/etc/sv/~a/down"
                                          (image-live-gui-filename)))
            #:name "And the window, so the installer has the screen")
          (assert-true (contains? (image-iso-script)
                                  (image-install-kernel-argument))
            #:name "The build launcher carries the argument the menu writes")
          (assert-true (contains? (image-live-installer-service) "heks-install")
            #:name "A live boot still boots to the wizard on tty1")
          (assert-true (contains? (image-quickstart) "Install Heks GNU/Linux")
            #:name "And the quickstart names the boot entry that starts it"))))

(define (installer-fetch-cases)
  "Return the cases for the fetch that brings the Guix installer.

The build fetches one shell script from one of two hosts, and the run that
produced this spec met two transient failures in a row: Codeberg reset the
stream (`curl: (92) HTTP/2 stream 1 reset by server`) and Savannah answered
`502`, and a build that had been going for an hour stopped on a network that
worked.  So a host is asked three times before the next one is tried, and this
is what drives that policy: the fetch comes out of the rendered script and is
run with `curl' stubbed to fail the way those two hosts did - the policy is the
subject, not the network."
  (let* ((directory (format #f "/tmp/heks-image-fetch-spec-~a" (getpid)))
         (driver (string-append directory "/driver.sh"))
         (script (image-config-script))
         (from (string-contains script "fetch_guix_installer() {"))
         (to (and from (string-contains script "\n}" from)))
         (function (and to (substring script from (+ 2 to)))))
    (catch 'system-error (lambda () (mkdir directory)) (lambda (key . args) #f))
    (call-with-output-file driver
                           (lambda (port)
                             (format port "#!/bin/bash
# Written by (veritas unit image-spec): the Guix installer's fetch, against a
# mirror that fails the way Codeberg and Savannah did.
set -euo pipefail
here=\"~a\"
first_fails=\"$1\"
second_fails=\"$2\"
asked=\"$here/asked.log\"
: > \"$asked\"
guix_installer=\"$here/guix-install.sh\"
guix_installer_urls=\"https://first.example/guix-install.sh
https://second.example/guix-install.sh\"
log() { echo \"log: $*\"; }
# The wait between attempts is the shell's business, not this script's: a test
# that sat through it would take half a minute to say what it already knows.
sleep() { :; }
# `curl' is handed a URL and a -o path by the fetch, and answers 22 - the status
# curl gives an HTTP error - once it has been asked as many times as this test
# says.  Each call is recorded, so the number of attempts is a fact and not a
# guess.
curl() {
    local previous=\"\" argument url=\"\" target=\"\"
    for argument in \"$@\"; do
        case \"$argument\" in
            http*) url=\"$argument\" ;;
        esac
        if [ \"$previous\" = -o ]; then target=\"$argument\"; fi
        previous=\"$argument\"
    done
    echo \"$url\" >> \"$asked\"
    local count
    count=$(grep -c \"^$url\\$\" \"$asked\" || true)
    case \"$url\" in
        *first.example*)
            if [ \"$count\" -le \"$first_fails\" ]; then return 22; fi ;;
        *second.example*)
            if [ \"$count\" -le \"$second_fails\" ]; then return 22; fi ;;
    esac
    printf '#!/bin/sh\\nexit 0\\n' > \"$target\"
}
~a
if fetch_guix_installer; then
    echo \"outcome: fetched\"
else
    echo \"outcome: gave up\"
fi
echo \"first asked $(grep -c '^https://first' \"$asked\" || true) times\"
echo \"second asked $(grep -c '^https://second' \"$asked\" || true) times\"
"
                                     directory function)))
    (let ((run (lambda (first-fails second-fails)
                 (let* ((port (open-input-pipe
                               (format #f "bash ~a ~a ~a 2>&1"
                                       driver first-fails second-fails)))
                        (output (get-string-all port)))
                   (close-pipe port)
                   output))))
      (let ((third-try (run 2 0))
            (next-host (run 99 0))
            (nothing (run 99 99)))
        (list (assert-true (contains? third-try "came from https://first.example")
                #:name "A host that fails twice is asked a third time")
              (assert-true (contains? next-host "came from https://second.example")
                #:name "A host that never answers leaves the next one the installer")
              (assert-true (contains? next-host "first asked 3 times")
                #:name "And it was asked three times before that")
              (assert-true (contains? nothing "outcome: gave up")
                #:name "With every host failing, the fetch fails rather than pretending")
              (assert-true (contains? nothing "second asked 3 times")
                #:name "After giving the last host its three tries"))))))

(define (leftover-cases)
  "Return the cases for the build this replaced.

The old image was declared to KIWI in XML, ran zypper and logged in through GDM
with autologin.  None of that survives; a word of it in a rendered file is a
word somebody will build on."
  (let ((all (all-build-text))
        (leftovers '("kiwi" "kiwi-ng" "zypper" "patterns-gnome" "gdm"
                     "autologin" "slowroll" "systemctl" "<image")))
    (list (assert-true (not (mentions-any? all leftovers))
            #:name "No openSUSE or KIWI vocabulary survives in the build"))))

(define (render-cases)
  "Return the cases for writing the build out."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-spec-~a" (getpid))))
         (consumed (payload-paths-consumed)))
    (list (assert-true (contains? directory "heks-image-spec")
            #:name "The renderer writes where it was told")
          (assert-true (file-exists? (format #f "~a/~a" directory
                                             (image-packages-filename)))
            #:name "The package list is one file")
          (assert-true (file-exists? (format #f "~a/~a" directory
                                             (image-config-script-filename)))
            #:name "The configuration phase is another")
          (assert-true (file-exists? (format #f "~a/root/etc/greetd/config.toml" directory))
            #:name "And the greeter's file is already in the payload")
          (assert-true (file-exists? (format #f "~a/root/etc/pam.d/~a" directory
                                             (image-chpasswd-pam-filename)))
            #:name "As is shadow's own chpasswd stack, in place of Void's silent one")
          (assert-true (file-exists? (format #f "~a/~a/~a" directory
                                             (image-payload-dir)
                                             (image-payload-script-filename)))
            #:name "As is the re-render script")
          (assert-true (and (pair? consumed)
                         (every (lambda (path)
                                  (file-exists?
                                   (format #f "~a/root~a" directory path)))
                                consumed))
            #:name "Every file config.sh reads from the payload was rendered")
          ;; The wizard's palette is a payload file like the quickstart: dialog
          ;; refuses to draw at all on a file it cannot parse, so what is
          ;; rendered has to be a whole theme and not a fragment of one.
          (assert-true (file-exists? (format #f "~a/root~a/~a" directory
                                             (image-share-dir)
                                             (image-dialog-theme-filename)))
            #:name "The dialog theme travels with both systems")
          (assert-true (and (contains? (image-dialog-theme) "screen_color")
                         (contains? (image-dialog-theme) "border_color")
                         (contains? (image-dialog-theme) "item_selected_color"))
            #:name "And is a whole theme, which is what dialog requires")
          (assert-true (contains? (image-dialog-theme) "(GREEN,BLACK")
            #:name "Green on the dark, as the medium's console is drawn")
          ;; The same theme again, in white on black and without a shadow: the
          ;; arc from green to white is not decoration for a person who cannot
          ;; separate the two, and the wizard asks which one to use before it
          ;; asks anything else.
          (assert-true (file-exists? (format #f "~a/root~a/~a" directory
                                             (image-share-dir)
                                             (image-dialog-theme-contrast-filename)))
            #:name "The high-contrast theme travels too")
          (assert-true (contains? (image-dialog-theme-contrast) "(WHITE,BLACK")
            #:name "And it is white on black")
          (assert-true (contains? (image-dialog-theme-contrast) "use_shadow = OFF")
            #:name "With no shadow to blur the frame")
          (assert-true (contains? (format #f "~a" (image-live-gui-menu))
                                  (format #f "~a/~a" (image-share-dir)
                                          (image-dialog-theme-filename)))
            #:name "The medium's window reads the same file")
          ;; A kernel upgrade on an installed machine runs the same hook that
          ;; ran during the build, so the settings that decide what the initramfs
          ;; is have to travel with the system and not only with the build.
          (let ((dracut (format #f "~a/root/etc/dracut.conf.d/~a" directory
                                (image-dracut-conf-filename))))
            (assert-true (and (file-exists? dracut)
                           (contains? (call-with-input-file dracut get-string-all)
                                      "hostonly=\"no\""))
              #:name "And the initramfs's own settings, for every later kernel")))))

(define (musl-cases)
  "Return the cases for the libc seam.

Musl is a parameter away, not a rewrite - but it is refused now, because the
collection's programs and lambdock come from a glibc Nix flake and Flatpak is
glibc-only.  The refusal
has to happen before anything is written, not at a login prompt."
  (list (assert-true (eq? 'glibc (target-libc))
          #:name "The image is glibc")
        (assert-true (string=? "x86_64" (xbps-arch))
          #:name "On the architecture Void spells that way, without the musl suffix")
        (assert-true (catch #t
                            (lambda ()
                              (parameterize ((target-libc 'musl))
                                (install-image-config #:dir "/tmp/heks-image-musl-spec"))
                              #f)
                            (lambda (key . args) #t))
          #:name "A musl build is refused, with a reason, before it writes anything")))

(define (snapshot-cases)
  "Return the cases for the snapshots an installed system keeps of itself.

The program, its verbs and the schedule are @code{(heks-linux snapshots)}'s and
are tested there.  What is asked here is the half that belongs to the image: the
payload carries both files, the configuration phase installs the program and
enables the service the way Void enables one, and the medium does none of it -
its root is a squashfs with no BTRFS subvolume to snapshot."
  (let ((directory (install-image-config
                    #:dir (format #f "/tmp/heks-image-snapshot-spec-~a" (getpid)))))
    (list (assert-true (not (eq? #f (member "heks-snapshot" image-services)))
            #:name "The installed system starts it at boot")
          (assert-true (contains? (image-config-script)
                                  "ln -sfn /etc/sv/heks-snapshot /etc/runit/runsvdir/default/")
            #:name "Enabled the way Void enables a service")
          (assert-true (eq? #f (member "heks-snapshot" (image-live-services)))
            #:name "The medium does not: it has no BTRFS root to snapshot")
          (assert-true (not (eq? #f (member "heks-snapshot" image-required-commands)))
            #:name "And the build refuses an image that does not carry it")
          (assert-true (contains? (image-config-script) "heks-snapshot")
            #:name "The configuration phase installs the program into /usr/local/bin")
          ;; Both are payload files: what the configuration phase installs, and the
          ;; service read where runit reads services.
          (assert-true (file-exists?
                        (format #f "~a/~a/~a" directory (image-payload-dir)
                                (snapshot-filename)))
            #:name "The payload carries the program")
          (assert-true (file-exists?
                        (format #f "~a/root/etc/sv/heks-snapshot/run" directory))
            #:name "And the service that runit reads"))))

(define (upgrade-cases)
  "Return the cases for the daily upgrade an installed system runs.

The program, its two halves and the schedule are @code{(heks-linux upgrade)}'s
and are tested there.  What is asked here is the image's half: the payload
carries the program and the runit service, the configuration phase enables it
for the system the medium installs, and mklive is never handed the name - it
enables the services it is given before it copies the payload, and a medium has
no installed system of its own to upgrade."
  (let ((directory (install-image-config
                    #:dir (format #f "/tmp/heks-image-upgrade-spec-~a" (getpid)))))
    (list (assert-true (not (eq? #f (member (upgrade-filename) image-services)))
            #:name "The installed system starts it at boot")
          (assert-true (contains? (image-config-script)
                                  (format #f "ln -sfn /etc/sv/~a /etc/runit/runsvdir/default/"
                                          (upgrade-filename)))
            #:name "Enabled the way Void enables a service")
          (assert-true (eq? #f (member (upgrade-filename) (image-live-services)))
            #:name "The medium does not: mklive enables before the payload is copied")
          (assert-true (file-exists?
                        (format #f "~a/~a/~a" directory (image-payload-dir)
                                (upgrade-filename)))
            #:name "The payload carries the program")
          (assert-true (file-exists?
                        (format #f "~a/root/etc/sv/~a/run" directory
                                (upgrade-filename)))
            #:name "And the service that runit reads"))))

(define (version-cases)
  "Return the cases for the version the two artefacts are named after.

The ISO and the rootfs tarball were named after a constant in
=image.scm= - =0.1.0= - while the tree was tagged v5.6.0: a file whose name said
a version this project never released, and a downloader with no way to tell
which release they had.  The version is the tag the build came from."
  (list (assert-equal #:expect "5.6.0"
          #:got (image-artefact-version "v5.6.0")
          #:name "The tag's leading v is the tag's spelling, not the version's")
        (assert-equal #:expect "5.5.8"
          #:got (image-artefact-version "5.5.8")
          #:name "A tag without one is used as it is")
        (assert-equal #:expect "5.6.0-3-gbe1de47"
          #:got (image-artefact-version "v5.6.0-3-gbe1de47")
          #:name "A build that is not on the tag says how far off it is")
        (assert-equal #:expect "5.6.0-dirty"
          #:got (image-artefact-version "v5.6.0-dirty")
          #:name "And one made from a modified tree says that too")
        (assert-equal #:expect "nightly-2026-01"
          #:got (image-artefact-version "vnightly/2026-01")
          #:name "A tag a filename cannot hold is folded, not dropped")
        (assert-equal #:expect #f
          #:got (image-artefact-version "")
          #:name "An empty answer is no version at all")
        (assert-equal #:expect #f
          #:got (image-artefact-version #f)
          #:name "And so is a git that could not answer")))

(define (boot-menu-cases)
  "Return the cases for the boot menu the image ships.

The menu is on both systems and the picture is the same file in both: the payload
carries the theme and the entries, and the medium's own GRUB and ISOLINUX menus
take the same rain from void-mklive's splash.  A build that loses either is a
medium that looks like Void's and an installed machine with no rescue shell."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-grub-spec-~a" (getpid))))
         (theme (format #f "~a/root~a" directory (grub-theme-path)))
         (picture (format #f "~a/root~a" directory (grub-background-path)))
         (entries (format #f "~a/root~a" directory (grub-entries-path)))
         (splash (format #f "~a/grub-splash.png" directory)))
    (list (assert-true (file-exists? theme)
            #:name "The payload carries the boot menu's theme")
          (assert-true (file-exists? picture)
            #:name "And the picture it draws")
          (assert-true (file-exists? entries)
            #:name "And the entries grub-mkconfig does not generate")
          (assert-true (file-exists? splash)
            #:name "The medium's own splash is the same picture")
          (assert-true (contains? (image-config-script)
                                  (format #f "check_path \"~a\"" (grub-theme-path)))
            #:name "And the build refuses an image whose menu is missing it"))))

(define (hardening-cases)
  "Return the cases for what the machine refuses and hides.

These are settings and not features: a machine that answers them wrong looks
exactly like one that answers them right until somebody is already on it.  So
they are a rendered file and a package, and the cases that matter are that the
file is there with the lines that mean something, and that the language the
wizard asked for has a locale to be."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-hardening-spec-~a" (getpid))))
         (path (format #f "~a/root~a" directory (image-hardening-path))))
    (list (assert-true (file-exists? path)
            #:name "The machine carries its hardening as a rendered drop-in")
          (assert-true (contains? (image-hardening-conf) "kernel.kptr_restrict = 1")
            #:name "Kernel addresses are not readable from user space")
          (assert-true (contains? (image-hardening-conf) "kernel.dmesg_restrict = 1")
            #:name "And the kernel log is root's")
          (assert-true (contains? (image-hardening-conf) "use_tempaddr = 2")
            #:name "A laptop's IPv6 address changes with the network")
          (assert-true (contains? (image-hardening-conf) "fs.protected_symlinks = 1")
            #:name "A link in a shared directory is not a handle on a file")
          (assert-true (contains? (image-hardening-conf) "tcp_syncookies = 1")
            #:name "A SYN flood does not exhaust the queue")
          (assert-true (not (contains? (image-hardening-conf) "ptrace_scope"))
            #:name "And nothing here stops a debugger attaching to a process")
          (assert-true (not (eq? #f (member "glibc-locales" (image-packages))))
            #:name "The locales the language answer needs are in the image"))))

(define (packaging-cases)
  "Return the cases for the Void packages this repository builds.

The collection's programs and Maak are programs of their own, and
`packaging/void/' holds the templates this repository builds with `maak
xbps-build'.  A copy is only worth keeping if it is complete: an empty checksum
is xbps-src stopping at the first package it is asked to build, and a pkgname
that is not the directory's name is a build whose output lands under a name
nobody looks for.  The archival URL is the template's own, so what is asked of
it is an https archive that names the version, not one particular forge's path."
  (list (assert-equal #:expect
          ;; The directory holds the collection's programs, the libraries they
          ;; need, the libraries a package's own gate needs, and the runner, and
          ;; nothing else: a template that has left `collection-desktop-names',
          ;; `collection-library-managers' or `collection-build-library-names'
          ;; behind is one `maak install-collection' would not install, and one
          ;; that is here without being named in those lists is a package nobody
          ;; asked for.
          (sort (append collection-desktop-names
                        (map car collection-library-managers)
                        collection-build-library-names
                        '("maak"))
                string<?)
          #:got (sort (scandir "packaging/void"
                               (lambda (name)
                                 (not (member name '("." "..")))))
                      string<?)
          #:name "Every program and library this tree names is here, and nothing else is")
        (assert-true (every (lambda (name)
                              ;; The four fields a build needs, read the way the
                              ;; build reads them: the URL with the template's
                              ;; variables expanded, so `https://...' is what
                              ;; curl is handed and not `${homepage}'.
                              (let ((package (find (lambda (candidate)
                                                     (string=? name
                                                               (collection-package-name
                                                                candidate)))
                                                   (collection-packages))))
                                (and package
                                  (string-prefix? "https://"
                                                  (collection-package-archive package))
                                  (not (string-null?
                                        (collection-package-version package)))
                                  (contains? (collection-package-archive package)
                                             (collection-package-version package))
                                  (= 64 (string-length
                                         (collection-package-checksum package)))
                                  #t)))
                            (append collection-desktop-names
                                    (map car collection-library-managers)
                                    '("maak")))
          #:name "Each names its package, its archive and a filled-in checksum")
        ;; The build is the rootfs and the medium both, so what it installs is
        ;; what the installed system keeps: a package the image carries is one
        ;; the distribution upgrades.
        (assert-true (every (lambda (name)
                              (if (member name image-rendered-commands) #t #f))
                            '("balkr" "gagn" "gna" "hittir" "kveld" "loka"
                              "skyla" "lambdock"))
          #:name "The setup check asks for the desktop's programs on the account's PATH")
        (assert-true (not (contains? (image-config-script) "nix-settings.scm"))
          #:name "Nothing in the render needs a Nix override for the session")
        (assert-true (not (contains? (image-setup-script) "heks-linux-desktop-nix"))
          #:name "And the setup script does not name a Nix category either")
        (assert-true (contains? (image-setup-script) "profile remove")
          #:name "A profile that still holds them has them taken out")))

(define (identity-cases)
  "Return the cases for the two files that say what a machine is.

@file{/etc/os-release} is the one the desktop's summary reads, and Void's
base-files ships it as a symlink into @file{/usr/lib}, which a package upgrade
rewrites - so the link goes and this tree's file takes its place.
@file{/etc/issue} is what a getty prints above the login prompt on every console
the prompt does not own."
  (let ((config (image-config-script))
        (directory (install-image-config
                    #:dir (format #f "/tmp/heks-image-identity-spec-~a" (getpid)))))
    (list (assert-true (contains? config "rm -f /etc/os-release")
            #:name "The base distribution's symlink is replaced, not written through")
          (assert-true
            (contains?
             config
             "install -m 644 /usr/local/lib/heks-linux/os-release /etc/os-release")
            #:name "The image installs the file that names this system")
          (assert-true (contains? config
                                  "install -m 644 /usr/local/lib/heks-linux/issue /etc/issue")
            #:name "And the banner its consoles print")
          ;; mklive copies its own /etc/issue into the rootfs before the payload,
          ;; so the payload has to carry one too or the medium's consoles print a
          ;; Void banner naming an installer this medium does not have.
          (assert-true (contains?
                        (call-with-input-file (format #f "~a/root/etc/issue" directory)
                                              get-string-all)
                        "Heks GNU/Linux")
            #:name "The payload's own banner lands last, on the medium as well")
          (assert-true (let ((text (call-with-input-file
                                    (format #f "~a/~a/etc/issue"
                                            directory (image-live-payload-dir))
                                    get-string-all)))
                         (and (contains? text "heks-install")
                           (not (contains? text "void-installer"))))
            #:name "And the medium's consoles say what to run, not void-installer")
          (assert-true
            (contains?
             config
             "check_path \"/etc/os-release\" \"what the system says it is\"")
            #:name "The readiness check asks for it")
          (assert-true (contains? config
                                  "check_path \"/etc/issue\" \"the banner a getty prints\"")
            #:name "And for the banner, so an image without them fails the build"))))

(define (boot-cases)
  "Return the cases for the boot screen.

The splash is four payload files - a theme, its script, the daemon's settings and
the service that ends it - plus the two packages that read them.  The service is
the half that has no counterpart on the distribution: plymouthd is started by the
initramfs and a runit machine has no unit to quit it."
  (let ((config (image-config-script))
        (directory (install-image-config
                    #:dir (format #f "/tmp/heks-image-boot-spec-~a" (getpid)))))
    (list (for-each (lambda (package)
                      (assert-true (packaged? package)
                        #:name (string-append package " is on the image")))
                    plymouth-packages)
          (assert-true (contains? config
                                  "ln -sfn /etc/sv/plymouth-quit /etc/runit/runsvdir/default/")
            #:name "The service that ends the splash is enabled at boot")
          (assert-true (file-exists?
                        (format #f "~a/root/usr/share/plymouth/themes/~a/~a.script"
                                directory plymouth-theme-name plymouth-theme-name))
            #:name "The theme's script is in the payload")
          (assert-true (file-exists?
                        (format #f "~a/root/etc/plymouth/plymouthd.conf" directory))
            #:name "And the daemon's settings say to use it")
          (assert-true (file-exists? (format #f "~a/root/etc/sv/plymouth-quit/run" directory))
            #:name "And the service is a run script")
          (assert-true (contains? config "check_path \"/etc/plymouth/plymouthd.conf\"")
            #:name "The readiness check asks for the boot screen"))))

(define (login-console-cases)
  "Return the cases for the console an installed machine logs in on, and for
how many eloginds run there.

Two things went wrong on the machines built from earlier trees, and both are
about a second program that nobody asked for.

Void's getty on tty1 is parked with a @file{down} file rather than left
unlinked.  The installer ends with @command{xbps-reconfigure -fa}, which re-runs
runit-void's post-install, and that re-links every getty whose @file{down} file
is absent - so a payload that only deleted the link had its getty back by the
end of the install, drawing a login prompt over greetd's box on the same
console, in the same colours, one keystroke apart.

elogind has a second starter of its own: the package ships a D-Bus activation
file, so a client that asks for @code{org.freedesktop.login1} before the
supervised daemon owns the name gets a second elogind - one Void's wrapper never
mounted a cgroup for, so the session it should register cannot start, which is
a login that fails.  The runit service then finds the pid file taken, exits with
@code{already running as PID}, and runsv starts it again as fast as it can fork.
Stage 1 removes the file, which is the one place a package upgrade cannot put it
back."
  (let ((directory (install-image-config
                    #:dir (format #f "/tmp/heks-image-login-spec-~a" (getpid))))
        (config (image-config-script)))
    (list (assert-true (file-exists?
                        (format #f "~a/root/etc/sv/agetty-tty1/down" directory))
            #:name "The getty on greetd's console is parked, and the payload keeps it parked")
          (assert-true (not (file-exists?
                             (format #f "~a/root/etc/sv/agetty-tty1/run" directory)))
            #:name "And the payload writes nothing over the script every console shares")
          (assert-true (not (file-exists?
                             (format #f "~a/root/etc/sv/agetty-tty2/down" directory)))
            #:name "And the consoles that keep a getty keep it")
          (assert-true (let ((file (format #f "~a/root/etc/runit/core-services/~a"
                                           directory (image-elogind-core-service-filename))))
                         (and (file-exists? file)
                           (contains? (call-with-input-file file get-string-all)
                                      "org.freedesktop.login1.service")))
            #:name "Stage 1 takes elogind's D-Bus activation away, so one elogind runs")
          (assert-true (contains? config "ln -sfn /etc/sv/elogind /etc/runit/runsvdir/default/")
            #:name "And the supervised elogind is how the machine starts it"))))

;;; The setup script's two renderings.  The Void image is the path, and its
;;; `heks-setup' is rendered for the target's init system; Debian gets the same
;;; script with the systemd half, which the Debian medium carries.  The suite
;;; pins runit for the rest of the cases, so what they assert is a fact about the
;;; target rather than about the host the suite runs on.
(define (systemd-setup-cases)
  "Return the cases for a setup script rendered for a systemd machine."
  (let ((script (parameterize ((init-system 'systemd))
                  (image-setup-script))))
    (list (assert-true (contains? script "systemctl enable \"$service\"")
            #:name "A systemd machine enables the two units it already has")
          (assert-true (not (contains? script "/etc/sv/guix-daemon"))
            #:name "And nothing writes a runit service it will never read")
          (assert-true (contains? script "[ ! -d /run/systemd/system ]")
            #:name "A chroot with no systemd running is told apart by its /run")
          (assert-true (contains? script
                                  "systemctl is-enabled \"$1\" >/dev/null 2>&1")
            #:name "And the readiness check asks systemd whether it starts")
          ;; Nix is the development tooling, not a requirement: a machine that
          ;; never installed it still gets a rendered desktop, so the script asks
          ;; whether it is there instead of dying when it is not.
          (assert-true (contains? script "nix_available=1")
            #:name "A machine without Nix is asked about, not refused")
          (assert-true (contains? script "nix is not installed")
            #:name "And one sentence says what that means"))))

;;; The machine a script runs on is not the machine that renders it.  The build
;;; runs on whatever a developer has - usually systemd - and describes Void,
;;; whose init system is runit.  `init-system' answers with the host's own init
;;; system, so these cases render the Void image as if the host ran systemd: what
;;; comes out must still be runit, because a config.sh full of `systemctl enable'
;;; stops at its first service with `systemctl: command not found', and the
;;; services it was meant to enable are never enabled at all.
(define (host-init-cases)
  "Return the cases for the Void image rendered on a systemd host."
  (parameterize ((init-system 'systemd))
    (let* ((directory (install-image-config
                       #:dir (format #f "/tmp/heks-image-host-init-spec-~a" (getpid))))
           (config (image-config-script))
           (setup (format #f "~a/root/usr/local/lib/heks-linux/~a"
                          directory (image-setup-filename))))
      (list (assert-true (contains? config
                                    "ln -sfn /etc/sv/greetd /etc/runit/runsvdir/default/")
              #:name "A systemd host still renders the Void image's services the runit way")
            (assert-true (not (contains? config "systemctl"))
              #:name "And nothing in its configuration phase calls systemctl")
            (assert-true (contains? (call-with-input-file setup get-string-all)
                                    "ln -sfn \"/etc/sv/$service\" /etc/runit/runsvdir/default/")
              #:name "Nor does the setup the medium carries, which runs on the same machine")
            (assert-true (not (contains? (call-with-input-file setup get-string-all)
                                         "systemctl"))
              #:name "Which has no systemd on it either")))))

(define (initramfs-cases)
  "Return the cases for the initramfs the image's own kernel hook builds.

Void's kernel post-install hook runs dracut inside the target, and dracut builds
a host-only image when nothing says otherwise: one carrying the modules of the
machine that ran the build, which is exactly the machine a medium is not built
for.  So the image carries a drop-in that says otherwise, and a person whose
image is for their own machine flips one parameter."
  (let ((conf (image-dracut-conf))
        (rootfs (image-rootfs-script)))
    (list (assert-true (contains? conf "hostonly=\"no\"")
            #:name "The initramfs is generic, so the medium boots elsewhere")
          (assert-true (contains? (parameterize ((image-dracut-hostonly? #t))
                                    (image-dracut-conf))
                                  "hostonly=\"yes\"")
            #:name "And an image built for one machine can say which")
          ;; The step that copies the drop-in into the target before the
          ;; kernel's hook reads it is `image-build-spec''s, which runs it; what
          ;; the renderer owns is the file's name, and that the launcher hands it
          ;; over: a program that guessed the name would copy a neighbour.
          (assert-true (contains? rootfs (format #f "~s" (image-dracut-conf-filename)))
            #:name "The build is told which drop-in to carry"))))

(define (firewall-cases)
  "Return the cases for the host firewall.

A machine with no rules accepts an inbound connection to whatever it happens to
be listening on, and the failure is silent: nothing looks wrong until somebody
else on the same network opens the port.  So the cases are the ruleset, the
package that reads it, and the service that applies it at boot."
  (let* ((directory (install-image-config
                     #:dir (format #f "/tmp/heks-image-firewall-spec-~a" (getpid))))
         (path (format #f "~a/root~a" directory (image-firewall-path))))
    (list (assert-true (file-exists? path)
            #:name "The machine carries a ruleset at /etc/nftables.conf")
          (assert-true (contains? (image-firewall-conf) "policy drop;")
            #:name "The input chain drops what it was not told to accept")
          (assert-true (contains? (image-firewall-conf)
                                  "ct state established,related accept")
            #:name "Replies to what this machine asked for get through")
          (assert-true (contains? (image-firewall-conf) "iif lo accept")
            #:name "So does loopback, or no local service is reachable")
          (assert-true (contains? (image-firewall-conf) "icmp")
            #:name "And the ICMP a network needs to work at all")
          (assert-true (contains? (image-firewall-conf)
                                  "udp dport 5353 accept")
            #:name "mDNS, so the machine joins a network before it uses one")
          ;; libvirt's NAT network keeps its DHCP server, dnsmasq, on this
          ;; machine, and the request a guest broadcasts arrives through this
          ;; machine's own input chain on the bridge - dropped by the policy, a
          ;; QEMU/KVM guest answers "IP configuration could not be reserved" and
          ;; never gets an address.
          (assert-true (contains? (image-firewall-conf)
                                  "iifname \"virbr*\" udp dport { 53, 67, 547 } accept")
            #:name "A guest on libvirt's bridge can ask this machine's DHCP server")
          ;; And it is the same dnsmasq that answers the guest's own lookups, on
          ;; the same bridge: without port 53 the guest has an address and a
          ;; route, so the installer calls itself online, and every URL it opens
          ;; fails with "Transient resolver failure" - the packages the install
          ;; fetched during the guest and update phases never arrived.
          (assert-true (contains? (image-firewall-conf)
                                  "iifname \"virbr*\" tcp dport 53 accept")
            #:name "And the answer too big for a datagram gets its TCP fallback")
          (assert-true (not (contains? (image-firewall-conf) "ssh"))
            #:name "No inbound SSH rule: no image here starts sshd")
          (assert-true (not (eq? #f (member "nftables" (image-packages))))
            #:name "The package that reads the ruleset is in the image")
          (assert-true (not (eq? #f (member "nftables" image-services)))
            #:name "And the service that applies it starts at boot")
          (assert-true (contains? (image-config-script)
                                  "ln -sfn /etc/sv/nftables /etc/runit/runsvdir/default/")
            #:name "Enabled the way Void enables a service"))))

(define (bluetooth-cases)
  "Return the cases for the Bluetooth daemon.

@code{bluez} is a package on both targets and a package is not a daemon: on Void
nothing starts @command{bluetoothd} until its service is linked, and with no
daemon @command{bluetoothctl show} waits instead of failing.  That is not a
stopped service a person sees - it is a bar whose Bluetooth reading is a command
that has to be killed, and a tile that says the machine has no Bluetooth.  So the
case is the link, and the package that makes the link necessary."
  (list (assert-true (not (eq? #f (member "bluez" (image-packages))))
          #:name "The package that ships the daemon is in the image")
        (assert-true (not (eq? #f (member "bluetoothd" image-services)))
          #:name "And the installed system is told to start it")
        (assert-true (contains? (image-config-script)
                                "ln -sfn /etc/sv/bluetoothd /etc/runit/runsvdir/default/")
          #:name "Enabled the way Void enables a service")
        ;; The medium starts it too: a keyboard paired while the installer runs
        ;; is a keyboard that works while the installer runs.
        (assert-true (not (eq? #f (member "bluetoothd" (image-live-services))))
          #:name "The medium starts it as well")))

(define (power-profile-cases)
  "Return the cases for the power-profile daemon.

The bar's power-profile module runs @command{powerprofilesctl} and hides itself
when that prints nothing, so a machine with the module and no daemon is a
desktop with no power tile and no way to tell a missing tile from a broken
reading.  @code{power-profiles-daemon} is on the session list on all three
targets for that reason; these are the cases that keep it running and not merely
installed."
  (list (assert-true (not (eq? #f (member "power-profiles-daemon"
                                          (image-packages))))
          #:name "The package the reading's client comes from is in the image")
        (assert-true (not (eq? #f (member "power-profiles-daemon"
                                          image-services)))
          #:name "And the installed system is told to start the daemon")
        (assert-true
          (contains?
           (image-config-script)
           "ln -sfn /etc/sv/power-profiles-daemon /etc/runit/runsvdir/default/")
          #:name "Enabled the way Void enables a service")))

(define (virtualisation-cases)
  "Return the cases for the daemons behind virt-manager.

A KVM host is a package list and two services: `libvirt' owns the guests and the
network they sit on, and `virt-manager' is only a window onto it - so a machine
with the packages and no daemon is a manager that opens, cannot connect, and says
so in a dialog nobody can act on.  The second is `virtlogd', which `libvirtd'
hands a guest's console to over a socket and never starts.  The links are the
same one Bluetooth's is, and for the same reason: Void ships the services and
links nothing."
  (list (assert-true (not (eq? #f (member "qemu" (image-packages))))
          #:name "The monitor a guest runs on is in the image")
        (assert-true (not (eq? #f (member "libvirt" (image-packages))))
          #:name "So is the daemon that owns the guests")
        (assert-true (not (eq? #f (member "virt-manager" (image-packages))))
          #:name "And the window a person opens onto them")
        (assert-true (not (eq? #f (member "libvirtd" image-services)))
          #:name "And the installed system is told to start the daemon")
        (assert-true (contains? (image-config-script)
                                "ln -sfn /etc/sv/libvirtd /etc/runit/runsvdir/default/")
          #:name "Enabled the way Void enables a service")
        ;; libvirtd connects to virtlogd's socket and never starts the daemon:
        ;; with the link missing, the first guest dies in createXML with
        ;; "Failed to connect socket to '/run/libvirt/virtlogd-sock'".
        (assert-true (not (eq? #f (member "virtlogd" image-services)))
          #:name "And the log daemon libvirtd connects to, which it does not start")
        (assert-true (contains? (image-config-script)
                                "ln -sfn /etc/sv/virtlogd /etc/runit/runsvdir/default/")
          #:name "Enabled with the same link")))

(define (model-cases)
  "Return the cases for the model's absence from the medium.

The builder running the suite may itself have the model installed; the render
must not carry it into the medium, so the case plays such a builder with a
fixture and asks the payload."
  (let* ((fixture (format #f "/tmp/heks-image-model-fixture-~a" (getpid)))
         (directory (format #f "/tmp/heks-image-no-model-spec-~a" (getpid)))
         (paths (write-model-fixture! fixture)))
    (system* "rm" "-rf" directory)
    (parameterize ((model-weights-dir (first paths))
                   (model-runner-dir (second paths))
                   (model-runner-stamp (third paths)))
      (let ((installed? (model-installed?)))
        (install-image-config #:dir directory)
        (let ((card (slurp-or-empty
                     (format #f "~a/root/usr/local/lib/heks-linux/~a/.config/heill/settings.scm"
                             directory (image-home-dir)))))
          (list
           (assert-true installed?
             #:name "The builder this case plays has the model installed")
           (assert-true (not (string-null? card))
             #:name "The welcome card is still rendered into the payload")
           (assert-true (not (contains? card "Ask the local model"))
             #:name "And carries no row offering a model the medium has not got")
           (assert-equal #:expect '()
             #:got (filter model-artefact? (tree-files directory))
             #:name "The medium carries no weights, runner, corpus or desktop entry")))))))

(define image-suite
  (suite "Void Image Suite"
    (test "The Package List Is A Session" (package-cases))
    (test "The Greeter Is The Terminal Prompt" (greeter-cases))
    (test "The System Says What It Is" (identity-cases))
    (test "The Boot Screen Is Heks" (boot-cases))
    (test "One Login Runs On The Console" (login-console-cases))
    (test "The Build Scripts Are Launchers" (launcher-cases))
    (test "Services Are Enabled The Way Void Enables Them" (service-cases))
    (test "A systemd machine gets its own setup script" (systemd-setup-cases))
    (test "The Image Is Rendered For Its Own Init System" (host-init-cases))
    (test "The Account Can Administer The Machine" (admin-cases))
    (test "The Downloads Run Beside The Editor" (download-cases))
    (test "The Editor Is Built From Master" (editor-cases))
    (test "The First Login Has A Home" (first-home-cases))
    (test "The Medium Carries No Model" (model-cases))
    (test "The Machine Has A Log To Write To" (logging-cases))
    (test "The Prompt Offers Every Session" (session-list-cases))
    (test "The Desktop Is Rendered As Its Owner" (session-cases))
    (test "The Medium's Home Is Given Without Clobbering" (home-copy-cases))
    (test "The Package Sets And The Pull Run Together" (packages-cases))
    (test "The Two Jobs Overlap, And Only The Pull Is Fatal" (jobs-cases))
    (test "The Login Asks For No Password When It Was Answered" (autologin-cases))
    (test "Both Stores Are Installed And Started" (store-cases))
    (test "The Guix Installer Is Fetched Until A Host Answers" (installer-fetch-cases))
    (test "The Build Checks Itself" (finish-cases))
    (test "The Medium Installs Itself" (installer-cases))
    (test "The Medium Boots Into The Installer" (live-cases))
    (test "The Install Entry Is The Default Boot" (install-default-cases))
    (test "One Service Owns The Console" (medium-console-cases))
    (test "The Initramfs Is Built For Any Machine" (initramfs-cases))
    (test "Nothing From The Old Image Survives" (leftover-cases))
    (test "It Is Rendered Before It Ships" (render-cases))
    (test "The Installed System Snapshots Itself" (snapshot-cases))
    (test "The Installed System Upgrades Itself" (upgrade-cases))
    (test "The Machine Is Not A Soft Target" (hardening-cases))
    (test "What It Was Not Asked For Does Not Get In" (firewall-cases))
    (test "Bluetooth Is A Daemon, Not Only A Package" (bluetooth-cases))
    (test "The Power Tile Has A Daemon Behind It" (power-profile-cases))
    (test "A Guest Has A Daemon To Run On" (virtualisation-cases))
    (test "The Boot Menu Is The Palette, On Both Systems" (boot-menu-cases))
    (test "The Artefacts Are Named After The Tag" (version-cases))
    (test "It Builds The Collection's Void Packages" (packaging-cases))
    (test "The Target Is glibc, For Now" (musl-cases))))

(define (spec)
  (parameterize ((init-system 'runit))
    (veritas-run image-suite)))
