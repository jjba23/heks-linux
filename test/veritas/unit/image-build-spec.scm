;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; Unit tests for (heks-linux image build): the Void medium's two build scripts.
;;
;; No case here can run a build - it is a couple of hours, a dozen gigabytes and
;; root - so what it can do is run the *launcher* against stubs that record the
;; argument vector of every program it starts, and read back the order.  That is
;; what the shell could never be asked: the steps are now data, and the case
;; asserts the flags void-mklive is handed, the mount that is up before the
;; configuration phase runs, and the unmount that is down before the packing.
;;
;; The machine the cases play against is a description: a payload with the
;; modules the launcher loads, the package list, `config.sh', the dracut drop-in,
;; and a void-mklive with the two scripts where it looks for them.

;;; Code:

(define-module (veritas unit image-build-spec)
  #:use-module (veritas veritas)
  #:use-module (veritas support)
  #:use-module (heks-linux image)
  #:use-module (heks-linux image build)
  #:use-module (heks-linux platform)
  #:use-module (ice-9 format)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:export (spec))

(define (contains? haystack needle)
  "Return @code{#t} when @var{needle} occurs in @var{string} @var{haystack}."
  (not (eq? #f (string-contains haystack needle))))

(define (tree-source)
  "Return the checkout's @file{src} directory, as an absolute path."
  (let ((directory (source-tree "heks-linux/image")))
    (if (string-prefix? "/" directory)
      directory
      (format #f "~a/~a" (getcwd) directory))))

(define (prefix)
  "Return the artefact's name without the architecture, as the renderer names it."
  (format #f "~a-~a" image-name (image-version)))

(define (touch path contents)
  "Write a file at @var{path} holding @var{contents}, making its directory."
  (make-directories (dirname path))
  (call-with-output-file path (lambda (port) (display contents port)))
  path)

(define (executable-touch path contents)
  "Write @var{contents} at @var{path} and make it a program."
  (chmod (touch path contents) #o755))

(define* (description-machine name #:key (live? #f))
  "Return a machine holding the description the launcher expects to be in.

The payload carries the modules at the path the medium has them at - the
launcher's own directory is the description, so a case that renders a launcher
into the machine's @file{bin} is a case with a description whose payload is one
symlink to the tree being read.
"
  (let* ((machine (test-machine name))
         (dir (machine-bin machine))
         (payload (format #f "~a/~a/usr/local/lib/heks-linux" dir
                          (image-rootfs-payload-dir))))
    (make-directories payload)
    (symlink (tree-source) (format #f "~a/src" payload))
    (touch (format #f "~a/~a" dir (image-packages-filename)) "bash\ncurl\n")
    (touch (format #f "~a/~a" dir (image-config-script-filename)) "#!/bin/bash\n")
    (touch (format #f "~a/~a/etc/dracut.conf.d/~a" dir (image-rootfs-payload-dir)
                   (image-dracut-conf-filename))
           (image-dracut-conf))
    (executable-touch (format #f "~a/void-mklive/mkrootfs.sh" dir) "#!/bin/sh\n")
    (executable-touch (format #f "~a/void-mklive/mklive.sh" dir) "#!/bin/sh\n")
    (when live?
      (touch (format #f "~a/~a/quickstart.txt" dir (image-live-payload-dir))
             "install it")
      (touch (format #f "~a/grub-splash.png" dir) "not really a picture")
      (touch (format #f "~a/~a-rootfs.~a.tar.xz" dir (prefix) (xbps-arch))
             "not really a rootfs")
      ;; The two templates void-mklive copies its boot menus from: the build
      ;; patches them, and the stubs carry the lines it looks for.
      (touch (format #f "~a/void-mklive/isolinux/isolinux.cfg.in" dir)
             "UI vesamenu.c32
TIMEOUT 150
ONTIMEOUT linux

LABEL linux
MENU LABEL Void Linux
KERNEL /boot/vmlinuz
")
      (touch (format #f "~a/void-mklive/grub/grub_void.cfg.pre" dir)
             "export voidlive

# Set default menu entry
default=linux
timeout=15
timeout_style=menu

if [ cpuid -l ]; then
"))
    machine))

(define (stub-body-roothpath)
  "Return a stub body that prints the two variables void-mklive reads.

The two are set for the command and not for this process, so the only way a case
can see them is the program that inherits them - which is the stub in the
mkrootfs/mklive position.
"
  "printf 'ROOTDIR=%s SPLASH_IMAGE=%s\\n' \"${ROOTDIR:-}\" \"${SPLASH_IMAGE:-}\"")

(define (calls-to machine names)
  "Return the calls @var{machine} recorded, keeping the ones in @var{names}."
  (filter (lambda (call) (member (car call) names))
          (machine-calls machine)))

(define (index-of call calls)
  "Return the position of @var{call} in @var{calls}, or @code{#f}.
@var{call} is compared by @code{equal?}, so the first one of several."
  (let loop ((rest calls) (at 0))
    (cond [(null? rest) #f]
          [(equal? (car rest) call) at]
          [else (loop (cdr rest) (+ at 1))])))

(define (build-stubs)
  "Return the stubs a build of the installed system needs, and nothing more.

`nice' is where void-mklive's script is run from, so its recorded argv is the
whole of the mkrootfs command; `mountpoint' answers 1 because a machine in a
case has nothing mounted, and `chroot' is the target, which is a stub because
the target is not there.
"
  (list (list "nice" (stub-body-roothpath))
        (list "ln" "exit 0")
        (list "rm" "exit 0")
        (list "tar" "exit 0")
        (list "cp" "exit 0")
        (list "install" "exit 0")
        (list "chown" "exit 0")
        (list "mount" "exit 0")
        (list "umount" "exit 0")
        (list "mountpoint" "exit 1")
        (list "chroot" "exit 0")
        (list "sha256sum" "printf 'cafebabe0  /nowhere\\n'")))

(define (rootfs-cases)
  (suite "The installed system's build"
    (test "It Runs The Steps In The Order A Build Needs"
      (let* ((machine (description-machine "image-rootfs"))
             (dir (machine-bin machine))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script)))
             (run (machine-run machine path '() #:stubs (build-stubs)))
             (work (format #f "~a/work-rootfs" dir))
             (calls (machine-calls machine))
             (programs (map car calls)))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The build finishes")
        (assert-equal #:expect
          (list "nice" "-n" "19" "./mkrootfs.sh" "-b" "base-system" "-z" "none"
                "-r" (xbps-repository) "-o" (format #f "~a/work-base.tar" dir)
                (xbps-arch))
          #:got (car (calls-to machine '("nice")))
          #:name "The base comes from mkrootfs.sh, low priority and uncompressed")
        (assert-true (contains? (cdr run) "the base: mkrootfs.sh")
          #:name "And the build says which phase it is in")
        (assert-equal #:expect
          (list "chroot" work "xbps-install" "-Suy" "--yes" "bash" "curl")
          #:got (find (lambda (call) (member "xbps-install" call)) calls)
          #:name "The packages are installed inside the target, by name")
        (assert-equal #:expect
          (list "chroot" work "/bin/bash" "/usr/local/lib/heks-linux/config.sh")
          #:got (find (lambda (call) (and (member "/bin/bash" call))) calls)
          #:name "And the configuration phase runs in it")
        (assert-true (contains? (cdr run) "no collection packages")
          #:name "A build without `maak xbps-build' says what it is not carrying")
        ;; The mounts: the pseudo filesystems and the editor's cache are up
        ;; before anything configures the target, and down before it is packed -
        ;; the packing is `--one-file-system', so a mount left up is a mount the
        ;; tarball skips and `rm' walks past.
        (assert-true (< (index-of (list "mount" "--rbind" "/proc"
                                        (format #f "~a/proc" work))
                                  calls)
                        (index-of (list "chroot" work "xbps-query" "-l") calls))
          #:name "The pseudo filesystems are mounted before the packages are configured")
        (assert-true (< (index-of (list "mount" "--bind"
                                        (format #f "~a/emacs-build" dir)
                                        (format #f "~a/var/tmp/heks-emacs-build" work))
                                  calls)
                        (index-of (list "chroot" work "/bin/bash"
                                        "/usr/local/lib/heks-linux/config.sh")
                                  calls))
          #:name "And the editor's cache is there before the editor is built")
        (assert-true (< (last (map (lambda (call) (index-of call calls))
                                   (calls-to machine '("umount"))))
                        (index-of (list "tar" "-C" work "--one-file-system"
                                        "--xattrs" "-I" "xz -T0 -6" "-cpf"
                                        (format #f "~a/~a-rootfs.~a.tar.xz"
                                                dir (prefix) (xbps-arch))
                                        ".")
                                  calls))
          #:name "Everything is unmounted before the tarball is written")
        (assert-true (if (member "tar" programs) #t #f)
          #:name "The artefact is tar's")
        (assert-true (file-exists?
                      (format #f "~a/~a-rootfs.~a.tar.xz.sha256" dir (prefix)
                              (xbps-arch)))
          #:name "With a checksum written beside it")
        (assert-true (contains?
                      (call-with-input-file
                       (format #f "~a/~a-rootfs.~a.tar.xz.sha256" dir (prefix)
                               (xbps-arch))
                       get-string-all)
                      (format #f "~a-rootfs.~a.tar.xz" (prefix) (xbps-arch)))
          #:name "That names the artefact's own file")))
    (test "The Drop-In Reaches The Target Before The Kernel's Hook"
      ;; Void's kernel post-install hook runs dracut when the package is
      ;; installed, and the payload's copy of the drop-in lands after that - one
      ;; kernel too late to say `hostonly="no"' to the initramfs the medium
      ;; carries.
      (let* ((machine (description-machine "image-dracut"))
             (dir (machine-bin machine))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script))))
        (machine-run machine path '() #:stubs (build-stubs))
        (let ((calls (machine-calls machine))
              (drop-in (list "install" "-D" "-m" "644"
                             (format #f "~a/~a/etc/dracut.conf.d/~a" dir
                                     (image-rootfs-payload-dir)
                                     (image-dracut-conf-filename))
                             (format #f "~a/work-rootfs/etc/dracut.conf.d/~a" dir
                                     (image-dracut-conf-filename)))))
          (assert-true (if (member drop-in calls) #t #f)
            #:name "The drop-in is copied in before the packages")
          (assert-true (< (index-of drop-in calls)
                          (index-of (list "chroot" (format #f "~a/work-rootfs" dir)
                                          "xbps-install" "-Suy" "--yes" "bash" "curl")
                                    calls))
            #:name "Which is what makes it early enough"))))
    (test "A Base That Was Never Configured Stops The Build"
      ;; mkrootfs.sh does not stop when a package fails to configure, so the
      ;; tarball it hands back can hold one that was never configured and the
      ;; image packed from it boots into a system whose post-install steps never
      ;; ran.  `uu' is xbps's word for unpacked and not configured.
      (let* ((machine (description-machine "image-unconfigured"))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script)))
             (run (machine-run machine path '()
                               #:stubs `(("chroot" "printf 'uu  bash-5.2_1\\n'")
                                         ,@(remove (lambda (stub)
                                                     (string=? (car stub) "chroot"))
                                                   (build-stubs))))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-true (contains? (cdr run) "never configured: bash-5.2_1")
          #:name "And names the package the base left behind")))
    (test "A Mount From A Build That Died Stops It, With The Command That Cleans It"
      ;; A mount from a build that died here is not deleted: `rm -rf' of the work
      ;; directory would descend into it and delete the host's own filesystem.
      (let* ((machine (description-machine "image-leftover"))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script)))
             (run (machine-run machine path '()
                               #:stubs `(("mountpoint" "exit 0")
                                         ,@(remove (lambda (stub)
                                                     (string=? (car stub) "mountpoint"))
                                                   (build-stubs))))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-true (contains? (cdr run) "maak image-clean")
          #:name "And says what removes it")))
    (test "A Mount That Will Not Unmount Is Detached"
      ;; `umount -R' stops at the first child it cannot unmount and leaves the
      ;; tree mounted, and the packing's `--one-file-system' then refuses to walk
      ;; into it.  A detached mount is not a mountpoint, so the directory
      ;; underneath is what gets deleted.
      (let* ((machine (description-machine "image-detach"))
             (dir (machine-bin machine))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script))))
        ;; `mountpoint' answers 0 only once the build has tried to unmount the
        ;; tree and `umount' has said it would not: before that, the same
        ;; question is the leftover check, which must not stop a clean build.
        (machine-run
         machine path '()
         #:stubs `(("mountpoint"
                    ,(format #f "m=~a/umount-tried
[ -f \"$m\" ] || exit 1
case \"${!#}\" in
    */dev) exit 0 ;;
    *) exit 1 ;;
esac"
                             dir))
                   ("umount"
                    ,(format #f "case \"$*\" in
    *-f*) touch ~a/umount-tried; exit 1 ;;
    *) exit 0 ;;
esac"
                             dir))
                   ,@(remove (lambda (stub)
                               (member (car stub) '("mountpoint" "umount")))
                             (build-stubs))))
        (assert-true (if (find (lambda (call) (member "-l" call))
                               (calls-to machine '("umount")))
                       #t #f)
          #:name "The tree that would not come off is detached")))
    (test "The Install Is Asked Again When The Mirror Is Mid-Publish"
      ;; A repository publishes its packages before the index that names them,
      ;; so an install caught in between asks for a version whose files are
      ;; already gone.  The build drops the index the target cached and asks
      ;; again; what it must not do is lose the hour of downloads behind it.
      (let* ((machine (description-machine "image-retry"))
             (dir (machine-bin machine))
             (work (format #f "~a/work-rootfs" dir))
             (counter (format #f "~a/count" dir))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script))))
        (touch (format #f "~a/var/db/xbps/x86_64-repodata" work) "an index")
        (let ((run (machine-run
                    machine path '()
                    #:stubs `(("chroot" ,(format #f "case \"$*\" in
    *xbps-install*) n=$(cat ~a 2>/dev/null || printf 0); n=$((n + 1))
        printf '%s' $n > ~a; [ \"$n\" -ge 3 ] ;;
    *) exit 0 ;;
esac" counter counter))
                              ,@(remove (lambda (stub) (string=? (car stub) "chroot"))
                                        (build-stubs))))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The build finishes once the third install works")
          (assert-equal #:expect 3
            #:got (length (filter (lambda (call)
                                    (and (equal? (car call) "chroot")
                                      (member "xbps-install" call)))
                                  (machine-calls machine)))
            #:name "The install is asked three times")
          (assert-equal #:expect "3"
            #:got (call-with-input-file counter get-string-all)
            #:name "Which is the count of attempts the stub saw")
          (assert-true (not (file-exists?
                             (format #f "~a/var/db/xbps/x86_64-repodata" work)))
            #:name "And the index it cached is dropped between the attempts"))))
    (test "A Build Takes A Mount Namespace Of Its Own"
      ;; A build that dies - out of memory, out of disk, a terminal closed at the
      ;; wrong moment - must take its mounts with it, or the next run's `rm -rf'
      ;; walks into the host's /dev.
      (let* ((machine (description-machine "image-isolate"))
             (dir (machine-bin machine))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script)))
             (run (machine-run machine path '()
                               #:stubs (cons (list "unshare" "exit 0")
                                             (build-stubs))
                               #:env (list (format #f "HEKS_IMAGE_SELF=~a" path)))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The launcher hands over to an isolated copy of itself")
        (assert-equal #:expect
          (list "unshare" "--mount" "--propagation" "private" "--" path dir)
          #:got (last (calls-to machine '("unshare")))
          #:name "Which is the same launcher, with the description it was given")
        ;; The isolated copy *is* the build.  A process that carried on after
        ;; starting it built the image a second time, which is one build too many
        ;; and, on the one machine where the namespace was really made, a
        ;; `chroot' install counted one attempt more than the mirror asked for.
        (assert-equal #:expect 2
          #:got (length (machine-calls machine))
          #:name "And nothing runs after it: the probe, then the copy")))))

(define (argument-value argv flag)
  "Return the word after @var{flag} in @var{argv}, or @code{#f}.

void-mklive takes its settings as flags, and the case that matters is that the
program handed it the value the renderer read - not that the list is in one
particular order.
"
  (let ((at (list-index (lambda (word) (string=? word flag)) argv)))
    (and at (list-ref argv (+ at 1)))))

(define (iso-cases)
  (suite "The live medium's build"
    (test "It Collects The Payload And Hands It To mklive"
      (let* ((machine (description-machine "image-iso" #:live? #t))
             (dir (machine-bin machine))
             (payload (format #f "~a/payload-iso" dir))
             (path (render-script! machine (image-iso-script-filename)
                                   (image-iso-script)))
             (run (machine-run machine path '()
                               #:stubs (remove (lambda (stub)
                                                 (string=? (car stub) "chroot"))
                                               (build-stubs))))
             (calls (machine-calls machine))
             (mklive (find (lambda (call) (member "./mklive.sh" call)) calls))
             (rootfs (format #f "~a-rootfs.~a.tar.xz" (prefix) (xbps-arch))))
        (assert-equal #:expect 0
          #:got (car run)
          #:name "The build finishes")
        (assert-equal #:expect
          (list "cp" "-a" (format #f "~a/~a/." dir (image-rootfs-payload-dir))
                (format #f "~a/" payload))
          #:got (find (lambda (call)
                        (and (equal? (car call) "cp")
                          (string-contains (caddr call)
                                           (image-rootfs-payload-dir))))
                      calls)
          #:name "The installed system's half is copied into the payload")
        (assert-true (if (member (list "cp" "-a"
                                       (format #f "~a/~a/." dir (image-live-payload-dir))
                                       (format #f "~a/" payload))
                                 calls)
                       #t #f)
          #:name "And the medium's own half, which no disk ever receives")
        (assert-true (if (member (list "ln" (format #f "~a/~a" dir rootfs)
                                       (format #f "~a/usr/local/lib/heks-linux/~a"
                                               payload rootfs))
                                 calls)
                       #t #f)
          #:name "And the system it installs is linked into it, not copied")
        (assert-true (if mklive #t #f)
          #:name "mklive.sh is what makes the medium")
        (assert-equal #:expect "bash curl"
          #:got (argument-value mklive "-p")
          #:name "It is handed the package list as one word")
        (assert-equal #:expect (image-kernel)
          #:got (argument-value mklive "-v")
          #:name "And the kernel, which is the one the image boots and not mklive's own")
        (assert-equal #:expect payload
          #:got (argument-value mklive "-I")
          #:name "And the payload directory")
        (assert-equal #:expect (image-kernel-arguments)
          #:got (argument-value mklive "-C")
          #:name "And the kernel arguments the medium boots with")
        (assert-equal #:expect (string-join (image-live-services) " ")
          #:got (argument-value mklive "-S")
          #:name "And the services the medium starts, and not the ones it does not")
        (assert-equal #:expect "xz"
          #:got (argument-value mklive "-s")
          #:name "The squashfs is xz unless the machine says otherwise")
        (assert-equal #:expect (format #f "~a/~a-live.~a.iso" dir (prefix) (xbps-arch))
          #:got (argument-value mklive "-o")
          #:name "And the artefact is named after this tree")
        (assert-true (contains? (cdr run) (format #f "ROOTDIR=~a" dir))
          #:name "void-mklive builds in the description, not in its own checkout")
        (assert-true (contains? (cdr run)
                                (format #f "SPLASH_IMAGE=~a/grub-splash.png" dir))
          #:name "And the picture the menu draws is this tree's")
        (let ((isolinux (call-with-input-file
                         (format #f "~a/void-mklive/isolinux/isolinux.cfg.in" dir)
                         get-string-all))
              (grub (call-with-input-file
                     (format #f "~a/void-mklive/grub/grub_void.cfg.pre" dir)
                     get-string-all)))
          (assert-true (contains? isolinux "LABEL heks-install")
            #:name "The install entry is the first the boot menu offers")
          (assert-true (contains? isolinux "MENU DEFAULT")
            #:name "And the entry the menu preselects")
          (assert-true (contains? isolinux "ONTIMEOUT heks-install")
            #:name "And the entry a timeout boots")
          (assert-true (contains? isolinux (image-install-kernel-argument))
            #:name "With the kernel argument the medium reads for install mode")
          (assert-true (contains? (substring isolinux 0
                                             (string-contains isolinux
                                                              "LABEL linux"))
                                  "LABEL heks-install")
            #:name "Before the live entries, not after them")
          (assert-true (contains? grub "menuentry \"Install Heks GNU/Linux\"")
            #:name "The GRUB menu has the same install entry")
          (assert-true (contains? grub "default=heks-install")
            #:name "And makes it the default entry")
          (assert-true (contains? grub (image-install-kernel-argument))
            #:name "With the same kernel argument"))))
    (test "The Boot Menu Patch Changes Nothing The Second Time"
      (let* ((isolinux "ONTIMEOUT linux\n\nLABEL linux\nMENU LABEL Live\n")
             (grub "default=linux\ntimeout=15\n\nif [ cpuid -l ]; then\n")
             (isolinux-once
              (build-boot-menu-isolinux isolinux
                                        #:install-argument "heks.install=1"))
             (grub-once
              (build-boot-menu-grub grub
                                    #:keymap "us"
                                    #:language "en_US.UTF-8"
                                    #:kernel-arguments "quiet"
                                    #:install-argument "heks.install=1"
                                    #:arch "x86_64")))
        (assert-equal #:expect isolinux-once
          #:got (build-boot-menu-isolinux isolinux-once
                                          #:install-argument "heks.install=1")
          #:name "An ISOLINUX template the build already patched is left alone")
        (assert-equal #:expect grub-once
          #:got (build-boot-menu-grub grub-once
                                      #:keymap "us"
                                      #:language "en_US.UTF-8"
                                      #:kernel-arguments "quiet"
                                      #:install-argument "heks.install=1"
                                      #:arch "x86_64")
          #:name "And the same for the GRUB one")))
    (test "A Medium Without The System It Installs Is Refused"
      (let* ((machine (description-machine "image-no-rootfs"))
             (path (render-script! machine (image-iso-script-filename)
                                   (image-iso-script)))
             (run (machine-run machine path '()
                               #:stubs (remove (lambda (stub)
                                                 (string=? (car stub) "chroot"))
                                               (build-stubs)))))
        (assert-equal #:expect 1
          #:got (car run)
          #:name "It fails")
        (assert-true (contains? (cdr run) "cannot install without the rootfs")
          #:name "And says the medium would install nothing")
        (assert-true (contains? (cdr run) "build-rootfs.sh")
          #:name "And names the script that builds one")))))

(define (launcher-cases)
  (suite "The launcher"
    (test "The Two Scripts Are Launchers Of The Same Program"
      (list (assert-true (string-prefix? "#!/usr/bin/env bash" (image-rootfs-script))
              #:name "The installed system's script is written as a program")
            (assert-true (contains? (image-rootfs-script) "heks-linux image build")
              #:name "And names the module the build lives in")
            (assert-true (contains? (image-iso-script) "build-iso-main")
              #:name "As does the medium's, with its own entry point")
            (assert-true (contains? (image-rootfs-script)
                                    "root/usr/local/lib/heks-linux/src")
              #:name "Both load the payload they ship with")))
    (test "The Launcher Names Itself, So Its Build Can Isolate Itself"
      ;; `build-isolate!' re-execs the launcher it was started from, under
      ;; `unshare --mount', and it finds that launcher in HEKS_IMAGE_SELF.  Nothing
      ;; set it: every build printed "no mount namespace on this host" and mounted
      ;; the host's /dev inside its work directory, where a build that was killed
      ;; left it - which is the clean-up `maak image-clean' exists for.
      (let* ((machine (description-machine "image-self"))
             (dir (machine-bin machine))
             (path (render-script! machine (image-rootfs-script-filename)
                                   (image-rootfs-script)))
             (printer (format #f "~a/print-self" dir)))
        (call-with-output-file printer
                               (lambda (port)
                                 (format port "#!/bin/sh\nprintf '%s\\n' \"~a\"\n"
                                         "${HEKS_IMAGE_SELF:-none}")))
        (chmod printer #o755)
        (let ((run (machine-run machine path '()
                                #:env (list (format #f "HEKS_GUILE=~a" printer)))))
          (assert-equal #:expect 0
            #:got (car run)
            #:name "The launcher runs the interpreter it was given")
          (assert-equal #:expect (format #f "~a\n" path)
            #:got (cdr run)
            #:name "And hands it its own path, absolute, so unshare can re-exec it"))))))

(define (spec)
  (veritas-run #:concurrent? #f (rootfs-cases) (iso-cases) (launcher-cases)))

;;; image-build-spec.scm ends here
