;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Void medium's two build scripts, as one program.
;;
;; `image.scm' rendered them: `build-rootfs.sh' - the installed system, as a
;; tarball - and `build-iso.sh', the live medium void-mklive makes from it.  Both
;; were shell, and both are the least testable thing in this tree: a broken
;; `build-rootfs.sh' costs a couple of hours and a dozen gigabytes to find out, and
;; no case can run a build.  So the steps are here, each one an argument vector,
;; and the two files a person runs are launchers that hand over to them.  A case
;; runs the launcher against stubs that record what each program was handed, which
;; is the whole of what can be checked without a build.
;;
;; The order is load-bearing and was read off the shell that worked: the base
;; tarball, the unpacking, the pseudo filesystems and the editor's cache mounted
;; inside it, the packages, the collection's own packages, the payload, `config.sh'
;; in the chroot, and the packing - with the mounts going in a `dynamic-wind', so a
;; step that throws still unmounts.  The shell also trapped INT and TERM to unmount;
;; that is gone because it is no longer needed - the build runs in a mount
;; namespace of its own (`build-isolate!'), so a killed build takes its mounts with
;; it, and the namespace is why the trap could be dropped rather than ported.
;;
;; It imports `(heks-linux command)' and no other module of this tree's: it runs on
;; a build host as root, with the description's own payload and nothing else.
;;
;; What did not move is `config.sh', the half that runs *inside* the target.  It is
;; not a sequence of steps that can be read as argv: it is one `xbps-install' run,
;; three heredocs into files, a `useradd' and a `chroot`-shaped readiness check, all
;; of it about the machine being built and not about the build - and the only
;; reader that could check it is the chroot that does not exist yet.  It stays
;; shell, `maak image-check' parses it with `bash -n', and `docs/void-image.org`
;; says so to a person.

;;; Code:

(define-module (heks-linux image build)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:export (build-rootfs-main
            build-iso-main
            build-absolute
            build-directory
            build-mount-points
            build-pseudofs-mount
            build-pseudofs-umount
            build-host-path!
            build-tmpdir-shims
            build-packages
            build-install-packages!
            build-collection-install-script
            build-checksum!
            build-tar-argv
            build-mkrootfs-argv
            build-mklive-argv
            build-boot-menu-isolinux
            build-boot-menu-grub
            build-mklive-boot-menu!))

;; The pseudo filesystems a chroot needs and the build mounts into it.  Recursive
;; and slave, the way a chroot is mounted: a plain bind of /dev leaves out
;; /dev/pts and /dev/shm, and without `--make-rslave' the target could unmount the
;; host's own mounts from inside.
(define build-mount-points
  '("proc" "sys" "dev"))

;; What a host without @command{unshare} is told: the mounts are the risk, and a
;; build that is killed there may leave them behind.  A sentence and not a
;; refusal, because the build works and the host is what it is.
(define build-no-namespace-warning
  "==> no mount namespace on this host: a build that dies leaves its mounts behind")

;; ===========================================
;; Reading the arguments
;; ===========================================

(define (build-absolute path)
  "Return @var{path} with its symlinks and its @code{.} and @code{..} resolved.

The scripts spelled this with @code{cd -- \"$(dirname -- \"$0\")\" && pwd -P}, and
the answer matters for the same reason: every mount, every path in a log and every
artefact is named from here, and a build started through a symlink or from a
relative path has to call the tree it is really in."
  (canonicalize-path path))

(define (build-directory args)
  "Return the description's directory from @var{args}, or the working one.

The launcher hands over the directory it is in, resolved: the description is that
directory whatever a person's `cd' was, and the work trees, the caches and the
artefacts are all named from it."
  (if (and (pair? args) (string? (car args)) (not (string-null? (car args))))
    (build-absolute (car args))
    (getcwd)))

(define (build-packages dir packages-file)
  "Return the package list the description carries, as names.

It is a file with one name per line because that is what the renderer can diff and
a person can read, and both void-mklive scripts take the list as one argument: the
names are joined with a space, which is the shell word the scripts used to build
with @command{tr}."
  (remove string-null?
          (string-split (call-with-input-file (format #f "~a/~a" dir packages-file)
                                              get-string-all)
                        #\newline)))

;; ===========================================
;; The machine this runs on
;; ===========================================

(define (build-say port line)
  "Write one step of the build to @var{port}, with the prefix the record uses."
  (format port "==> ~a~%" line))

(define (build-run! port argv)
  "Run @var{argv}, and leave the build with its status when it failed.

`set -e' was the shell's rule and this is the same rule: a step that fails is the
build stopping, with the line that says which one - an hour of downloads is not
something to find a way around."
  (let ((status (command-run argv)))
    (unless (zero? status)
      (format port "FAILED: ~a~%" (command-line-text argv))
      (format port "the status was ~a~%" status)
      (exit status))))

(define (build-run-in! port directory argv)
  "Run @var{argv} with @var{directory} as its working directory, or stop.

void-mklive's two scripts open with `. ./lib.sh', so they run from their own
directory and every path they are handed is absolute; nothing else in this build
cares where it stands."
  (let ((status (command-run-in directory argv)))
    (unless (zero? status)
      (format port "FAILED: ~a~%" (command-line-text argv))
      (format port "the status was ~a~%" status)
      (exit status))))

(define* (build-isolate! port args #:key (self (getenv "HEKS_IMAGE_SELF")))
  "Run this build in a mount namespace of its own, and say so when it cannot.

The build is the one program in this tree that runs as root and mounts things: the
host's /proc, /sys and /dev inside the target, and whatever void-mklive mounts for
itself.  A private mount namespace is what makes a build that is killed - out of
memory, out of disk, a terminal closed at the wrong moment - take those mounts with
it, instead of leaving a bind mount of the host's /dev for the next `rm -rf' to
walk into.

The re-exec is the launcher again, with the same arguments and
@env{HEKS_IMAGE_ISOLATED} set: the launcher is the program that knows which
interpreter to use, so the isolated copy is started exactly as the first one was.
@var{args} is @code{(command-line)}'s tail, and @var{self} is the launcher the
environment names - a program called with no launcher behind it, as a case runs it,
has nothing to re-exec and is told which of the two protections it is missing."
  (unless (string=? (or (getenv "HEKS_IMAGE_ISOLATED") "0") "1")
    (cond
      [(and self (command-on-path? "unshare")
         (zero? (car (command-capture (list "unshare" "--mount"
                                            "--propagation" "private"
                                            "true")))))
       (build-say port "isolated: this build's mounts go when it does")
       (setenv "HEKS_IMAGE_ISOLATED" "1")
       (build-run! port (append (list "unshare" "--mount" "--propagation"
                                      "private" "--" self)
                                args))
       ;; The isolated copy is the build.  Continuing here would build the image
       ;; a second time - which is what happened the day the launcher named
       ;; itself and a machine could make the namespace: one `chroot' install
       ;; more than the mirror asked for, and an hour of work twice.
       (exit 0)]
      [else
        (format port "~a~%" build-no-namespace-warning)])))

(define (build-host-path! port dir)
  "Put the tools this build runs in front of the host's own @env{PATH}.

Two directories, and both are the build's rather than the machine's.
@file{xbps-static} is a static xbps beside the description, which is how a host
that is not Void installs and queries packages at all - and a host that has xbps of
its own is not disturbed, because there is no directory to put in front.
@code{build-tmpdir-shims} is the second, and it is written later."
  (let ((static (format #f "~a/xbps-static/usr/bin" dir)))
    (when (file-exists? static)
      (setenv "PATH" (format #f "~a:~a" static (or (getenv "PATH") "")))
      (build-say port "the static xbps beside the description")))
  (setenv "TMPDIR" (format #f "~a/tmp" dir))
  (build-directory! (getenv "TMPDIR")))

(define (build-directory! path)
  "Create @var{path} and its parents, the way @command{mkdir} -p does.

Guile's @code{mkdir} makes one directory and needs the parent to be there, so a
work directory is made a component at a time.  A directory that is already there is
not an error: the build makes the same parents on every run."
  (unless (file-exists? path)
    (let ((parent (dirname path)))
      (unless (string=? parent path)
        (build-directory! parent)))
    (catch 'system-error
           (lambda () (mkdir path #o755))
           (lambda (key . args) #f))))

(define (build-tmpdir-shims dir)
  "Return the directory of wrappers that keep @env{TMPDIR} out of the target.

void-mklive configures packages by chrooting into the target, and builds the
medium's EFI loader by handing GRUB's @command{grub-mkstandalone} to
@command{xbps-uchroot}.  Both make their temporary files in @env{TMPDIR} - and the
@env{TMPDIR} this build exports is a path on the build host, which inside the
target does not exist: a package's post-install step dies with \"INSTALL script
failed to execute the post ACTION: No such file or directory\", and the EFI loader
with \"cannot make temporary directory\" - the last step of a medium that took an
hour.

So each of the three programs that chroots is wrapped in a copy that clears
@env{TMPDIR} and hands the target its own /tmp, which is what the export above is
for.  The wrapper is a constant line and the real path is an argument, so nothing
here is a shell word made of data.

@example
(build-tmpdir-shims \"/home/me/project/dist/image\")
@result{} \"/home/me/project/dist/image/tmp\"
@end example"
  (let ((shim (format #f "~a/tmp" dir)))
    (for-each (lambda (tool)
                (let ((real (command-output (list "sh" "-c"
                                                  "command -v \"$1\" || true"
                                                  "heks" tool))))
                  (when real
                    (let ((path (format #f "~a/~a" shim tool)))
                      (call-with-output-file
                       path
                       (lambda (port)
                         (format port
                                 "#!/bin/sh\nexec env -u TMPDIR ~a \"$@\"\n"
                                 (command-word real))))
                      (chmod path #o755)))))
              '("chroot" "xbps-uchroot" "xbps-uunshare"))
    (setenv "PATH" (format #f "~a:~a" shim (or (getenv "PATH") "")))
    (setenv "HEKS_IMAGE_TMPDIR_SHIM" "1")
    shim))

(define (build-mklive-directory dir mklive-dir)
  "Return void-mklive's checkout, which is beside the description by default.

void-mklive is a handful of shell scripts and not a package this project depends
on: it is cloned once beside the build, and @env{MKLIVE_DIR} is what puts it
somewhere else.  Its scripts open with `. ./lib.sh', so they are run from their own
directory - which is why every path this module hands them is absolute."
  (or mklive-dir
    (getenv "MKLIVE_DIR")
    (format #f "~a/void-mklive" dir)))

(define (build-mklive-script port mklive script)
  "Return @var{script} inside @var{mklive}, or stop and say how to fetch it.

void-mklive is cloned, not vendored, so a checkout that never ran that clone is a
build that stops in its first second rather than after the packages."
  (let ((path (format #f "~a/~a" mklive script)))
    (unless (and (file-exists? path) (access? path X_OK))
      (format port "void-mklive is not here. Clone it first:~%")
      (format port "  git clone https://github.com/void-linux/void-mklive ~a~%"
              mklive)
      (exit 1))
    path))

;; ===========================================
;; The packages
;; ===========================================

(define (build-unconfigured-packages work)
  "Return the packages the base rootfs never configured, as the target names them.

mkrootfs.sh reconfigures the base itself and does not stop when a package fails
there, so the tarball it hands back can hold a package that was never configured:
the error scrolls past among a hundred lines of downloads, and the image packed
from it boots into a system whose post-install steps never ran.  `uu' is xbps's
word for unpacked and not configured."
  (let ((listing (command-capture (list "chroot" work "xbps-query" "-l"))))
    (if (zero? (car listing))
      (filter-map (lambda (line)
                    (let ((fields (remove string-null? (string-split line #\space))))
                      (and (pair? fields) (pair? (cdr fields))
                        (string=? (car fields) "uu")
                        (cadr fields))))
                  (string-split (cdr listing) #\newline))
      '())))

(define* (build-install-packages! port work packages
                                  #:key (attempts 3) (sleep sleep))
  "Install @var{packages} in the target, asking the mirror again when it fails.

A repository publishes its packages before the index that names them, so for the
minutes in between the index a mirror serves names the version it has just
replaced while that version's files are already gone, and xbps stops on

@example
ERROR: [trans] failed to download `wireplumber-0.5.18_1' signature ... Not Found
@end example

which reads like a package that does not exist and is a mirror in the middle of a
publish.  Nothing in this description is wrong when it happens and it is not a
reason to lose an hour of downloads, so the install is asked @var{attempts} times,
five seconds apart and then ten: an attempt drops the index the chroot cached,
which makes the next sync fetch the one written after the packages were, and the
artefacts already downloaded are reused.  A mirror that is merely having a bad
minute is what the wait is for; a name xbps has never carried is still a failure,
and the two sentences are different."
  (let loop ((attempt 1))
    (let ((status (command-run (append (list "chroot" work "xbps-install" "-Suy"
                                             "--yes")
                                       packages))))
      (cond
        [(zero? status) #t]
        [(>= attempt attempts)
         (format port "FAILED: the packages did not install, ~a times.~%" attempts)
         (format port "  If the error names a version the repository no longer carries, the~%")
         (format port "  mirror is still mid-publish: wait a few minutes and build again.~%")
         (exit 1)]
        [else
          (format port "==> the index is dropped: asking the mirror again in ~as~%"
                  (* attempt 5))
          (build-drop-repodata! work)
          (sleep (* attempt 5))
          (loop (+ attempt 1))]))))

(define (build-drop-repodata! work)
  "Remove the index the target cached, so the next sync fetches a fresh one."
  (let ((directory (format #f "~a/var/db/xbps" work)))
    (when (file-exists? directory)
      (for-each (lambda (name)
                  (when (string-contains name "-repodata")
                    (catch 'system-error
                           (lambda () (delete-file (format #f "~a/~a" directory name)))
                           (lambda (key . args) #f))))
                (scandir directory)))))

(define build-collection-install-script
  "xbps-rindex -a /tmp/heks-xbps/*.xbps >/dev/null || exit 1
names=$(for package in /tmp/heks-xbps/*.xbps; do
    # lambdock-2.3.8_1.x86_64.xbps is the package lambdock.
    name=\"${package##*/}\"
    printf \"%s\\n\" \"${name%-[0-9]*}\"
done | sort -u)
for name in $names; do
    echo \"installing $name\"
    xbps-install -R /tmp/heks-xbps -y \"$name\" || exit 1
done")

;; ===========================================
;; The artefacts
;; ===========================================

(define (build-checksum! port dir name)
  "Write @var{name}'s SHA-256 beside it in @var{dir}, and print what it says.

A medium or a rootfs handed to somebody else is only worth what can be checked,
and the check is the one `sha256sum -c' does: the digest names the artefact's own
file name, so it is written from the artefact's directory and verifies wherever the
two end up together.  Both artefacts get one, because the tarball is what the
medium installs and the ISO is what carries the tarball."
  (let ((path (format #f "~a/~a" dir name)))
    ;; Said before the hash and not after it: the ISO is seven gigabytes, and
    ;; `sha256sum' is a minute of silence at the end of an hour's build.
    (build-say port (format #f "the SHA-256 of ~a" name))
    (let ((sum (command-output (list "sha256sum" path))))
      (unless sum
        (format port "FAILED: the checksum of ~a could not be written~%" path)
        (exit 1))
      (call-with-output-file (format #f "~a.sha256" path)
                             (lambda (port)
                               (format port "~a  ~a~%"
                                       (car (string-split sum #\space))
                                       name)))
      (format port "~a  ~a~%" (car (string-split sum #\space)) name))))

(define* (build-tar-argv dir name #:key (from ".") (compressor "xz -T0 -6"))
  "Return the argv that tars @var{from} under @var{dir} into @var{name}.

Both artefacts are packed by this one, because both need the same three answers:
one filesystem, so nothing mounted inside the tree can be packed into the tarball -
a rootfs that carries the build machine's /proc is a rootfs that boots into a copy
of somebody else's running system; the xattrs, because the desktop's files carry
capabilities; and the compressor as one argument of @command{tar}'s, so the type is
the tar's and not a shell word's.

@example
(build-tar-argv \"/home/me/project/dist/image\" \"work-base.tar\")
@end example"
  (list "tar" "-C" (format #f "~a/~a" dir from)
        "--one-file-system" "--xattrs" "-I" compressor
        "-cpf" (format #f "~a/~a" dir name) "."))

(define* (build-mkrootfs-argv mklive #:key arch repository out)
  "Return the argv that builds the base rootfs with void-mklive.

@option{-b base-system} and @option{-z none}: a base and nothing else, because the
desktop's packages are installed by name into the unpacked tree where a failure
names the package.  @option{-z none} is not a preference - the tarball is unpacked
seconds after it is written, so the xz pass mkrootfs.sh runs by default is work
deleted before the build reads it, and `-9' on a couple of gigabytes is minutes of
every core.

The script is run as @code{./mkrootfs.sh} inside @var{mklive} and at the lowest
priority: this build runs for an hour beside a desktop somebody is using.

@example
(build-mkrootfs-argv \"/tmp/void-mklive\" #:arch \"x86_64\"
                     #:repository \"file:///mnt/current\"
                     #:out \"/tmp/description/work-base.tar\")
@end example"
  (list "nice" "-n" "19" "./mkrootfs.sh"
        "-b" "base-system" "-z" "none"
        "-r" repository "-o" out arch))

(define* (build-mklive-argv #:key arch cache repository packages payload kernel-arguments
                            (kernel "linux") services squashfs initramfs keymap language
                            title out)
  "Return the argv that builds the live medium with void-mklive.

mklive.sh takes the package list as one argument, the payload as a directory to
copy into the rootfs, and the services to enable at boot; it runs no configuration
phase, so the medium boots to a session that `heks-render' has not drawn yet - the
medium is how the desktop is looked at, and the installer on it is what puts it on
a disk.

@option{-v} is the kernel the medium boots, and left out it is mklive.sh's own
answer: the `linux' metapackage, which Void points at the newest long-term series
and not at the newest kernel.  The package list names the kernel the image is
built with, and this is the flag that makes the medium's boot menu load it - a
name passed, and a kernel mklive.sh did not choose, since a medium that boots a
series its package list did not install is a menu entry for the other one.

Two flags are about the artefact's size rather than its contents.
@option{-s} and @option{-i} are the squashfs the live system is unpacked from and
the initramfs that opens it, and both are xz unless @env{HEKS_IMAGE_SQUASHFS_COMPRESSION}
or @env{HEKS_IMAGE_INITRAMFS_COMPRESSION} says otherwise - xz is the smallest and
the slowest, and a build machine that would rather have a bigger ISO sooner says
so.  @option{-c} is the cache the rootfs build already filled: left to itself
mklive caches inside its own checkout and downloads the same packages a second
time - on the build this was written from, 352 packages and 878 MB, of which 274
were already on disk.

@example
(build-mklive-argv #:arch \"x86_64\" #:out \"/tmp/description/heks-live.iso\")
@end example"
  (list "nice" "-n" "19" "./mklive.sh"
        "-a" arch
        "-c" cache
        "-r" repository
        "-b" "base-system"
        "-p" packages
        "-v" kernel
        "-I" payload
        "-C" kernel-arguments
        "-S" services
        "-s" squashfs
        "-i" initramfs
        "-k" keymap
        "-l" language
        "-T" title
        "-o" out))

;; ===========================================
;; The mount that keeps an hour of work
;; ===========================================

(define (build-pseudofs-mount work emacs-cache emacs-tree)
  "Mount what the configuration phase cannot run without, and the editor's cache.

The three pseudo filesystems are not a convenience: a package's post-install hook
is a program, and the kernel's own runs dracut, which reads /proc to see what the
machine has and needs /dev/fd for the process substitutions in its module scripts.
Without them the hook still writes an initramfs - a warning, and an image built for
a machine with no devices - and the medium carries it.

The editor's build tree is mounted with them and is the one mount that outlives the
build: GNU Emacs from master is the hour of this build, and a second build of a
medium whose master has not moved fetches the same commit, so the tree is mounted
into the target at the path the recipe uses for an image and @command{git reset
--hard} leaves every object in place.

@example
(build-pseudofs-mount \"/tmp/description/work-rootfs\"
                      \"/tmp/description/emacs-build\"
                      \"/tmp/description/work-rootfs/var/tmp/heks-emacs-build\")
@end example"
  (for-each (lambda (tree)
              (let ((target (format #f "~a/~a" work tree)))
                (build-directory! target)
                (command-run (list "mount" "--rbind" (format #f "/~a" tree) target))
                (command-run (list "mount" "--make-rslave" target))))
            build-mount-points)
  (build-directory! emacs-cache)
  (build-directory! emacs-tree)
  (command-run (list "mount" "--bind" emacs-cache emacs-tree)))

(define (build-pseudofs-umount work emacs-tree)
  "Unmount everything the build mounted, and detach what @option{-R} gave up on.

`umount -R' stops at the first child it cannot unmount - one mount in /dev that
this namespace does not know is enough - and leaves the whole tree mounted, and the
packing step's `rm -rf --one-file-system' then refuses to walk into it: the build
ends after four gigabytes of tarball are written, saying `rm: skipping ...' and
nothing else.  A detached mount is not a mountpoint, so the directory underneath it
is what gets deleted."
  (define (unmount-tree path)
    (command-run (list "umount" "-R" "-f" path))
    (when (zero? (car (command-capture (list "mountpoint" "-q" path))))
      (command-run (list "umount" "-l" path))))
  (unmount-tree emacs-tree)
  (for-each (lambda (tree)
              (unmount-tree (format #f "~a/~a" work tree)))
            build-mount-points))

(define (build-mount-left! port path)
  "Stop the build when @var{path} is still a mount from a build that did not finish.

A mount from a build that died here is not deleted: `rm -rf' would descend into it
and delete the host's own filesystem instead of the work directory.  It stops the
build with the one command that cleans it up."
  (when (zero? (car (command-capture (list "mountpoint" "-q" path))))
    (format port "FAILED: ~a is still a mount from a build that did not finish~%"
            path)
    (format port "  clean it up first: maak image-clean~%")
    (exit 1)))

;; ===========================================
;; The installed system
;; ===========================================

(define* (build-rootfs-main args
                            #:key
                            (prefix #f)
                            (arch #f)
                            (repository #f)
                            (mklive-dir #f)
                            (packages-file "packages.txt")
                            (payload-dir "root")
                            (collection-dir "dist/xbps")
                            (config-script "config.sh")
                            (dracut-conf "99-heks.conf")
                            (port (current-output-port)))
  "Build the installed system as a tarball, and leave it named after this tree.

@var{args} is @code{(command-line)}'s tail: the description's directory, which the
launcher hands over as its own.  @var{prefix} is the artefact's name without the
architecture - `heks-linux-<version>' - rendered by the module that owns the
version, so the file's name says which release it is.

This is the half void-mklive does not do: @file{mkrootfs.sh} builds a base from
packages and stops, so the build unpacks it, installs the desktop with xbps, runs
`config.sh' in the chroot and packs the result.  The payload is copied in whole,
the way mklive.sh is handed it, so what `config.sh' reads has been delivered here
first and the two cannot drift apart.

No build can run in a case, so what this is checked on is its steps: the spec runs
the launcher against stubs and reads the argument vectors back.

@example
(build-rootfs-main '(\"/home/me/project/dist/image\")
                   #:prefix \"heks-linux-11.3.0\" #:arch \"x86_64\"
                   #:repository \"https://repo-default.voidlinux.org/current\")
@end example"
  (build-isolate! port args)
  (let* ((dir (build-directory args))
         (work (format #f "~a/work-rootfs" dir))
         (base (format #f "~a/work-base.tar" dir))
         (out-name (format #f "~a-rootfs.~a.tar.xz" prefix arch))
         (emacs-cache (format #f "~a/emacs-build" dir))
         (emacs-tree (format #f "~a/var/tmp/heks-emacs-build" work))
         (mklive (build-mklive-directory dir mklive-dir))
         (packages (build-packages dir packages-file)))
    (build-host-path! port dir)
    (build-tmpdir-shims dir)
    (build-mklive-script port mklive "mkrootfs.sh")
    (build-say port (format #f "the base: mkrootfs.sh (~a)" arch))
    ;; void-mklive caches the packages it downloads under the current directory,
    ;; and the current directory is its own checkout: keep the cache beside the
    ;; build, where a re-clone does not throw a gigabyte away.
    (build-directory! (format #f "~a/xbps-cache/~a" dir arch))
    (build-run-in! port mklive
                   (append (list "env"
                                 (format #f "XBPS_CACHEDIR=--cachedir=~a/xbps-cache/~a"
                                         dir arch))
                           (build-mkrootfs-argv mklive #:arch arch
                                                #:repository repository
                                                #:out base)))
    (build-say port "unpacking it")
    (for-each (lambda (tree)
                (build-mount-left! port (format #f "~a/~a" work tree)))
              build-mount-points)
    (build-mount-left! port emacs-tree)
    (build-run! port (list "rm" "-rf" "--one-file-system" work))
    (build-directory! work)
    (build-run! port (list "tar" "-xpf" base "-C" work))
    (build-run! port (list "cp" "/etc/resolv.conf"
                           (format #f "~a/etc/resolv.conf" work)))
    (build-say port (format #f "the editor's build tree: ~a (kept between builds)"
                            emacs-cache))
    (build-pseudofs-mount work emacs-cache emacs-tree)
    (dynamic-wind
      ;; The initramfs's own settings, in the target before the kernel's hook
      ;; reads them: the payload copy lands after the packages are installed,
      ;; which is one kernel too late.
      (lambda () #t)
      (lambda ()
        (build-run! port (list "install" "-D" "-m" "644"
                               (format #f "~a/~a/etc/dracut.conf.d/~a"
                                       dir payload-dir dracut-conf)
                               (format #f "~a/etc/dracut.conf.d/~a"
                                       work dracut-conf)))
        (let ((unconfigured (build-unconfigured-packages work)))
          (unless (null? unconfigured)
            (format port "FAILED: the base rootfs never configured: ~a~%"
                    (string-join unconfigured " "))
            (exit 1)))
        (build-say port "the packages xbps does not put in a base")
        (build-install-packages! port work packages)
        (build-say port "the packages this collection builds")
        (build-collection-packages! port dir work collection-dir)
        (build-say port "the payload")
        (build-run! port (list "cp" "-a" (format #f "~a/~a/." dir payload-dir)
                               (format #f "~a/" work)))
        ;; `cp -a' carries the ownership of the account that rendered the
        ;; overlay, and sudo skips an include directory that is not root's -
        ;; silently.  A payload that ships the wheel rule in a directory the
        ;; install's account owns is a rule sudo never opens.
        (build-run! port (list "chown" "-R" "root:root"
                               (format #f "~a/etc/sudoers.d" work)))
        (build-run! port (list "install" "-D" "-m" "644"
                               (format #f "~a/~a" dir config-script)
                               (format #f "~a/usr/local/lib/heks-linux/~a"
                                       work config-script)))
        (build-say port "config.sh, inside the target")
        (build-run! port (list "chroot" work "/bin/bash"
                               (format #f "/usr/local/lib/heks-linux/~a"
                                       config-script))))
      (lambda ()
        (build-pseudofs-umount work emacs-tree)))
    (build-say port (format #f "packing ~a" out-name))
    (build-run! port (build-tar-argv dir out-name #:from "work-rootfs"))
    (build-run! port (list "rm" "-rf" "--one-file-system" work base
                           (format #f "~a/tmp" dir)))
    (build-checksum! port dir out-name)
    (format port "Heks GNU/Linux: ~a/~a~%" dir out-name)))

(define (build-collection-packages! port dir work collection-dir)
  "Install the packages `maak xbps-build' left, if it left any.

The collection's programs and maak are Void packages, and that task leaves the
@file{.xbps} files in @file{dist/xbps} beside the build rather than in a repository
anywhere: they are installed here, into the target, so the medium carries the
desktop's programs and the system it installs keeps them with the distribution's
own package manager.

A build that did not run that task has nothing to install, and this says so rather
than packing a machine whose bar, dock and runner are absent: `maak: command not
found' is what a person met on a system installed from a medium built that way.

xbps-install takes a package *name* and looks it up in a repository: handed the
path of a .xbps file it answers `not found in repository pool'.  So the files are
indexed into a repository of their own - which is what @command{xbps-rindex} is
for - and installed from it by name, one at a time: a failure names the package
rather than the loop, and each one still gets its dependencies from the
repositories the target is configured with."
  (let ((target (format #f "~a/tmp/heks-xbps" work)))
    (let* ((checkout (build-absolute (format #f "~a/../.." dir)))
           (from (format #f "~a/~a" checkout collection-dir))
           (packages (if (file-exists? from)
                       (filter (lambda (name) (string-suffix? ".xbps" name))
                               (scandir from))
                       '())))
      (if (null? packages)
        (begin
          (format port "==> no collection packages: ~a is empty, so this~%" from)
          (format port "    image carries no maak, no command line tool and no~%")
          (format port "    desktop program (auga-lens, balkr, gagn, gna, hittir,~%")
          (format port "    kveld, loka, skyla, vindauga, lambdock)~%")
          (format port "    build them first with: maak xbps-build~%"))
        (begin
          (build-directory! target)
          (for-each (lambda (name)
                      (build-run! port (list "cp" (format #f "~a/~a" from name) target)))
                    packages)
          (build-run! port (list "chroot" work "sh" "-c"
                                 build-collection-install-script))
          (build-run! port (list "rm" "-rf" target)))))))

;; ===========================================
;; The live medium
;; ===========================================

;; ===========================================
;; The boot menu's install entry
;; ===========================================

(define build-menu-block-start
  "# heks-linux: the install entry, first and default")

(define build-menu-block-end
  "# heks-linux: end of the install entry")

(define (build-drop-menu-block lines)
  "Return @var{lines} without the marked block the build writes into a menu.

The build patches void-mklive's templates in its checkout, so a second build
reads what the first one wrote.  Dropping the block before writing it again is
what makes the two transforms idempotent."
  (let loop ((rest lines) (out '()) (inside? #f))
    (cond
      [(null? rest) (reverse out)]
      [(string=? (string-trim-both (car rest)) build-menu-block-start)
       (loop (cdr rest) out #t)]
      [(and inside?
         (string=? (string-trim-both (car rest)) build-menu-block-end))
       (loop (cdr rest) out #f)]
      [inside? (loop (cdr rest) out #t)]
      [else (loop (cdr rest) (cons (car rest) out) #f)])))

(define (build-insert-menu-block lines block predicate before? what)
  "Return @var{lines} with @var{block} inserted around the first @var{predicate} line.

@var{lines} is a list of lines and @var{block} a list too; @var{before?} says
which side of the matching line the block goes on.  @var{what} names the line in
the error a template that moved raises, so the build stops on the sentence
instead of writing a menu with no installer on it."
  (let loop ((rest lines) (out '()) (done? #f))
    (cond
      [(null? rest)
       (if done?
         (reverse out)
         (error "build-boot-menu: no anchor in the template:" what))]
      [(and (not done?) (predicate (car rest)))
       (if before?
         ;; The matching line is still to be written: the block goes in front
         ;; of it, and the next turn writes the line itself.
         (loop rest (append (reverse block) out) #t)
         (loop (cdr rest)
               (append (reverse block) (cons (car rest) out))
               #t))]
      [else (loop (cdr rest) (cons (car rest) out) done?)])))

(define* (build-boot-menu-isolinux text
                                   #:key (install-argument "heks.install=1"))
  "Return void-mklive's ISOLINUX template with the install entry first.

The entry is added before the live entries and is both what the menu preselects
and what a timeout boots; every live entry the template carries stays where it
was.  @var{install-argument} is the kernel argument the medium reads as an
install boot."
  (let* ((lines (map (lambda (line)
                       (if (string-prefix? "ONTIMEOUT " line)
                         "ONTIMEOUT heks-install"
                         line))
                     (build-drop-menu-block (string-split text #\newline))))
         (entry (list build-menu-block-start
                      "LABEL heks-install"
                      "MENU LABEL ^Install Heks GNU/Linux @@KERNVER@@ @@ARCH@@"
                      "MENU DEFAULT"
                      "KERNEL /boot/vmlinuz"
                      (string-append
                       "APPEND initrd=/boot/initrd root=live:CDLABEL=VOID_LIVE "
                       "init=/sbin/init ro rd.luks=0 rd.md=0 rd.dm=0 loglevel=4 "
                       "vconsole.unicode=1 vconsole.keymap=@@KEYMAP@@ "
                       "locale.LANG=@@LOCALE@@ @@BOOT_CMDLINE@@ "
                       install-argument)
                      ""
                      build-menu-block-end)))
    (string-join
     (build-insert-menu-block lines entry
                              (lambda (line) (string-prefix? "LABEL " line))
                              #t
                              "a LABEL entry")
     "\n")))

(define* (build-boot-menu-grub text
                               #:key (keymap "us")
                               (language "en_US.UTF-8")
                               (kernel-arguments "")
                               (install-argument "heks.install=1")
                               (arch "x86_64"))
  "Return void-mklive's GRUB template with the install entry first and default.

The entry goes beside the live entries void-mklive appends inside the template's
CPU check, and the default moves from the first live entry to this one."
  (let* ((lines (map (lambda (line)
                       (if (string-prefix? "default=" line)
                         "default=heks-install"
                         line))
                     (build-drop-menu-block (string-split text #\newline))))
         (kernel (if (string-prefix? "aarch64" arch) "vmlinux" "vmlinuz"))
         (arguments (string-join
                     (remove string-null?
                             (list kernel-arguments "rd.overlayfs=1"
                                   install-argument))
                     " "))
         (entry (list
                 build-menu-block-start
                 "menuentry \"Install Heks GNU/Linux\" --id heks-install --hotkey=i {"
                 "    set gfxpayload=\"keep\""
                 (format #f "    linux (${voidlive})/boot/~a \\" kernel)
                 "        root=live:CDLABEL=VOID_LIVE ro init=/sbin/init \\"
                 "        rd.luks=0 rd.md=0 rd.dm=0 loglevel=4 gpt add_efi_memmap \\"
                 (format #f "        vconsole.unicode=1 vconsole.keymap=~a locale.LANG=~a \\"
                         keymap language)
                 (format #f "        ~a" arguments)
                 "    initrd (${voidlive})/boot/initrd"
                 "}"
                 ""
                 build-menu-block-end)))
    (string-join
     (build-insert-menu-block lines entry
                              (lambda (line)
                                (string=? (string-trim-both line)
                                          "if [ cpuid -l ]; then"))
                              #f
                              "the CPU check")
     "\n")))

(define (build-write-text path text)
  "Write @var{text} to @var{path} as UTF-8, in place."
  (call-with-output-file path
                         (lambda (port)
                           (set-port-encoding! port "UTF-8")
                           (display text port))))

(define* (build-mklive-boot-menu! port mklive
                                  #:key (keymap "us")
                                  (language "en_US.UTF-8")
                                  (kernel-arguments "")
                                  (install-argument "heks.install=1")
                                  (arch "x86_64"))
  "Patch the two boot menu templates in @var{mklive} for the install entry.

void-mklive generates the medium's GRUB and ISOLINUX menus from the templates in
its own checkout.  They are read, patched and written back, and the two
transforms drop the block a previous build wrote, so a checkout the build
already patched is patched to the same bytes."
  (let ((isolinux (format #f "~a/isolinux/isolinux.cfg.in" mklive))
        (grub (format #f "~a/grub/grub_void.cfg.pre" mklive)))
    (build-write-text
     isolinux
     (build-boot-menu-isolinux (call-with-input-file isolinux get-string-all)
                               #:install-argument install-argument))
    (build-write-text
     grub
     (build-boot-menu-grub (call-with-input-file grub get-string-all)
                           #:keymap keymap
                           #:language language
                           #:kernel-arguments kernel-arguments
                           #:install-argument install-argument
                           #:arch arch))
    (build-say port "the boot menu: the install entry first and default")))

(define* (build-iso-main args
                         #:key
                         (prefix #f)
                         (arch #f)
                         (repository #f)
                         (mklive-dir #f)
                         (packages-file "packages.txt")
                         (payload-dir "root")
                         (live-dir "live")
                         (kernel "linux")
                         (kernel-arguments "quiet")
                         (services "")
                         (keymap "us")
                         (language "en_US")
                         (title #f)
                         (install-argument #f)
                         (splash "grub-splash.png")
                         (port (current-output-port)))
  "Build the live medium, from the rootfs this tree's other script built.

@var{args} is @code{(command-line)}'s tail: the description's directory.
@var{prefix} is the artefacts' name without the architecture, as
@code{build-rootfs-main} takes it.

The medium is only worth booting if it can install: `heks-install' unpacks the
rootfs tarball this build unpacks beside it, so a medium built without one is a
look and not an installer - which is the first thing this checks.

Two payload halves and one link.  `root/' is what an installed system carries and
`live/' is the medium's own - the service that makes tty1 the installer, and the
quickstart - and both are copied into one payload because that is the shape
mklive.sh is handed.  The rootfs tarball is a *link* in the payload and not a copy:
a copy is a couple of gigabytes written twice, once into the payload and again by
mklive into the medium's own tree."
  (build-isolate! port args)
  (let* ((dir (build-directory args))
         (out-name (format #f "~a-live.~a.iso" prefix arch))
         (rootfs (format #f "~a/~a-rootfs.~a.tar.xz" dir prefix arch))
         (payload (format #f "~a/payload-iso" dir))
         (mklive (build-mklive-directory dir mklive-dir))
         (packages (string-join (build-packages dir packages-file) " ")))
    (build-host-path! port dir)
    (build-tmpdir-shims dir)
    (build-mklive-script port mklive "mklive.sh")
    (unless install-argument
      (error "build-iso-main: #:install-argument is required"))
    (unless (file-exists? rootfs)
      (format port "the medium cannot install without the rootfs~%")
      (format port "  build it first: ~a/build-rootfs.sh~%" dir)
      (exit 1))
    (build-run! port (list "rm" "-rf" "--one-file-system" payload))
    (build-run! port (list "cp" "-a" (format #f "~a/~a/." dir payload-dir)
                           (format #f "~a/" payload)))
    (build-run! port (list "cp" "-a" (format #f "~a/~a/." dir live-dir)
                           (format #f "~a/" payload)))
    (build-directory! (format #f "~a/usr/local/lib/heks-linux" payload))
    (build-run! port (list "ln" rootfs
                           (format #f "~a/usr/local/lib/heks-linux/~a"
                                   payload (basename rootfs))))
    (build-directory! (format #f "~a/xbps-cache/~a" dir arch))
    (build-say port
               (format #f "the live medium: mklive.sh (squashfs ~a, initramfs ~a)"
                       (build-compression "SQUASHFS")
                       (build-compression "INITRAMFS")))
    ;; The templates void-mklive copies its GRUB and ISOLINUX menus from are
    ;; patched before it runs: the install entry is the first of both menus and
    ;; what a timeout boots, and the live entries stay under it for a machine
    ;; that wants to look at the desktop first.
    (build-mklive-boot-menu! port mklive
                             #:keymap keymap
                             #:language (format #f "~a.UTF-8" language)
                             #:kernel-arguments kernel-arguments
                             #:install-argument install-argument
                             #:arch arch)
    ;; The two variables are mklive.sh's own: `ROOTDIR' is where it builds unless
    ;; it is told, and the default is its own checkout - gigabytes a re-clone
    ;; throws away; `SPLASH_IMAGE' is the picture its GRUB and ISOLINUX menus
    ;; draw, which is the one the installed system's theme draws too.
    (build-run-in! port mklive
                   (append (list "env"
                                 (format #f "ROOTDIR=~a" dir)
                                 (format #f "SPLASH_IMAGE=~a" (format #f "~a/~a" dir splash)))
                           (build-mklive-argv #:arch arch
                                              #:cache (format #f "~a/xbps-cache/~a" dir arch)
                                              #:repository repository
                                              #:packages packages
                                              #:kernel kernel
                                              #:payload payload
                                              #:kernel-arguments kernel-arguments
                                              #:services services
                                              #:squashfs (build-compression "SQUASHFS")
                                              #:initramfs (build-compression "INITRAMFS")
                                              #:keymap keymap
                                              #:language (format #f "~a.UTF-8" language)
                                              #:title (format #f "Heks GNU/Linux ~a" title)
                                              #:out (format #f "~a/~a" dir out-name))))
    (build-run! port (list "rm" "-rf" "--one-file-system" payload
                           (format #f "~a/tmp" dir)))
    (build-checksum! port dir out-name)
    (format port "Heks GNU/Linux: ~a/~a~%" dir out-name)))

(define (build-compression kind)
  "Return the compression @var{kind}'s artefact gets, as the setting says.

@var{kind} is @code{\"SQUASHFS\"} or @code{\"INITRAMFS\"}.  xz is the default because
it is the smallest, and it is the slowest: a build machine that would rather have a
bigger ISO sooner sets @env{HEKS_IMAGE_SQUASHFS_COMPRESSION} or
@env{HEKS_IMAGE_INITRAMFS_COMPRESSION}, and the number that choice buys is in
@file{docs/void-image.org}."
  (or (getenv (format #f "HEKS_IMAGE_~a_COMPRESSION" kind)) "xz"))

;;; build.scm ends here
