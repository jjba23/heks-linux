;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The Debian medium's build, as a program.
;;
;; `image/debian.scm' rendered two shell scripts: `build-iso.sh', which dropped a
;; live-build stamp, ran `lb build' through `tee', found the ISO it left and
;; renamed it; and `build-iso-container.sh', which found podman or docker and ran
;; the first one inside Debian.  A person runs one of the two, an hour of build
;; later, from a shell that type-checks nothing, and the only reader of the text
;; was a spec that could say it still held a word.
;;
;; This module is the same work with each step an argument vector, and the two
;; scripts are launchers that hand over to it.  What a case can see now is the
;; order the steps run in and the words each program is given: the flag a wrong
;; container run costs an hour to notice is a case that fails in a second.
;;
;; It imports `(heks-linux command)' and no other module of this tree's, for the
;; reason `(heks-linux layer-shell-build)' does: the container the second script
;; runs in is Debian with guile, live-build and the description's own `src`, and
;; nothing else.
;;
;; What did not move is `auto/config'.  It is live-build's configuration file -
;; `lb config noauto' and a dozen options - and live-build is what runs it, from a
;; directory of its own naming, before it assembles anything.  A launcher there
;; would be a program asking for an interpreter to reach the program live-build
;; started, for no reader's benefit: the file stays shell, the spec checks what it
;; says, and `docs/debian-image.org' says so to a person.

;;; Code:

(define-module (heks-linux image debian-build)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  #:export (debian-build-main
            debian-container-build-main
            debian-build-script-filename
            debian-container-engines
            debian-hybrid-isos
            debian-container-engine
            debian-container-setup-script
            debian-guile-package
            debian-description-parts
            debian-description-paths
            debian-description-manifest
            debian-build-cached-stages
            debian-build-drop-changed-stages!))

;; The build script's name inside the description, which is also the file the
;; container runs: one build with two ways to reach it.
(define debian-build-script-filename
  "build-iso.sh")

;; The engines a machine that is not Debian can run live-build in, in the order
;; they are asked for.  podman is this desktop's own and docker is the shim that
;; answers on a machine that has it instead.
(define debian-container-engines
  '("podman" "docker"))

;; The one package the container needs that a Debian host has already: the build
;; behind the launcher is this tree's Scheme, so the container installs an
;; interpreter beside live-build.  It is a package name and not a version - the
;; suite the medium is built for is Debian 13's, and that is what carries it.
(define debian-guile-package
  "guile-3.0")

;; ===========================================
;; Saying what is happening
;; ===========================================

(define (debian-say port line)
  "Write one step of the build to @var{port}, with the prefix the record uses."
  (format port "==> ~a~%" line))

(define (debian-stop port line)
  "Write @var{line} to @var{port} and leave the program failing.

A build is a program a task waits for, so the status is how it says a step did not
work; the sentence is for the person reading the terminal it was started from."
  (format port "~a~%" line)
  (exit 1))

(define (debian-directory args)
  "Return the description's directory from @var{args}, or the working one.

The launcher hands its own directory over, because the description is the
directory the script is in whatever a person's `cd' was, and a bare program with no
argument builds where it stands - which is what `lb build' means."
  (if (and (pair? args) (string? (car args)) (not (string-null? (car args))))
    (car args)
    "."))

;; ===========================================
;; The build
;; ===========================================

(define (debian-hybrid-isos dir)
  "Return live-build's ISOs in @var{dir}, as file names, sorted.

live-build writes @file{live-image-<arch>.hybrid.iso} and the description renames
it, because that name says nothing about which release it is.  The first name is
the build's, which is the file the shell's `head -1' chose."
  (sort (filter (lambda (name)
                  (and (string-prefix? "live-image-" name)
                    (string-suffix? ".hybrid.iso" name)))
                (if (file-exists? dir)
                  (scandir dir)
                  '()))
        string<?))

(define (debian-build-tool! port)
  "Refuse to start without live-build, naming what installs it.

`lb' is Debian's own build tool: a machine that is not Debian carries none of it,
and the description has a launcher of its own for that machine - so the answer here
is the command that installs it, not a stack trace three steps later."
  (unless (command-on-path? "lb")
    (debian-stop port
                 "live-build is not installed: sudo apt-get install live-build")))

(define (debian-build-options path)
  "Return the mount options of the filesystem at @var{path}, or @code{#f}."
  (command-output (list "findmnt" "-no" "OPTIONS" "-T" path)))

(define (debian-build-option? options name)
  "Return whether @var{name} is one of the comma-separated mount @var{options}."
  (and options
    (not (eq? #f (member name (string-split options #\,))))))

(define (debian-build-nodev? dir)
  "Return @code{#t} when @var{dir} is on a mount with @code{nodev}.

live-build debootstraps a chroot inside the description and does not bind the
host's @file{/dev} into it: the chroot's @file{/dev/null} is a device node under
the build directory, and on a @code{nodev} mount every open of it is EACCES - dpkg
stops at @code{cannot create /dev/null: Permission denied} before one package is
configured.  The @file{/home} of this tree's own machines is mounted that way,
which is where the checkout first met it."
  (debian-build-option? (debian-build-options dir) "nodev"))

(define (debian-build-mounts-under dir)
  "Return the mountpoints strictly under @var{dir}, deepest first.

@command{findmnt} lists every mount this namespace has; what a build that died
left is the ones below the description's own directory.  The directory itself is
left out on purpose: in the container it is the description mounted in, and a
build that unmounted that would have deleted its own files out from under it."
  (let* ((base (string-append dir "/"))
         (targets (command-lines (list "findmnt" "--list" "--noheadings"
                                       "--output" "TARGET"))))
    (sort (filter (lambda (target) (string-prefix? base target)) targets)
          (lambda (first second)
            (> (string-length first) (string-length second))))))

(define (debian-build-self-bind-left? dir)
  "Return whether @var{dir} carries the dev bind a build that died left behind.

The bind this build makes is the description bound on itself and remounted with
@code{dev}, because the filesystem above it is @code{nodev} - this tree's
@file{/home}.  A mount at @var{dir} that has dev while the mount above it does
not is that bind, from a build that was killed before it could unmount it: left
there, the next build would read the bind's own options, see dev and bind
nothing."
  (and (zero? (car (command-capture (list "mountpoint" "-q" dir))))
    (not (debian-build-nodev? dir))
    (debian-build-nodev? (dirname dir))))

(define (debian-build-detach! port targets)
  "Unmount @var{targets}, deepest first, and detach what a process still holds.

@code{umount -R} stops at the first child it cannot unmount - a stage that was
killed leaves a process holding the chroot's @file{proc} or @file{dev/pts} - so
the tree above it stays mounted.  A detached mount is no longer a mountpoint and
the directory underneath is what a later removal walks; that is the answer
@code{maak image-clean} gives the Void build's work directory."
  (unless (null? targets)
    (debian-say port
                (format #f "unmounting what a build that did not finish left: ~a"
                        (string-join targets " ")))
    (for-each (lambda (target)
                (command-run (list "umount" "-R" "-f" target))
                (when (zero? (car (command-capture
                                   (list "mountpoint" "-q" target))))
                  (command-run (list "umount" "-l" target))))
              targets)))

(define (debian-build-detach-leftovers! port dir)
  "Detach what a build that did not finish left mounted at or under @var{dir}.

@code{lb clean --all} and @code{lb chroot_cache restore} both @code{rm -rf
chroot}, and a build that was killed leaves live-build's @file{proc},
@file{sys}, @file{dev/pts} and @file{tmp} mounted inside it: the removal walks
through the mounts, and the next @code{lb chroot_devpts} mounts devpts over a
devpts that is still there."
  (debian-build-detach! port
                        (append (debian-build-mounts-under dir)
                                (if (debian-build-self-bind-left? dir)
                                  (list dir)
                                  '()))))

(define (debian-build-unbind-dev! port dir)
  "Unmount the dev bind this build made, detaching what a failed build left under it.

@code{lb build} that stops before its clean-exit handler leaves the chroot's
mounts behind, and a plain @code{umount} of the description then answers
@samp{target is busy}: a bind cannot come off while a mount is stacked on the
directory it binds.  What is under it comes off first, then the bind, and one a
process still holds is detached; what is still there after that is named.

@code{mountpoint} is not what answers whether the bind came off: in the container
@var{dir} is the description mounted in, so it is a mountpoint before this build
binds anything.  A bind of this module's own is dev where the mount above it is
nodev, and that is the question asked."
  (debian-build-detach! port (debian-build-mounts-under dir))
  (unless (zero? (command-run (list "umount" dir)))
    (command-run (list "umount" "-l" dir)))
  (let ((left (debian-build-mounts-under dir)))
    (unless (null? left)
      (debian-say port
                  (format #f "still mounted under the description: ~a"
                          (string-join left " ")))))
  (when (debian-build-self-bind-left? dir)
    (debian-say port
                (format #f "the dev bind mount is still there: umount ~a" dir))))

(define (debian-build-stale-lock! port dir)
  "Drop live-build's lock file when a build that did not finish left it.

Every live-build stage that mounts or unmounts something takes @file{.lock} in
the description and removes it from an exit trap, and a build that was killed - a
container stopped, a machine that went down - leaves the file.  The next build
then stops in the first stage that asks for it - @samp{lb chroot_devpts already
locked} - before it has done anything.  live-build's lock is a file and not a
held descriptor: it says that a stage is running only while one is, and this is
the build that would start one."
  (let ((lock (format #f "~a/.lock" dir)))
    (when (file-exists? lock)
      (debian-say port "a build that did not finish left its lock: dropping it")
      (command-run (list "rm" "-f" lock)))))

(define (debian-build-dpkg-journal dir)
  "Return the journal entries an interrupted dpkg left in the chroot.

dpkg writes what it is about to do into @file{var/lib/dpkg/updates} and removes
the entries it applied; a build killed while the chroot's @command{apt-get} was
installing leaves them there."
  (let ((updates (format #f "~a/chroot/var/lib/dpkg/updates" dir)))
    (if (file-exists? updates)
      (scandir updates (lambda (name) (not (member name '("." "..")))))
      '())))

(define (debian-build-repair-dpkg! port dir)
  "Configure what an interrupted dpkg left in the chroot, before it is read again.

Every dpkg run in a chroot with a journal answers @samp{dpkg was interrupted, you
must manually run 'dpkg --configure -a'}, and live-build's chroot stage runs one
of its own: the next build stopped in the first stage that installs a package -
@samp{lb chroot_archives chroot install} - and said nothing about the chroot
being why.  The chroot's own dpkg is the one asked, because it is the version
that wrote the journal."
  (unless (null? (debian-build-dpkg-journal dir))
    (debian-say port "the chroot's dpkg was interrupted: configuring what it left")
    (let ((chroot (format #f "~a/chroot" dir)))
      (unless (zero? (command-run (list "chroot" chroot "dpkg" "--configure" "-a")))
        (debian-stop port
                     (format #f "the chroot's dpkg could not be configured: run ~a by hand"
                             (command-line-text
                              (list "chroot" chroot "dpkg" "--configure" "-a"))))))))

(define (debian-build-bind-dev! port dir)
  "Bind @var{dir} on itself with @code{dev}, and return its mount.

A bind mount has flags of its own, so remounting the bind with @code{dev} clears
the @code{nodev} the parent mount carries for this build alone; the parent - the
checkout's @file{/home} - is not remounted and every other process still sees it
as it was."
  (let ((bind (command-run (list "mount" "--bind" dir dir))))
    (unless (zero? bind)
      (debian-stop port
                   (format #f "the build directory could not be bound with dev: ~a" dir)))
    (let ((remount (command-run (list "mount" "-o" "remount,bind,dev" dir dir))))
      (unless (zero? remount)
        (command-run (list "umount" dir))
        (debian-stop port
                     (format #f "the build directory could not be remounted with dev: ~a"
                             dir))))
    dir))

(define (debian-build-reset-stale-state! port dir)
  "Clear live-build's stages when the description has no config tree of its own.

A description a render replaced before the renderer kept live-build's files has
stage stamps and a chroot but no @file{config/common}: @code{lb build} would skip
@command{lb config}, use live-build's defaults - the current testing suite, not
the one the description names - and reuse the chroot a wrong suite touched.
@command{lb clean --all} drops the stage files, the chroot and the binary tree
and keeps @file{cache/}: the downloaded packages and the bootstrapped base are
not paid for again."
  (when (and (file-exists? (format #f "~a/.build/config" dir))
          (not (file-exists? (format #f "~a/config/common" dir))))
    (debian-say port
                "the description has no live-build config: clearing stale stages, cache kept")
    (unless (zero? (command-run-in dir (list "lb" "clean" "--all")))
      (debian-stop port "live-build could not clear its stale stages"))))

;; What live-build reads out of the rendered description, as paths under it.
;; `auto/config` is live-build's own configuration, and the three `config/` trees
;; are this tree's: the package lists, the payload live-build copies onto the
;; medium, and the hooks it runs inside the chroot.  Everything else under
;; `config/` - `common`, `bootstrap`, `chroot`, `binary` - is live-build's,
;; written by `lb config' from `auto/config'.
(define debian-description-parts
  '("auto/config" "config/package-lists" "config/includes.chroot"
    "config/hooks/normal"))

(define (debian-description-paths dir kind)
  "Return every entry of @var{kind} the description at @var{dir} holds, sorted.

@var{kind} is @command{find}'s spelling of what to look for: @code{f} for a file
and @code{l} for a link.  Both are asked for, because a description is a
directory of files and the units this medium masks are links to
@file{/dev/null} - and @command{sha256sum} cannot read a link that points at a
directory.  A part of the description that is not there yet is skipped: a machine
part way through a render has some of them and not others."
  (let ((parts (filter file-exists?
                       (map (lambda (part) (format #f "~a/~a" dir part))
                            debian-description-parts))))
    (if (null? parts)
      '()
      (sort (command-lines
             (append (list "find") parts
                     (list "(" "-type" kind ")" "-print")))
            string<?))))

(define (debian-description-manifest dir)
  "Return the digest of the description at @var{dir}, as text.

The files' digests and the links' targets, which is the whole of what live-build
reads out of the description.  @code{#f} when a file could not be read: a
description that cannot be hashed is not one to drop a cache for."
  (let* ((files (debian-description-paths dir "f"))
         (links (debian-description-paths dir "l"))
         (digests (if (null? files)
                    ""
                    (command-output (cons "sha256sum" (cons "--" files))))))
    (and digests
      (string-append
       digests "\n"
       (string-join (map (lambda (link)
                           (format #f "link ~a -> ~a" link (readlink link)))
                         links)
                    "\n")
       "\n"))))

(define (debian-build-cached-stages dir)
  "Return the stage stamps a changed description invalidates, as paths.

Every stamp live-build wrote from the description: the chroot's stages, the
installer's and the binary ones.  The bootstrap's stay - it is a suite unpacked
from the Debian archive rather than this tree's text - and so does everything
the chroot it unpacked into holds."
  (let ((build (format #f "~a/.build" dir)))
    (if (file-exists? build)
      (map (lambda (name)
             (format #f "~a/~a" build name))
           (filter (lambda (name)
                     (and (not (string-prefix? "bootstrap" name))
                       (not (string=? "config" name))))
                   (scandir build
                            (lambda (name)
                              (not (member name '("." "..")))))))
      '())))

(define* (debian-build-drop-changed-stages! port dir)
  "Drop live-build's stages when the description is not the one they came from.

live-build remembers every stage with a stamp in @file{.build/} and a build that
finds one skips that stage whatever the description says: a render that added a
package to the list, or changed the payload, was followed by a build that
installed nothing and packed the rootfs the last build had left.  The medium that
came out named the release in its banner and carried the packages of the one
before it.

So the description's own files are hashed beside it, and a build whose
description is not the one those stages were built from drops them first.  What
is dropped is the chroot, the installer and the binary stages - the bootstrap
stays, and the chroot it unpacked into is still there, so the packages that did
not change are already installed.  The Emacs hook is what costs an hour of that,
and it asks the binary the last build put in the chroot before it builds.

@file{cache/} is untouched: a second build of the same suite still fetches
almost nothing."
  (let* ((marker (format #f "~a/.heks-built" dir))
         (manifest (debian-description-manifest dir))
         (previous (if (file-exists? marker)
                     (call-with-input-file marker get-string-all)
                     #f)))
    (when manifest
      (unless (equal? previous manifest)
        (let ((stages (debian-build-cached-stages dir)))
          (unless (null? stages)
            (debian-say port
                        "the description changed: live-build's cached stages are dropped")
            (command-run (cons "rm" (cons "-f" stages)))))
        (call-with-output-file marker
                               (lambda (out) (display manifest out)))))))

(define (debian-build-drop-config-stamp! port dir)
  "Drop live-build's config stamp so @code{lb build} runs @code{lb config} again.

The renderer writes @file{auto/config} and the description's own files on every
render, and live-build remembers a configured tree with @file{.build/config}: a
stamp that outlives the config tree makes @code{lb build} skip @command{lb
config} and fall back to the defaults in live-build rather than the options the
description names."
  (command-run (list "rm" "-f" (format #f "~a/.build/config" dir))))

(define (debian-build-drop-binary-tree! port dir)
  "Drop the assembled medium when the installer stage will write it again.

@code{installer_debian-installer} makes @file{binary/dists/stable},
@file{binary/dists/testing} and @file{binary/dists/unstable} symlinks to the
suite's own directory, and @file{binary/debian} a symlink to @file{binary}, with
@command{ln} and no @option{-f} - and @command{ln} refuses a link that is
already there.  They are there after any build that reached the binary stage, so
a build whose installer stage has to run again - the description changed, or the
last build died in it - stopped at @samp{ln: failed to create symbolic link ...
File exists} before it had assembled anything.

So the tree that stage writes into goes when the stage does.  A stamped
installer stage means the tree is the one this build made, and a rebuild that
only has to run xorriso starts from the squashfs that is already there."
  (let ((stamp (format #f "~a/.build/installer_debian-installer" dir))
        (tree (format #f "~a/binary" dir)))
    (when (and (not (file-exists? stamp)) (file-exists? tree))
      (debian-say port
                  "the installer stage runs again: dropping the old medium tree")
      (command-run (list "rm" "-rf" tree)))))

(define (debian-build-drop-stamp! port dir)
  "Drop live-build's stamp for the ISO stage when the ISO is not beside it.

live-build remembers a finished stage with a file in @file{.build/}, and this build
is what takes the artefact out of the directory that stamp is about: a second build
would find @code{binary_iso} done, skip @command{xorriso} and finish with nothing
to name.  So a stamp with no ISO beside it goes, and the stage runs again from the
binary tree that is still there - minutes, rather than the hour the chroot costs."
  (unless (pair? (debian-hybrid-isos dir))
    (debian-say port "no ISO beside the stamp: the binary stage runs again")
    (command-run (list "rm" "-f" (format #f "~a/.build/binary_iso" dir)))))

(define (debian-build-tee-argv log)
  "Return the argv that runs @code{lb build} with its output in @var{log}.

A shell, because a build's progress belongs on the terminal and in a file at the
same time and a process has one standard output.  The line is a constant and the
command is handed to it as arguments - the shape `command-capture' uses - so no
word of it is read by the shell.

@code{pipefail} is why the shell is bash: a pipeline answers the status of its
last program, and @file{tee} exits zero whatever it was handed - so a stage that
failed came back as a build that finished without an ISO, which is a different
failure with a different answer.  bash is on Debian and on every machine that
runs live-build in a container.

@example
(debian-build-tee-argv \"/tmp/description/build.log\")
@end example"
  (list "bash" "-o" "pipefail" "-c" "log=$1; shift; \"$@\" 2>&1 | tee \"$log\""
        "heks-debian-build" log "lb" "build"))

(define* (debian-build-checksum! dir name #:key (port (current-output-port)))
  "Write @var{name}'s SHA-256 beside it, naming the file and not its path.

`sha256sum -c' reads the name out of the file, so writing the path this render
happened to have would tie the pair to one machine's directory: the point of a
checksum beside an artefact is that the two can be handed over together."
  ;; Said before the hash and not after it: an ISO is gigabytes, and `sha256sum'
  ;; is a minute of a terminal showing nothing at the end of an hour's build.
  (debian-say port (format #f "the SHA-256 of ~a" name))
  (let* ((path (format #f "~a/~a" dir name))
         (sum (command-output (list "sha256sum" path))))
    (unless sum
      (debian-stop port
                   (format #f "the checksum of ~a could not be written" path)))
    (call-with-output-file (format #f "~a.sha256" path)
                           (lambda (port)
                             (format port "~a  ~a~%"
                                     (car (string-split sum #\space))
                                     name)))))

(define (debian-build-hand-back! port dir)
  "Give the trees the renderer owns back to the account that started the build.

live-build runs as root and writes root's files into the description, and the next
`maak image-debian-render' runs as the person, not as root: the two trees the
renderer replaces are handed back - whether the build finished or stopped early -
so a second build is a render away rather than an `rm' that is refused.  The
build's own stages stay root's.

@env{SUDO_UID} is how a sudo'd build knows who started it, and a build run from a
root shell has nobody to hand them to.  A `chown' that fails is said and not fatal:
the artefact is built, and the next render can be made to work by hand."
  (let ((uid (getenv "SUDO_UID")))
    (when (and uid (not (string-null? uid)))
      (let ((status (command-run
                     (list "chown" "-R"
                           (format #f "~a:~a" uid (or (getenv "SUDO_GID") uid))
                           (format #f "~a/auto" dir)
                           (format #f "~a/config" dir)))))
        (unless (zero? status)
          (debian-say port "the renderer's trees are still root's: chown them by hand"))))))

(define* (debian-build-main args #:key iso-name (port (current-output-port)))
  "Build the Debian medium and leave the ISO named after this tree.

@var{args} is @code{(command-line)}'s tail: the description's directory, which the
launcher hands over as its own.  @var{iso-name} is the name the artefact is handed
over as - `heks-linux-<version>-debian-<arch>.iso' - and it comes from the module
that owns the version, because a file called `live-image-amd64.hybrid.iso' says
nothing about which release it is.

What it cannot do is say whether the medium works: live-build is a Debian archive,
a chroot and @command{xorriso}, and an hour.  What it can do is stop in the first
second when the tool is missing, and name the log when the build leaves no
artefact.

@example
(debian-build-main '(\"/home/me/project/dist/image-debian\")
                   #:iso-name \"heks-linux-11.3.0-debian-amd64.iso\")
@end example"
  (let ((dir (debian-directory args)))
    (unless iso-name
      (error "debian-build-main: the artefact needs a name" iso-name))
    (debian-build-tool! port)
    ;; The two trees the renderer replaces are handed back whatever the build
    ;; does: a build that stops half way still ran live-build as root, and a
    ;; next render that cannot remove root's files is an `rm' refused before the
    ;; build has begun.
    (dynamic-wind
      (lambda () #t)
      (lambda ()
        ;; What a build that did not finish left in the description comes off
        ;; before anything reads it: live-build's lock stops the first stage that
        ;; mounts something, and its chroot's mounts are what the stamp drops
        ;; would walk into.
        (debian-build-stale-lock! port dir)
        (debian-build-detach-leftovers! port dir)
        (debian-build-reset-stale-state! port dir)
        (debian-build-drop-changed-stages! port dir)
        (debian-build-drop-config-stamp! port dir)
        (debian-build-drop-stamp! port dir)
        (debian-build-drop-binary-tree! port dir)
        (debian-say port "building: live-build's stages land beside the description")
        (let* ((nodev? (debian-build-nodev? dir))
               (status
                (dynamic-wind
                  (lambda ()
                    (when nodev?
                      (debian-say
                       port
                       "the build directory is on a nodev mount: binding it with dev")
                      (debian-build-bind-dev! port dir)))
                  (lambda ()
                    ;; Inside the bind: a repair that runs before it meets the
                    ;; chroot's /dev/null on a nodev build directory.
                    (debian-build-repair-dpkg! port dir)
                    (command-run-in dir
                                    (debian-build-tee-argv
                                     (format #f "~a/build.log" dir))))
                  (lambda ()
                    (when nodev?
                      (debian-build-unbind-dev! port dir))))))
          (unless (zero? status)
            (debian-stop port (format #f "live-build stopped: the log is ~a/build.log"
                                      dir))))
        (let ((built (debian-hybrid-isos dir)))
          (when (null? built)
            (debian-stop port
                         (format #f "the build finished without an ISO: the log is ~a/build.log"
                                 dir)))
          (let ((artefact (format #f "~a/~a" dir iso-name)))
            (command-run (list "mv" (format #f "~a/~a" dir (car built)) artefact))
            (debian-build-checksum! dir iso-name)
            (format port "the medium is ~a~%" artefact)
            (format port "its checksum is beside it: sha256sum -c ~a.sha256~%" iso-name))))
      (lambda ()
        (debian-build-hand-back! port dir)))))

;; ===========================================
;; The same build, in Debian
;; ===========================================

(define (debian-container-engine)
  "Return the container engine this machine has, or @code{#f}.

podman first and docker second: they take the same command line, and podman is the
one this desktop carries."
  (find command-on-path? debian-container-engines))

(define (debian-container-setup-script)
  "Return the one shell line the container runs before the build.

It is a constant and the build's own path is an argument after it, so no word of
the script is built from data.  The shell installs what live-build and the launcher
need - an interpreter, because the build behind the launcher is this tree's
program - and hands over to the same `build-iso.sh' a Debian host runs.
@env{DEBIAN_FRONTEND} is there so a package's configuration question does not wait
for nobody to answer it.

The interpreter is the container's and not the host's: the description is mounted
where it is, and what it carries is the program.

@example
(debian-container-setup-script)
@end example"
  (format #f "set -eu
export DEBIAN_FRONTEND=noninteractive
apt-get update
apt-get install -y live-build ca-certificates ~a
exec sh \"$1\""
          debian-guile-package))

(define* (debian-container-build-argv #:key engine dir image build-script uid gid)
  "Return the argv that builds the description at @var{dir} in @var{engine}.

The container is privileged because live-build is what it is: it debootstraps a
chroot, mounts filesystems inside it and writes a disk image.  The description is
mounted at the absolute path it has on this machine, so the artefact lands in
@file{dist/image-debian} rather than in a container that is deleted afterwards, and
@option{--security-opt label=disable} is what lets an SELinux machine mount a
checkout it labels itself.

@command{lb} is installed in the container on every run rather than kept in a built
image: it is a couple of megabytes against an hour of build, and an image somebody
has to remember to refresh is a second live-build to keep in step.

@example
(debian-container-build-argv #:engine \"podman\" #:dir \"/home/me/project/dist/image-debian\"
                             #:image \"docker.io/library/debian:trixie\"
                             #:build-script \"build-iso.sh\" #:uid \"1000\" #:gid \"1000\")
@end example"
  (append
   (list engine "run" "--rm" "--privileged" "--security-opt" "label=disable"
         "-e" (format #f "SUDO_UID=~a" uid)
         "-e" (format #f "SUDO_GID=~a" gid)
         "-v" (format #f "~a:~a" dir dir)
         "-w" dir
         image
         "sh" "-c" (debian-container-setup-script)
         "heks-debian-container")
   (list (format #f "~a/~a" dir build-script))))

(define* (debian-container-build-main args #:key image
                                      (build-script debian-build-script-filename)
                                      (port (current-output-port)))
  "Build the Debian medium on a machine that is not Debian.

@var{args} is @code{(command-line)}'s tail: the description's directory, which the
launcher hands over as its own.  @var{image} is the container's Debian, at the
suite the medium is built for, and it comes from the module that owns that suite.

live-build is Debian's build tool and a machine that is not Debian carries no
@command{lb}, which made this medium the one artefact in this tree that could only
be built from one distribution.  A container is the whole of the answer and nothing
else changes: Debian at the suite the medium is for, live-build installed in it, and
@file{build-iso.sh} itself run inside it - so there is one build with two ways to
reach it, and a spec that can see both.

@example
(debian-container-build-main '(\"/home/me/project/dist/image-debian\")
                             #:image \"docker.io/library/debian:trixie\")
@end example"
  (let ((dir (debian-directory args))
        (engine (debian-container-engine)))
    (unless image
      (error "debian-container-build-main: the container needs an image" image))
    (unless engine
      (format port "neither podman nor docker is installed: this build runs~%")
      (format port "live-build in one of them.  On Debian, install live-build~%")
      (format port "itself and run it here:~%")
      (format port "    sudo apt-get install live-build~%")
      (exit 1))
    (debian-say port (format #f "building in a Debian container, with ~a" engine))
    (exit (command-run (debian-container-build-argv
                        #:engine engine
                        #:dir dir
                        #:image image
                        #:build-script build-script
                        #:uid (or (getenv "SUDO_UID") "")
                        #:gid (or (getenv "SUDO_GID") ""))))))

;;; debian-build.scm ends here
