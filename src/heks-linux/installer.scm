;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The installer: one plan, and one program that carries it out.
;;
;; The plan is data - which partitions, which filesystems, which lines fstab,
;; the kernel command line and the initramfs get - and it exists twice over,
;; because a boot mode is a different disk layout.  *UEFI comes first*: it is
;; the firmware a modern machine has, it is the mode the wizard starts on, and
;; it is the one that needs an EFI System Partition, a GPT label and GRUB's EFI
;; target.  MBR is the second entry, for a machine whose firmware has no EFI at
;; all: no ESP, a DOS label, the boot flag on the first partition and GRUB's
;; i386-pc target written into the disk's own MBR.
;;
;; Both modes build the same system: a LUKS2 container holding BTRFS, with the
;; root, the homes and the snapshots as three subvolumes, and the kernel and
;; initramfs on a partition of their own outside the encryption.  `/boot` stays
;; out of the container because Void's GRUB cannot derive an Argon2 key and so
;; cannot read a kernel from inside it; the initramfs, which can, asks for the
;; passphrase once.
;;
;; The wizard asks for what it cannot guess - the disk, the passphrase, the
;; machine's name and the user's - and defaults everything else.  It accepts no
;; answer that could be a typo of another disk: the target is typed out, the
;; medium the live system runs from is refused, and the passphrase travels in a
;; file only its owner can read and is shredded as soon as the volume exists,
;; so it is never on a command line and never in `ps'.
;;
;; The plan answers argument vectors, not shell lines: a command is a list of
;; words, and @code{(heks-linux command)} runs it.  The screens are
;; @code{(heks-linux dialog)}: one module for the boxes and the plain console a
;; medium without @command{dialog} falls back to.  The thirteen phases are
;; procedures, and the files the new system boots with are written by Scheme.
;;
;; The module is deliberately free of this tree's libraries beyond the two
;; foundation modules: it runs on a live medium that carries @command{guile}
;; and the payload, and not necessarily @code{guile-scriba}.  The facts that
;; @code{(heks-linux image)}, @code{(heks-linux user-settings)} and
;; @code{(heks-linux virtual-machine)} own travel as a small alist in the
;; launcher, rendered from those modules so the two cannot disagree.

;;; Code:

(define-module (heks-linux installer)
  #:declarative? #t
  #:use-module (ice-9 format)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 string-fun)
  #:use-module (ice-9 textual-ports)
  #:use-module (ice-9 ftw)
  #:use-module (srfi srfi-1)
  #:use-module (heks-linux command)
  ;; The subids alone, and not the module that renders the container's registry:
  ;; this one runs on a medium with guile and the payload, and that module needs
  ;; guile-json and guile-scriba, which the medium has neither of.
  #:use-module (heks-linux containers subids)
  #:use-module (heks-linux dialog)
  #:export (installer-facts
            installer-state
            installer-dmi-dir
            installer-zoneinfo-dir
            installer-keymap-dir
            installer-keyfile
            installer-locale-dir
            installer-setup-i18n!
            installer-G
            installer-G-format
            installer-boot-modes
            installer-boot-mode
            installer-efi?
            installer-boot-mode-label
            installer-layouts
            installer-layout
            installer-layout-label
            installer-layout-encrypted?
            installer-layout-partitions?
            installer-esp-size
            installer-boot-size
            installer-swap-size
            installer-pbkdf-memory
            installer-bootloader-id
            installer-target
            installer-proc-directory
            installer-target-processes
            installer-stop-target-processes
            installer-log
            installer-lock
            installer-partitions
            installer-partition-device
            installer-subvolumes
            installer-subvolume-options
            installer-fstab
            installer-grub-cmdline
            installer-dracut-conf
            installer-grub-install-command
            installer-mount-commands
            installer-existing-mount-commands
            installer-swap-commands
            installer-swap-lines
            installer-projects-base
            installer-project-sources
            installer-extras
            installer-extras-checklist
            installer-plan-rows
            installer-online?
            installer-virtual-machine-kind
            installer-virtual-machine-name
            installer-guest-packages
            installer-target-disk?
            installer-medium-partition?
            installer-partition-candidates
            installer-locale-candidates
            installer-timezone-candidates
            installer-keymap-candidates
            installer-keymap-exists?
            installer-net-interfaces
            installer-wifi-networks
            installer-join-wifi
            installer-required-payload-entries
            installer-proof-check?
            installer-proof-checks
            installer-phases
            installer-work
            installer-command
            installer-capture
            installer-take-lock!
            installer-process-alive?
            installer-write-secret-file
            main
            installer-script))

;; ===========================================
;; The facts the launcher brings
;; ===========================================

;; A medium that carries the payload carries Guile and these modules, and it
;; does not necessarily carry guile-scriba - which is where the image, the
;; settings and the hypervisor tables are written.  So the launcher, rendered by
;; the build, carries them as data: the version, the architecture, the payload
;; the medium unpacks, the two dialog themes, the clock, the language and the
;; keyboard the desktop declares, the projects it is made of, the hypervisors it
;; knows and the package names each one wants.  A default is here for the spec
;; and for a tree that runs the module without a launcher; the medium's launcher
;; replaces every one of them.
(define installer-facts
  (make-parameter
   '((version . "0")
     (arch . "x86_64")
     (name . "heks-linux")
     (payload . "/usr/local/lib/heks-linux/heks-linux-0-rootfs.x86_64.tar.xz")
     (share-dir . "/usr/local/share/heks-linux")
     (theme . "/usr/local/share/heks-linux/dialogrc")
     (theme-contrast . "/usr/local/share/heks-linux/dialogrc-contrast")
     (timezone . "UTC")
     (language . "en_US")
     (keymap . "us")
     (placeholder . "heks")
     (firstboot . "50-heks-firstboot.sh")
     (upstream . "https://github.com/jjba23")
     (checkouts . (("heks-linux" . "trunk")
                   ("heks-emacs" . "trunk")
                   ("heks-bash" . "trunk")))
     (projects-base . "https://github.com/jjba23")
     (projects . ("auga-lens" "balkr" "gagn" "gna" "hittir" "kveld" "loka"
                  "skyla" "vindauga" "lambdock"))
     (hypervisors . ((hyperv "virtual machine")
                     (vmware "vmware")
                     (virtualbox "virtualbox" "innotek")
                     (kvm "qemu" "kvm" "bochs")
                     (xen "xen")
                     (parallels "parallels")
                     (bhyve "bhyve")))
     (labels . ((hyperv . "Hyper-V")
                (vmware . "VMware")
                (virtualbox . "VirtualBox")
                (kvm . "KVM/QEMU")
                (xen . "Xen")
                (parallels . "Parallels")
                (bhyve . "bhyve")))
     (guest-packages . ((kvm "qemu-ga" "spice-vdagent")
                        (vmware "open-vm-tools")
                        (virtualbox "virtualbox-ose-guest")))
     (grub-defaults . "")
     (grub-theme-path . "/boot/grub/themes/heks/theme.txt"))))

(define (installer-fact key)
  "Return the launcher's answer for @var{key}, or @code{#f}.

@example
(installer-fact 'version)
@end example"
  (assq-ref (installer-facts) key))

;; ===========================================
;; The boot modes
;; ===========================================

;; UEFI first: it is what the machine the desktop is meant for has, and it is
;; the mode the wizard preselects.  MBR is the fallback for firmware without
;; EFI, and it is offered second rather than not at all.
(define (installer-boot-modes)
  "Return the boot modes the wizard offers, in the order it offers them."
  '(uefi mbr))

(define installer-boot-mode
  (make-parameter 'uefi))

(define (installer-efi? mode)
  "Return @code{#t} when @var{mode} boots from EFI firmware."
  (eq? mode 'uefi))

(define (installer-boot-mode-label mode)
  "Return the line the menu shows for @var{mode}."
  (case mode
    [(uefi) (installer-G "UEFI (recommended)")]
    [(mbr) (installer-G "Legacy MBR (no EFI firmware)")]
    [else (symbol->string mode)]))

;; ===========================================
;; The layouts
;; ===========================================

;; Three guided layouts, and a fourth door that is not guided at all.  The first
;; is the one this desktop is built around: one disk, a LUKS2 container holding
;; BTRFS, and the subvolumes a snapshot needs.  The second is the same layout
;; without the encryption, for a machine that has no secret worth a passphrase
;; at every boot.  The third is the one a person who has already run fdisk,
;; cfdisk or mkfs wants: the wizard mounts the partitions they name and does not
;; write a table, a filesystem or a container of its own.
(define (installer-layouts)
  "Return the layouts the wizard offers, in the order it offers them."
  '(luks-btrfs btrfs existing))

(define installer-layout
  (make-parameter 'luks-btrfs))

(define (installer-layout-label layout)
  "Return the line the menu shows for @var{layout}."
  (case layout
    [(luks-btrfs)
     (installer-G "One disk, encrypted (LUKS2 + BTRFS), everything on it erased")]
    [(btrfs)
     (installer-G "One disk, unencrypted (BTRFS), everything on it erased")]
    [(existing)
     (installer-G "Partitions I have already made - nothing is erased")]
    [else (symbol->string layout)]))

(define (installer-layout-encrypted? layout)
  "Return @code{#t} when @var{layout} puts a LUKS2 container under the root."
  (eq? layout 'luks-btrfs))

(define (installer-layout-partitions? layout)
  "Return @code{#t} when @var{layout} writes a partition table of its own."
  (not (eq? layout 'existing)))

;; The two partitions outside the encrypted volume, in MiB.  A gigabyte of ESP
;; holds several kernels and an EFI shell with room to spare; a gigabyte of
;; /boot holds the kernels and initramfs of a machine that never prunes them.
(define installer-esp-size
  (make-parameter 1024))

(define installer-boot-size
  (make-parameter 1024))

;; The swap file the installed system gets, in GiB, and zero is an answer: a
;; machine with memory to spare can want no swap, and a wizard that insists
;; decides for the person.  Four gibibytes is a laptop's worth of headroom
;; without being a tenth of a small disk.
(define installer-swap-size
  (make-parameter 4))

;; Argon2id's cost, in KiB.  1 GiB is the price of a passphrase guess, and only
;; the initramfs runs this KDF in this layout, so GRUB's early-boot heap is not
;; the limit.  Lower it on a machine with less memory.
(define installer-pbkdf-memory
  (make-parameter 1048576))

(define installer-bootloader-id
  (make-parameter "heks"))

;; Where the payload is unpacked.  It is a parameter because the spec renders
;; the plan without a disk to mount.
(define installer-target
  (make-parameter "/mnt"))

(define installer-log
  (make-parameter "/var/log/heks-install.log"))

;; One wizard at a time.  The lock is taken before a disk is read, because two
;; wizards on one machine is a partition table written under the other's feet.
;; It is a file created with O_EXCL: the create is the test, and the pid inside
;; is what a lock left by a crash is asked about.
(define installer-lock
  (make-parameter "/run/heks-install.lock"))

;; Where the kernel says where a process runs.  A parameter because the spec
;; asks which of a made-up /proc's processes are inside a made-up target, and
;; stopping the ones that answer would end a stranger's process.
(define installer-proc-directory
  (make-parameter "/proc"))

;; The lists the three picked answers come from.  They are parameters because a
;; spec asks the questions without a machine that carries a zone database or a
;; directory of keymaps, and because a medium that keeps them somewhere else
;; should be able to say so.
(define installer-zoneinfo-dir
  (make-parameter "/usr/share/zoneinfo"))

(define installer-keymap-dir
  (make-parameter "/usr/share/kbd/keymaps"))

;; The medium's catalogues, and the one place a screen's prose is translated.
;; The installer cannot use (heks-linux prelude)'s G_: that module carries
;; guile-scriba, and the installer has to run on a medium built without it.
(define installer-locale-dir
  (make-parameter "/usr/share/locale"))

(define (installer-setup-i18n!)
  "Bind the project's catalogue in the language the last answer chose.

Guile reads the catalogue from @code{/usr/share/locale}, which is where the
image build writes the compiled @file{heks-linux.mo} files, and it reads the
locale from the environment the language answer just set."
  ;; The two are caught apart: a locale the machine does not carry must not
  ;; stop the catalogue being bound, or a translation for the language that is
  ;; there would not load either.
  (catch #t
         (lambda () (setlocale LC_MESSAGES ""))
         (lambda (key . args) #f))
  (catch #t
         (lambda ()
           (bindtextdomain "heks-linux" (installer-locale-dir))
           (textdomain "heks-linux"))
         (lambda (key . args) #f)))

(define (installer-G msg)
  "Translate @var{msg} with the medium's catalogue.

A message with no catalogue entry is returned as written, which is what lets
the prose be English and a half-finished catalogue still usable."
  (catch #t
         (lambda () (gettext msg))
         (lambda (key . args) msg)))

(define (installer-G-format msg replacements)
  "Translate @var{msg} and replace each @code{(NAME . VALUE)} in @var{replacements}.

The msgid is the sentence the catalogue carries, with the placeholders a
translator keeps; the values fill them after the translation so a language that
moves a word still gets the value in the right one."
  (fold (lambda (replacement text)
          (string-replace-substring text (car replacement) (cdr replacement)))
        (installer-G msg)
        replacements))

;; Where the passphrase waits for the container to be made.  It is a parameter
;; so a spec can keep it in its own scratch directory, and so a medium that has
;; a better place than /tmp can say so.
(define installer-keyfile
  (make-parameter #f))

;; Where the firmware says what machine this is.  A parameter for the same
;; reason: a spec asks about a guest without being one.
(define installer-dmi-dir
  (make-parameter "/sys/class/dmi/id"))

;; ===========================================
;; The plan, as data
;; ===========================================

(define* (installer-partitions mode #:key (encrypted? #t))
  "Return @var{mode}'s partitions, in the order they sit on the disk.

Each partition is an alist: its @code{number}, its @code{kind} (one of
@code{efi}, @code{boot} and @code{root}), the @code{size} in MiB (@code{rest}
for the last one), its @code{filesystem}, the @code{label} it is formatted with
and the @code{mount} it lands on.  The root partition carries its
@code{encryption}, because that is the one thing both modes must agree on, and
@var{encrypted?} is what decides it - the two whole-disk layouts differ in that
one answer and in nothing else."
  (case mode
    [(uefi)
     (list (list (cons 'number 1)
                 (cons 'kind 'efi)
                 (cons 'size (installer-esp-size))
                 (cons 'filesystem "vfat")
                 (cons 'label "EFI")
                 (cons 'mount "/boot/efi")
                 (cons 'parted-type "fat32")
                 (cons 'firmware-flag "esp"))
           (list (cons 'number 2)
                 (cons 'kind 'boot)
                 (cons 'size (installer-boot-size))
                 (cons 'filesystem "ext4")
                 (cons 'label "boot")
                 (cons 'mount "/boot")
                 (cons 'parted-type "ext4"))
           (list (cons 'number 3)
                 (cons 'kind 'root)
                 (cons 'size "rest")
                 (cons 'encryption (if encrypted? 'luks 'none))
                 (cons 'filesystem 'btrfs)
                 (cons 'label "heks")
                 (cons 'mount "/")))]
    [(mbr)
     (list (list (cons 'number 1)
                 (cons 'kind 'boot)
                 (cons 'size (installer-boot-size))
                 (cons 'filesystem "ext4")
                 (cons 'label "boot")
                 (cons 'mount "/boot")
                 (cons 'parted-type "ext4")
                 ;; Without an EFI System Partition there is nothing to boot
                 ;; from but the disk itself, so the firmware is told which
                 ;; partition holds the boot code.
                 (cons 'bootable? #t)
                 (cons 'firmware-flag "boot"))
           (list (cons 'number 2)
                 (cons 'kind 'root)
                 (cons 'size "rest")
                 (cons 'encryption (if encrypted? 'luks 'none))
                 (cons 'filesystem 'btrfs)
                 (cons 'label "heks")
                 (cons 'mount "/")))]
    [else (error "unknown boot mode:" mode)]))

(define (installer-subvolumes)
  "Return the BTRFS subvolumes the whole-disk layouts make, as name/mount pairs.

Three subvolumes, not one: a snapshot of @code{@@} then holds the system without
every home directory, and @code{/.snapshots} is a place to put them that is not
inside the subvolume being snapshotted.  The @code{existing} layout makes none:
the partitions are the person's, and the wizard mounts them as they are."
  '(("@" "/")
    ("@home" "/home")
    ("@snapshots" "/.snapshots")))

;; ===========================================
;; The files the installed system boots with
;; ===========================================

(define (installer-subvolume-options mount)
  "Return the mount options the subvolume mounted at @var{mount} gets.

@code{compress=zstd,noatime} is the point of the filesystem; the hardening is
per mountpoint.  A home directory holds no device nodes and no setuid programs,
and a snapshots directory holds neither and no executables either - the same
reasoning as the fstab the guide used to spell by hand."
  (cond
    [(string=? mount "/") "compress=zstd,noatime"]
    [(string=? mount "/.snapshots")
     "compress=zstd,noatime,nodev,nosuid,noexec"]
    [else "compress=zstd,noatime,nodev,nosuid"]))

(define (installer-esp-fstab-line esp)
  "Return the fstab line that mounts @var{esp} at @file{/boot/efi}.

@code{umask=0077} is the option FAT needs: the ESP is a filesystem any user can
read, and the kernel and its command line are not something to hand out."
  (format #f "UUID=~a  /boot/efi  vfat  umask=0077,nodev,nosuid,noexec  0 2\n"
          esp))

(define (installer-fstab mode uuids)
  "Return @file{/etc/fstab} for @var{mode}, with @var{uuids} filled in.

@var{uuids} is an alist of the identifiers the install collected:
@code{root} for the BTRFS filesystem inside the volume, @code{boot} for the
boot partition and, on UEFI, @code{esp}.  They are strings, so the script can
pass the shell variables it read from @code{blkid} instead.

The subvolume rows come from @code{installer-subvolumes}, so the file mounts
exactly what the installer created."
  (let ((root (assq-ref uuids 'root))
        (boot (assq-ref uuids 'boot))
        (esp (assq-ref uuids 'esp)))
    (string-append
     "# /etc/fstab -- written by heks-install\n"
     (string-join
      (map (lambda (subvolume)
             (format #f "UUID=~a  ~a  btrfs  ~a,subvol=~a  0 0\n"
                     root (second subvolume)
                     (installer-subvolume-options (second subvolume))
                     (first subvolume)))
           (installer-subvolumes))
      "")
     (format #f "UUID=~a  /boot  ext4  defaults,nodev,nosuid,noexec  0 2\n"
             boot)
     (if (installer-efi? mode)
       (installer-esp-fstab-line esp)
       ""))))

(define* (installer-grub-cmdline #:key luks root (encrypted? #t) (subvol? #t))
  "Return the value GRUB writes for @code{GRUB_CMDLINE_LINUX_DEFAULT}.

The initramfs is what opens the volume - GRUB never does in this layout - so
the line names the LUKS container by UUID and the BTRFS filesystem to mount as
root, with the subvolume it lives on.  @var{encrypted?} drops the container's
UUID from it, and @var{subvol?} the subvolume: the unencrypted layout keeps the
subvolumes, and a root someone else made is mounted as it is.

The last word is about the screen the question is asked on: plymouth's splash is
off, so dracut asks for the passphrase on the console, where a machine its
graphics cannot draw on still asks it."
  (string-append
   (if encrypted? (format #f "rd.luks.uuid=~a " luks) "")
   (format #f "root=UUID=~a" root)
   (if subvol? " rootflags=subvol=@,compress=zstd,noatime" "")
   " rw quiet splash=0"))

(define* (installer-dracut-conf #:key (encrypted? #t))
  "Return @file{/etc/dracut.conf.d/10-crypt.conf}.

Both modules are named because neither is visible from the environment dracut
runs in: the container is opened before root exists, so the module that opens it
has to be in the initramfs dracut is building, and so does the filesystem it
mounts afterwards.  Without the container the first line is not written - a
machine with no LUKS volume has nothing for the module to open - and the second
stays, because the root is a BTRFS filesystem either way."
  (string-append
   (if encrypted? "add_dracutmodules+=\" crypt \"\n" "")
   "filesystems+=\" btrfs \"
"))

(define (installer-grub-install-command mode device)
  "Return the @code{grub-install} argv that installs @var{mode}'s boot loader.

UEFI writes an EFI binary into the ESP and tells the firmware about it; MBR
writes its first stage into the disk's own boot sector, which is why it needs
the disk and not a partition."
  (if (installer-efi? mode)
    (list "grub-install" "--target=x86_64-efi" "--efi-directory=/boot/efi"
          (string-append "--bootloader-id=" (installer-bootloader-id)))
    (list "grub-install" "--target=i386-pc" device)))

;; ===========================================
;; The disk, as the commands that build it
;; ===========================================

(define (installer-partition-device disk number mode)
  "Return the device @var{disk}'s @var{number} partition has.

A disk is named @file{/dev/vda1} or @file{/dev/nvme0n1p1}: the suffix depends
on whether the disk's own name ends in a digit, and the plan is the one place
that decides it.  @var{mode} is not used by the rule and is taken so a caller
reads as a sentence: the firmware does not change how a partition is named."
  (format #f "~a~a~a" disk
          (if (and (> (string-length disk) 0)
                (char-numeric? (string-ref disk
                                           (- (string-length disk) 1))))
            "p" "")
          number))

(define (installer-subvolume-root? subvolume)
  "Return @code{#t} when @var{subvolume} is the one mounted at @file{/}."
  (string=? (second subvolume) "/"))

(define* (installer-subvolume-mount subvolume target
                                    #:optional (source "/dev/mapper/cryptroot"))
  "Return the argv that mounts @var{subvolume} at its mountpoint under @var{target}.

The root subvolume lands on the target itself; the others on the directory
their mountpoint names inside it.  @var{source} is the volume holding them -
the opened container, or the root partition when there is no container."
  (list "mount" "-o"
        (format #f "~a,subvol=~a"
                (installer-subvolume-options (second subvolume))
                (first subvolume))
        source
        (if (installer-subvolume-root? subvolume)
          target
          (format #f "~a~a" target (second subvolume)))))

(define* (installer-mount-commands mode
                                   #:key (encrypted? #t)
                                   (disk "/dev/vda")
                                   (target "/mnt")
                                   (keyfile "/tmp/heks-key")
                                   (pbkdf-memory (installer-pbkdf-memory)))
  "Return the argument vectors that lay out and mount @var{mode}'s BTRFS root.

They are commands - @code{(\"parted\" \"-s\" \"/dev/vda\" \"mklabel\" \"gpt\")} -
in the order the install runs them, and every device is a path and not a shell
variable: the plan is answered once, and what runs it never reads a shell.

@var{encrypted?} is the difference between the two whole-disk layouts: with it
the root partition holds a LUKS2 container and BTRFS inside that, without it the
partition holds the filesystem itself.  Everything after the filesystem - the
subvolumes, their mountpoints and the boot partition - is the same list either
way, because it is the same layout."
  (let* ((esp (installer-esp-size))
         (boot (installer-boot-size))
         ;; Where each partition starts and ends, in MiB.  The disk's first
         ;; megabyte is left alone: the partition table lives there and a
         ;; partition starting at 0 is one partprobe away from being ignored.
         ;; The last partition ends at `100%', not at `-1': parted reads its own
         ;; options before its arguments, so a bare `-1' is the option it
         ;; refuses and the command never partitions anything.
         (esp-start 1)
         (esp-end (+ esp-start esp))
         (boot-start (if (installer-efi? mode) esp-end 1))
         (boot-end (+ boot-start boot))
         (root-start boot-end)
         (esp-part (installer-partition-device disk 1 mode))
         (boot-part (installer-partition-device
                     disk (if (installer-efi? mode) 2 1) mode))
         (root-part (installer-partition-device
                     disk (if (installer-efi? mode) 3 2) mode))
         ;; What holds the filesystem the subvolumes live in.  The two arms
         ;; below differ in one word and not in every command that follows.
         (root-source (if encrypted? "/dev/mapper/cryptroot" root-part))
         ;; The table and the filesystems on it are two lists because they are
         ;; two moments: `parted' writes a table the kernel has not read yet,
         ;; and /dev/vda1 does not exist until something asks it to.  Formatting
         ;; before that probe is "no such device or address" on the ESP, and an
         ;; install stopped there with the table written and nothing else.
         (table
          (if (installer-efi? mode)
            (list (list "parted" "-s" disk "mklabel" "gpt")
                  (list "parted" "-s" disk "unit" "MiB" "mkpart" "ESP" "fat32"
                        (number->string esp-start) (number->string esp-end))
                  (list "parted" "-s" disk "unit" "MiB" "mkpart" "boot" "ext4"
                        (number->string boot-start) (number->string boot-end))
                  (list "parted" "-s" disk "unit" "MiB" "mkpart" "root"
                        (number->string root-start) "100%")
                  (list "parted" "-s" disk "set" "1" "esp" "on"))
            (list (list "parted" "-s" disk "mklabel" "msdos")
                  (list "parted" "-s" disk "unit" "MiB" "mkpart" "primary"
                        "ext4" (number->string boot-start)
                        (number->string boot-end))
                  (list "parted" "-s" disk "unit" "MiB" "mkpart" "primary"
                        (number->string root-start) "100%")
                  (list "parted" "-s" disk "set" "1" "boot" "on"))))
         (formats
          (if (installer-efi? mode)
            (list (list "mkfs.vfat" "-F32" "-n" "EFI" esp-part)
                  (list "mkfs.ext4" "-L" "boot" boot-part))
            (list (list "mkfs.ext4" "-L" "boot" boot-part)))))
    (append
     (list
      ;; A disk that held something is not a disk that is empty: the old
      ;; signatures survive a rewrite of the table and confuse blkid later.
      (list "wipefs" "-a" disk)
      (list "swapoff" "-a"))
     table
     (list (list "partprobe" disk)
           (list "udevadm" "settle"))
     formats
     ;; `-f': the signature of a system that was here before lives inside the
     ;; partition, which `wipefs -a' on the disk does not touch, and mkfs.btrfs
     ;; refuses a device that still carries one (exit 1).
     (if encrypted?
       (list
        ;; The key comes from a file, never from the command line: `ps' is
        ;; world-readable, and a passphrase in argv is on the record.
        ;; --batch-mode stops cryptsetup's own "Are you sure?" on the terminal:
        ;; under the log window that prompt cannot be read, so the answer it
        ;; gets is an abort (exit 1) and the disk keeps a table with no
        ;; container on it.
        (list "cryptsetup" "luksFormat" "--batch-mode" "--type" "luks2"
              "--pbkdf" "argon2id"
              "--pbkdf-memory" (number->string pbkdf-memory)
              "--pbkdf-parallel" "4" "--key-file" keyfile root-part)
        (list "cryptsetup" "open" "--key-file" keyfile root-part "cryptroot")
        (list "shred" "-u" keyfile)
        (list "mkfs.btrfs" "-f" "-L" "heks" root-source))
       (list (list "mkfs.btrfs" "-f" "-L" "heks" root-source)))
     (list (list "mount" root-source target))
     ;; The subvolumes come from one list, so what is created here is what
     ;; fstab mounts and what the summary promises.
     (map (lambda (subvolume)
            (list "btrfs" "subvolume" "create"
                  (format #f "~a/~a" target (first subvolume))))
          (installer-subvolumes))
     (list (list "umount" target)
           (list "mkdir" "-p" target))
     (list (installer-subvolume-mount
            (find installer-subvolume-root? (installer-subvolumes))
            target root-source))
     (list (cons "mkdir"
                 (cons "-p"
                       (append
                        (map (lambda (subvolume)
                               (format #f "~a~a" target (second subvolume)))
                             (remove installer-subvolume-root?
                                     (installer-subvolumes)))
                        (list (format #f "~a/boot" target)))))
           (list "mount" boot-part (format #f "~a/boot" target)))
     ;; The ESP's mountpoint is made after the boot partition is mounted, not
     ;; with the others: /boot/efi lives inside the boot partition, so one made
     ;; before this mount is hidden by it, and the mount under it is then a path
     ;; that does not exist.
     (if (installer-efi? mode)
       (list (list "mkdir" "-p" (format #f "~a/boot/efi" target))
             (list "mount" esp-part (format #f "~a/boot/efi" target)))
       '())
     (map (lambda (subvolume)
            (installer-subvolume-mount subvolume target root-source))
          (remove installer-subvolume-root? (installer-subvolumes))))))

(define* (installer-existing-mount-commands mode
                                            #:key (root-part "/dev/vda3")
                                            (boot-part "/dev/vda2")
                                            (esp-part "/dev/vda1")
                                            (target "/mnt"))
  "Return the commands that mount partitions the person made themselves.

Nothing is written: no table, no filesystem, no container and no subvolume.  The
answers are the partitions, and this is the smallest sequence that puts them
where the rest of the install expects them - root on the target, /boot under it,
and on UEFI the ESP inside that, in that order, because each mountpoint lives
inside the one before it."
  (append
   (list (list "mount" root-part target)
         (list "mkdir" "-p" (format #f "~a/boot" target))
         (list "mount" boot-part (format #f "~a/boot" target)))
   (if (installer-efi? mode)
     (list (list "mkdir" "-p" (format #f "~a/boot/efi" target))
           (list "mount" esp-part (format #f "~a/boot/efi" target)))
     '())))

(define* (installer-swap-commands target #:key (size (installer-swap-size)))
  "Return the commands that make the swap file, as argument vectors.

The file is made the one way that works on every layout this wizard can leave
behind: an empty file with copy-on-write off before anything is written into it,
then @command{fallocate}, then @command{mkswap}.  @command{btrfs filesystem
mkswapfile} would do the first two and is one btrfs-progs version away from not
being there, and the two commands it replaces make a swap file on ext4 as well.
A @var{size} of zero makes no file, which is a machine that wants no swap."
  (if (<= size 0)
    '()
    (list (list "touch" (format #f "~a/swap" target))
          (list "chattr" "+C" (format #f "~a/swap" target))
          (list "fallocate" "-l" (format #f "~aG" size)
                (format #f "~a/swap" target))
          (list "chmod" "600" (format #f "~a/swap" target))
          (list "mkswap" (format #f "~a/swap" target)))))

(define (installer-swap-lines)
  "Return the fstab row that starts the swap file at boot.

Appending to fstab is what activates it: Void's stage 1 runs @command{swapon -a}
after the filesystems are mounted.  Nothing here configures hibernation - resume
from a swap file needs the file's physical offset on the kernel command line,
and an offset that changes the day the file is recreated is a machine that
hibernates into the wrong blocks."
  "/swap  none  swap  defaults  0 0\n")

;; ===========================================
;; What the new system can be ready with
;; ===========================================

(define installer-projects-base
  (make-parameter "https://github.com/jjba23"))

(define (installer-project-sources)
  "Return every project the desktop is made of, as @code{(NAME . URL)} pairs.

The three heks projects come from the checkout base the image was built from;
the collection's programs and the dock have their own pages.  One list, so the
install-time cloner and the build-time cloner cannot disagree about where the
desktop comes from."
  (append
   (map (lambda (checkout)
          (cons (car checkout)
                (format #f "~a/~a.git" (installer-fact 'upstream) (car checkout))))
        (or (installer-fact 'checkouts) '()))
   (map (lambda (project)
          (cons project
                (format #f "~a/~a.git"
                        (or (installer-fact 'projects-base)
                          (installer-projects-base))
                        project)))
        (or (installer-fact 'projects) '()))))

(define (installer-extras)
  "Return what the wizard offers after the disk is written, as data.

Each extra is an alist: its @code{key} (the tag the checklist returns), the
@code{label} the checklist shows, whether it is @code{default?} and the
@code{task} the account runs inside the new system.

The defaults are what a person who just installed a workstation wants: the
checkouts, because the two builds below read them, the package sets, because a
desktop without the compilers and the command line it was built for is a
desktop that asks for `maak install-xbps` on the first day, and the
applications, because the keys that open a browser and a file manager are part
of the desktop - a machine that installs neither has keys that say nothing.  The
ones that pull more than a few gigabytes are offered off - the Flatpak catalog
registers Flathub and installs forty applications, Emacs is an hour of
compilation and the local model's weights are about five - because a wizard
that starts those unless told otherwise is not a friendly wizard.  They are one
keystroke away, which is what \"out of the box\" means here."
  (list (list (cons 'key 'checkouts)
              (cons 'default? #t)
              (cons 'label "Clone the desktop programs into ~/Hacking")
              (cons 'task 'clone))
        (list (cons 'key 'packages)
              (cons 'default? #t)
              (cons 'label "Install the workstation package sets (network, a few GB)")
              (cons 'task 'install-xbps))
        (list (cons 'key 'apps)
              (cons 'default? #t)
              (cons 'label
                    "Install the desktop applications (browser, files, GIMP, OBS, vault)")
              (cons 'task 'install-apps))
        (list (cons 'key 'shell-emacs)
              (cons 'default? #t)
              (cons 'label "Configure the shell and the editor (Emacs, heks-bash, heks-emacs)")
              (cons 'task 'install-shell-emacs))
        (list (cons 'key 'assistant)
              (cons 'default? #t)
              (cons 'label "Install the ECA assistant the editor runs (network)")
              (cons 'task 'install-eca))
        (list (cons 'key 'model)
              (cons 'default? #f)
              ;; Off by default, and never on the medium: the ISO carries no
              ;; weights, runner or corpus, so this is the one way the model
              ;; arrives - and only when the person ticks it.
              (cons 'label
                    "Download the local model (Qwen2.5-Coder, about 5 GB)")
              (cons 'task 'install-model))
        (list (cons 'key 'flatpak)
              (cons 'default? #f)
              (cons 'label "Install the Flatpak applications (Flathub, a few GB)")
              (cons 'task 'install-flatpak))
        (list (cons 'key 'sandbox)
              (cons 'default? #f)
              ;; Off by default, like the Flatpak set: the runner is a program a
              ;; machine opts into by declaring a profile, and a boundary nobody
              ;; asked for is a program that breaks unexplainably.
              (cons 'label "Render the path sandbox runner (a program, its grants)")
              (cons 'task 'install-sandbox))
        (list (cons 'key 'emacs)
              (cons 'default? #f)
              (cons 'label "Build Emacs master with PGTK (network, about an hour)")
              ;; The build lives in heks-emacs, and it reads a checkout of
              ;; Emacs master in the account's Scratch directory: the task can
              ;; make neither, so the extra carries them.
              (cons 'project "heks-emacs")
              (cons 'clone "https://github.com/emacs-mirror/emacs.git")
              (cons 'task 'emacs-update))))

(define (installer-extras-checklist)
  "Return the @code{dialog --checklist} rows for the extras.

A row is @code{(TAG LABEL ONOFF)}, which is what @code{dialog-checklist} takes;
the tag becomes the answer the extras are chosen by and the label is a sentence,
so its spaces stay inside one argument."
  (map (lambda (extra)
         (list (symbol->string (assq-ref extra 'key))
               (assq-ref extra 'label)
               (if (assq-ref extra 'default?) "on" "off")))
       (installer-extras)))

;; ===========================================
;; The state a wizard carries
;; ===========================================

;; The answers, the dialog handle and the phase clock travel in one alist: a
;; parameter rather than a global, so the spec can run the phases twice in one
;; process without the second read the first's answers.
(define installer-state
  (make-parameter '()))

(define (state-ref key)
  "Return the wizard's answer for @var{key}, or @code{#f}."
  (assq-ref (installer-state) key))

(define (state-set! key value)
  "Set @var{key} in the wizard's state to @var{value}."
  (installer-state
   (acons key value
          (filter (lambda (pair) (not (eq? (car pair) key)))
                  (installer-state)))))

;; The one command runner and the one capture.  They are parameters so a spec
;; can hand the program a stub disk: the phases run the argument vectors through
;; them, and nothing in this module calls @code{system*} or a shell itself.
(define installer-command
  (make-parameter command-run))

(define* (installer-capture-default argv #:key input)
  "Capture @var{argv}'s standard output, with @var{input} on its standard input."
  (command-capture argv #:input input))

(define installer-capture
  (make-parameter installer-capture-default))

(define (installer-run-command argv)
  "Run @var{argv} and answer its exit status."
  ((installer-command) argv))

(define (installer-run! argv)
  "Run @var{argv}, and stop the install when it fails."
  (let ((status (installer-run-command argv)))
    (unless (zero? status)
      (installer-die (format #f "~a failed (exit ~a)"
                             (command-line-text argv) status)))))

(define (installer-forgive argv)
  "Run @var{argv}, say so when it fails, and answer its exit status."
  (let ((status (installer-run-command argv)))
    (unless (zero? status)
      (installer-log-line (format #f "~a did not run (exit ~a)"
                                  (command-line-text argv) status)))
    status))

(define (installer-output argv)
  "Return what @var{argv} wrote to its standard output, or @code{#f} if it failed."
  (let ((result ((installer-capture) argv)))
    (and (zero? (car result))
      (string-trim-right (cdr result) #\newline))))

(define (installer-lines argv)
  "Return the non-empty lines @var{argv} wrote to its standard output."
  (let ((output (installer-output argv)))
    (if output
      (remove string-null? (string-split output #\newline))
      '())))

;; ===========================================
;; Writing files, without a shell
;; ===========================================

(define (installer-write-file path contents)
  "Write @var{contents} to @var{path}, replacing what was there."
  (let ((port (open-file path "w")))
    (set-port-encoding! port "UTF-8")
    (dynamic-wind
      (lambda () #t)
      (lambda () (display contents port))
      (lambda () (close-port port)))))

(define (installer-append-file path contents)
  "Append @var{contents} to @var{path}."
  (let ((port (open-file path "a")))
    (set-port-encoding! port "UTF-8")
    (dynamic-wind
      (lambda () #t)
      (lambda () (display contents port))
      (lambda () (close-port port)))))

(define (installer-mkdir-p path)
  "Make @var{path} and every directory above it that is not there yet."
  (unless (or (string-null? path) (file-exists? path))
    (installer-mkdir-p (dirname path))
    (catch 'system-error
           (lambda () (mkdir path #o755))
           (lambda (key . args)
             (unless (file-exists? path) (apply throw key args))))))

(define (installer-write-file-mode path contents mode)
  "Write @var{contents} to @var{path} and give it @var{mode}."
  (installer-write-file path contents)
  (chmod path mode))

(define (installer-write-secret-file path contents)
  "Write @var{contents} to @var{path}, created readable by its owner alone.

The mode is set when the file is created, not after: a passphrase written into a
world-readable file and chmodded afterwards is a passphrase another account
could read in the window between the two."
  (catch 'system-error
         (lambda () (delete-file path))
         (lambda (key . args) #f))
  (let ((port (open path (logior O_WRONLY O_CREAT O_EXCL) #o600)))
    (set-port-encoding! port "UTF-8")
    (dynamic-wind
      (lambda () #t)
      (lambda () (display contents port))
      (lambda () (close-port port)))))

(define (installer-read-file path)
  "Return what @var{path} holds, or @code{#f} when it is not there."
  (and (file-exists? path)
    (call-with-input-file path get-string-all)))

(define (installer-symlink target link)
  "Point @var{link} at @var{target}, replacing whatever it was."
  (catch 'system-error
         (lambda () (delete-file link))
         (lambda (key . args) #f))
  (catch 'system-error
         (lambda () (symlink target link))
         (lambda (key . args) #f)))

(define (installer-now)
  "Return the number of seconds since the epoch."
  (quotient (get-internal-real-time) internal-time-units-per-second))

(define (installer-elapsed seconds)
  "Return @var{seconds} as a person reads it: 41s, 2m10s, 1h02m."
  (cond
    [(>= seconds 3600)
     (format #f "~dh~2,'0dm" (quotient seconds 3600)
             (quotient (remainder seconds 3600) 60))]
    [(>= seconds 60)
     (format #f "~dm~2,'0ds" (quotient seconds 60) (remainder seconds 60))]
    [else (format #f "~as" seconds)]))

;; ===========================================
;; The record
;; ===========================================

(define (installer-log-line message)
  "Say @var{message} in the record, and on the console while it owns it.

Two places, and which one is live depends on what is on the screen: the file is
always written, and the console gets the same line unless the log window is up -
two writers on one terminal fight over it."
  (let ((port (open-file (installer-log) "a")))
    (set-port-encoding! port "UTF-8")
    (dynamic-wind
      (lambda () #t)
      (lambda () (format port "[heks-install] ~a\n" message))
      (lambda () (close-port port))))
  (when (state-ref 'console-log?)
    (format (current-error-port) "[heks-install] ~a\n" message)
    (force-output (current-error-port))))

(define (installer-say message)
  "Write @var{message} on the console without the record's ceremony.

A failure has to reach the person even when the log window took the console
over, and a failure that reaches neither is a shell prompt with no reason on it."
  (format (current-error-port) "heks-install: ~a\n" message)
  (force-output (current-error-port)))

;; ===========================================
;; The screens
;; ===========================================

(define (installer-ui-prefs)
  "Return the file that remembers how the screens were drawn."
  (format #f "~a/heks-install-ui" (dirname (installer-log))))

(define (installer-read-ui-prefs)
  "Read the accessibility answers a stopped install left behind."
  (let ((text (installer-read-file (installer-ui-prefs))))
    (when text
      (state-set! 'plain-screens (not (eq? #f (string-contains text "plain"))))
      (state-set! 'contrast-screens
                  (not (eq? #f (string-contains text "contrast")))))))

(define (installer-on-off value)
  "Return @var{value} the way a checklist spells a state."
  (if value "on" "off"))

(define (installer-apply-accessibility)
  "Turn the accessibility answers into the dialog they asked for."
  (let ((dialog (state-ref 'dialog)))
    (when (state-ref 'plain-screens)
      (set-dialog-plain! dialog #t))
    (when (and (state-ref 'contrast-screens)
            (file-exists? (installer-fact 'theme-contrast)))
      (set-dialog-theme! dialog (installer-fact 'theme-contrast)))
    (installer-mkdir-p (dirname (installer-ui-prefs)))
    (installer-write-file
     (installer-ui-prefs)
     (string-append
      (if (state-ref 'plain-screens) "plain\n" "")
      (if (state-ref 'contrast-screens) "contrast\n" "")))
    (installer-log-line
     (if (dialog-plain? dialog)
       "the screens are plain text, one line per question"
       "the screens are boxed"))
    (when (state-ref 'contrast-screens)
      (installer-log-line "high contrast is on: white ink on black, no colour"))))

;; The steps of the wizard, in the order it asks them.  A screen's title is the
;; step it belongs to and where that step sits in the list, so a question asked
;; again - the second box of a password, an answer typed wrong, a network joined
;; twice - keeps its place instead of counting up, and a step a machine skips
;; (no encryption, no virtual machine, already online) is one the count does not
;; invent an answer for.  Counting calls rather than steps is how a title came to
;; read 18/16: the total was shaved by the layout while every re-asked box still
;; added one.
;;
;; A step is a list of the titles its boxes wear: the target is one step whether
;; it is a whole disk with its confirmation or three partitions, and a wireless
;; network is the internet step one box further in.
(define installer-screen-steps
  '(("The language")
    ("The screens")
    ("Heks GNU/Linux")
    ("Firmware")
    ("The layout")
    ("Where should it live?" "Which partition is /"
     "Which partition is /boot" "Which partition is the ESP")
    ("The internet" "Wireless")
    ("Encryption")
    ("The swap file")
    ("The clock")
    ("The keyboard")
    ("Hostname")
    ("User")
    ("User password")
    ("Administration")
    ("Root account")
    ("A few last things")
    ("The virtual machine")
    ("The plan")))

(define (installer-step-of step)
  "Return @code{(@var{position} . @var{total})} for @var{step}, or @code{#f}."
  (let loop ((steps installer-screen-steps) (position 1))
    (cond
      [(null? steps) #f]
      [(member step (car steps))
       (cons position (length installer-screen-steps))]
      [else (loop (cdr steps) (+ position 1))])))

(define* (installer-screen! label #:key (step #f))
  "Return the title @var{label} wears, with how far along the wizard is.

@var{step} is the step the box belongs to when the box's own title is not one
the list names - the confirmation that names the disk is the target step asked
once more.  A title no step names is drawn without a count rather than with one
that does not add up."
  (let* ((place (installer-step-of (or step label)))
         (name (installer-G label))
         (title (if place
                  (format #f "~a (~a/~a)" name (car place) (cdr place))
                  name)))
    (state-set! 'screen-title title)
    title))

(define (installer-dialog)
  "Return the wizard's screen handle."
  (state-ref 'dialog))

(define* (installer-menu label prompt rows #:key default)
  "Ask @var{rows} on a screen titled @var{label} and answer the chosen tag.

The prompt and each row's label are msgids: a row's tag is the answer and stays
as it was, and its label is the sentence the catalogue translates."
  (let ((translated (map (lambda (row)
                           (cons (car row) (installer-G (cdr row))))
                         rows)))
    (or (dialog-menu (installer-dialog) (installer-screen! label)
                     (installer-G prompt) translated
                     #:default default)
      (installer-cancel))))

(define* (installer-input label prompt #:key (default "") (step #f))
  "Ask for a line on a screen titled @var{label} and answer it.

@var{step} names the step of the wizard the box belongs to when the title is
not one the step list names - a confirmation that names the disk is the target
question asked once more."
  (or (dialog-input (installer-dialog)
                    (installer-screen! label #:step (or step label))
                    (installer-G prompt)
                    #:default default)
    (installer-cancel)))

(define (installer-checklist label prompt rows)
  "Ask which of @var{rows} to keep, on a screen titled @var{label}."
  (let ((translated (map (lambda (row)
                           (list (first row) (installer-G (second row))
                                 (third row)))
                         rows)))
    (dialog-checklist (installer-dialog) (installer-screen! label)
                      (installer-G prompt) translated)))

(define (installer-secret label prompt)
  "Ask for text that is not echoed, on a screen titled @var{label}."
  (or (dialog-secret (installer-dialog) (installer-screen! label)
                     (installer-G prompt))
    (installer-cancel)))

(define (installer-message label text)
  "Show @var{text} in a box titled @var{label} and wait for a key.

A program run without a screen - the spec's phases - has nothing to draw on, and
a message that is not drawn is not a failure.  The title and the text are
msgids."
  (let ((dialog (installer-dialog)))
    (when dialog
      (dialog-msg dialog (installer-G label) (installer-G text)))))

(define (installer-info text)
  "Show @var{text} under the current screen's title while the next step runs.

What it says is already translated and filled: an announcement built from an
answer is the sentence's msgid with the answer in it, and translating the filled
sentence would look up a msgid no catalogue carries.  A program run without a
screen - the spec's phases - has nothing to draw on, and a step that is not
announced is not a failure."
  (let ((dialog (installer-dialog)))
    (when dialog
      (dialog-info dialog
                   (or (state-ref 'screen-title) (installer-G "Heks GNU/Linux"))
                   text))))

(define (installer-yes? label text)
  "Ask @var{text} and answer whether the yes button was taken."
  (let ((dialog (installer-dialog)))
    (and dialog
      (dialog-yes? dialog (installer-G label) (installer-G text)))))

;; ===========================================
;; Leaving, and stopping
;; ===========================================

(define (installer-cancel)
  "Leave the wizard without touching the disk, or stop a running install.

Before the disk is written a cancellation is a way out, not a failure: nothing
has been touched and the screen says so.  After it, the same answer means what
it says."
  (if (state-ref 'writing)
    (installer-die "cancelled while writing: the target may be half written")
    (begin
      (installer-log-line "cancelled: nothing has been written")
      (installer-message
       "Heks GNU/Linux"
       "Nothing has been written.

The disk was not touched, and this machine is still the medium it booted from.
Run heks-install again when you are ready.")
      (exit 0))))

(define (installer-stop-log-window)
  "End the box that follows the record, when one is up."
  (let ((pid (state-ref 'log-window)))
    (when pid
      (dialog-untail pid)
      (state-set! 'log-window #f)
      (state-set! 'console-log? #t))))

(define (installer-process-root process)
  "Return @var{process}'s root directory as @code{(DEV . INO)}, or @code{#f}.

The kernel is asked rather than a command line or a name: @file{/proc/<pid>/root}
is a link to the root of the process's namespace, so it names the mount the
process runs in and nothing else.  A process that ended between the scan and
this question answers @code{#f}, as does one whose root the kernel will not
show this user."
  (catch #t
         (lambda ()
           (let ((info (stat (format #f "~a/~a/root"
                                     (installer-proc-directory) process))))
             (cons (stat:dev info) (stat:ino info))))
         (lambda (key . args) #f)))

(define (installer-target-processes)
  "Return the pids of the processes running inside the target.

The desktop's stores are daemons, and in the installer's chroot they are started
by @command{heks-setup}: they serve the rootfs inside the target, wait on the
socket they bound there, and outlive the phase that started them.  A target
held open that way is what answers @samp{target is busy} to @command{umount} at
the end of a successful install, @samp{Device cryptroot is still in use} to
@command{cryptsetup close} after it, and a disk a second install cannot have.

A finished install has nothing running in the target, which is the point: what
this finds is what the wizard started and did not stop, found by the one fact
the kernel keeps - the target's mountpoint is the process's root."
  (let ((root (catch #t
                     (lambda () (stat (installer-target)))
                     (lambda (key . args) #f)))
        (directory (installer-proc-directory)))
    (if (or (not root) (not (file-exists? directory)))
      '()
      (filter-map
       (lambda (entry)
         (let ((pid (string->number entry)))
           (and pid
             (let ((process (installer-process-root entry)))
               (and process
                 (= (car process) (stat:dev root))
                 (= (cdr process) (stat:ino root))
                 pid)))))
       (catch #t
              (lambda () (scandir directory))
              (lambda (key . args) '()))))))

(define (installer-stop-target-processes)
  "Stop every process still running in the target, and answer their pids.

SIGTERM first: what this stops is a store's daemon, which has a database to
close, and a daemon killed outright is a store that needs repairing.  One that
does not go in three seconds is killed, because it is holding the disk this
install has finished with."
  (let ((pids (installer-target-processes)))
    (for-each (lambda (pid)
                (catch #t (lambda () (kill pid SIGTERM))
                       (lambda (key . args) #f)))
              pids)
    (let loop ((tries 30) (alive pids))
      (cond
        [(null? alive) pids]
        [(zero? tries)
         (for-each (lambda (pid)
                     (catch #t (lambda () (kill pid SIGKILL))
                            (lambda (key . args) #f)))
                   alive)
         pids]
        [else
          ;; `usleep' and not `sleep': Guile's `sleep' takes a whole number of
          ;; seconds, and a tenth of one was "wrong-type-arg ... (exact integer
          ;; 0.1)" in the last phase of every install that left a daemon in the
          ;; target.  Three seconds, as the docstring says.
          (usleep 100000)
          (loop (- tries 1)
                (filter installer-process-alive? alive))]))))

(define (installer-unmount path)
  "Unmount @var{path} and everything under it, detaching what will not come off.

A bind mount cannot be forced: @samp{target is busy} is a process still holding
it, and @code{umount -R} answers that by leaving the whole tree where it was.
@option{-l} detaches the mount from the tree at once - the filesystem is let go
when the last process closes it - so the unmounts above it go through."
  (if (zero? (installer-forgive (list "umount" "-R" path)))
    0
    (installer-forgive (list "umount" "-R" "-l" path))))

(define (installer-unmount-target)
  "Take the target apart, the host's pseudo filesystems first.

Those four mounts sit *inside* the target, so @code{umount -R} on the target
meets one of them before the target itself: a @file{/dev} a process still holds
answers @samp{target is busy}, the recursive unmount stops there, and the disk
stays mounted with its container open - which is what then answers
@samp{Device cryptroot is still in use}.  Each one is unmounted on its own
first, so the tree comes apart from the inside out.  Answers the exit status of
the target's own unmount.

What is still running inside the target is stopped before any of them goes: a
mount is busy because a process holds it, and the daemons @command{heks-setup}
started in its chroot are processes that were never the install's to leave
behind."
  (let ((stopped (installer-stop-target-processes)))
    (unless (null? stopped)
      (installer-log-line
       (format #f "stopped ~a process(es) still running in the target"
               (length stopped)))))
  (for-each
   (lambda (tree)
     (installer-unmount (format #f "~a/~a" (installer-target) tree)))
   '("run" "dev" "sys" "proc"))
  (installer-unmount (installer-target)))

(define (installer-clean-up)
  "Put the machine back the way a second attempt wants to find it.

A disk that is half written and still mounted is a retry that fails somewhere
nobody can explain - `wipefs` on a mounted device, a `mount` whose mountpoint is
busy - so the target is unmounted and the container closed, and a cleanup that
cannot says so without becoming a second failure."
  (when (and (state-ref 'disk-ready) (not (state-ref 'cleaning)))
    (state-set! 'cleaning #t)
    (installer-log-line "putting the machine back the way a second attempt wants it")
    (if (zero? (installer-unmount-target))
      (installer-log-line "the target is unmounted again")
      (installer-log-line
       (format #f "the target could not be unmounted: umount -R ~a"
               (installer-target))))
    (when (zero? (installer-forgive (list "cryptsetup" "status" "cryptroot")))
      (if (zero? (installer-forgive (list "cryptsetup" "close" "cryptroot")))
        (installer-log-line "the container is closed again")
        (installer-log-line
         "the container could not be closed: cryptsetup close cryptroot")))))

(define (installer-die message)
  "Stop the install, say why twice, and leave the machine ready for a retry.

A failure is said on stderr, because stdout may be a command substitution
holding an answer, and on the screen, because a wizard that vanishes leaves a
person with a login prompt and half a disk."
  (installer-stop-log-window)
  (let ((phase (state-ref 'phase-name))
        (steps (state-ref 'steps)))
    (if phase
      (installer-log-line
       (format #f "FAILED in phase ~a/~a '~a': ~a"
               steps (length installer-phases) phase message))
      (installer-log-line (format #f "FAILED: ~a" message))))
  (installer-log-line (format #f "the whole record is ~a" (installer-log)))
  (if (state-ref 'phase-name)
    (installer-say
     (format #f "the install stopped in phase ~a (~a): ~a"
             (state-ref 'steps) (state-ref 'phase-name) message))
    (installer-say (format #f "the install stopped: ~a" message)))
  (installer-say (format #f "the whole record is ~a" (installer-log)))
  (installer-clean-up)
  (when (installer-dialog)
    (catch #t
           (lambda ()
             (installer-message
              "Heks GNU/Linux"
              (format #f "The install stopped.

~a

Nothing after this point ran, and ~a may be half written.  The whole record is ~a: read \
it, then run heks-install again."
                      message
                      (or (state-ref 'target-label) "the disk")
                      (installer-log))))
           (lambda (key . args) #f)))
  (exit 1))

;; ===========================================
;; The machine, and what it holds
;; ===========================================

(define (installer-mode-label mode)
  "Return the line the wizard shows for @var{mode}."
  (installer-boot-mode-label mode))

(define (installer-disk-size-gib disk)
  "Return @var{disk}'s size in whole GiB, or 0 when it cannot be read."
  (let ((bytes (installer-output (list "lsblk" "-dbno" "SIZE" disk))))
    (if (and bytes (string->number bytes))
      (quotient (string->number bytes) 1073741824)
      0)))

(define (installer-block-device? device)
  "Return @code{#t} when @var{device} is there to write to.

A medium that has the device node answers with the node; a program that runs
where the node is not visible - a spec, a container - asks @command{lsblk}, which
names the device only when the kernel has one."
  (or (file-exists? device)
    (equal? (installer-output (list "lsblk" "-dpno" "NAME" device))
            device)))

(define (installer-disk-details disk)
  "Return what a person picks @var{disk} by: size, bus, model, table, contents.

A row that says nothing but `/dev/sda' is what makes somebody erase the wrong
disk: the same letter names the old spinning disk, the new enclosure and the
card reader somebody left plugged in.  Every field may be missing, and a row with
a short field is still a row a person can pick."
  (let* ((size (installer-disk-size-gib disk))
         (bus (or (installer-output (list "lsblk" "-dno" "TRAN" disk)) ""))
         (kind (cond [(string=? bus "") (or (installer-output
                                             (list "lsblk" "-dno" "ROTA" disk))
                                          "")]
                     [(string=? bus "0") "ssd"]
                     [(string=? bus "1") "disk"]
                     [else bus]))
         (model (or (installer-output (list "lsblk" "-dno" "MODEL" disk)) ""))
         (table (or (installer-output (list "lsblk" "-dno" "PTTYPE" disk)) ""))
         (contents (installer-output (list "lsblk" "-rno" "FSTYPE" disk))))
    (string-append
     (format #f "~a  ~a GiB" disk size)
     (if (string-null? kind) "" (format #f "  ~a" kind))
     (if (string-null? model) "" (format #f "  ~a" (string-trim-right model)))
     (if (string-null? table) "" (format #f "  ~a" table))
     (format #f "  ~a" (if (or (not contents) (string-null? contents))
                         "empty"
                         (string-join
                          (remove string-null?
                                  (string-split contents #\newline)) ", "))))))

(define (installer-partition-details partition)
  "Return what a person picks @var{partition} by: size, filesystem, label.

Nothing here formats anything, so the filesystem is the fact that says \"this is
the one I made\"."
  (let* ((size (installer-disk-size-gib partition))
         (filesystem (or (installer-output
                          (list "lsblk" "-no" "FSTYPE" partition)) ""))
         (label (or (installer-output
                     (list "lsblk" "-no" "LABEL" partition)) "")))
    (string-append
     (format #f "~a  ~a GiB" partition size)
     (if (string-null? filesystem) "" (format #f "  ~a" filesystem))
     (if (string-null? label) "" (format #f "  ~a" (string-trim-right label))))))

(define (installer-target-disk? disk)
  "Return @code{#t} when @var{disk} is the disk the live system runs from.

Erasing it would take the installer with it, mid-write."
  (let ((mounted (installer-output (list "lsblk" "-no" "MOUNTPOINT" disk))))
    (if (and mounted (not (string-null? (string-trim mounted))))
      #t
      (let ((root-source (installer-output (list "findmnt" "-no" "SOURCE" "/"))))
        (and root-source
          (let ((root-disk (installer-output
                            (list "lsblk" "-dpno" "NAME" root-source))))
            (and root-disk (string=? root-disk disk))))))))

(define (installer-medium-partition? partition)
  "Return @code{#t} when @var{partition} belongs to the medium itself."
  (let ((mounted (installer-output (list "lsblk" "-no" "MOUNTPOINT" partition))))
    (if (and mounted (not (string-null? (string-trim mounted))))
      #t
      (let ((parent (installer-output (list "lsblk" "-no" "PKNAME" partition))))
        (and parent
          (not (string-null? parent))
          (installer-target-disk? (format #f "/dev/~a" parent)))))))

(define (installer-partition-summary)
  "Return what the layout says about the disk, for the summary and the record."
  (let ((layout (state-ref 'layout))
        (mode (state-ref 'mode)))
    (if (eq? layout 'existing)
      (format #f "/ on ~a, /boot on ~a~a"
              (state-ref 'root-part) (state-ref 'boot-part)
              (if (state-ref 'esp-part)
                (format #f ", ESP on ~a" (state-ref 'esp-part))
                ""))
      (string-append
       (if (installer-efi? mode)
         (format #f "ESP ~a, /boot ~a ext4, rest "
                 (installer-size-label (installer-esp-size))
                 (installer-size-label (installer-boot-size)))
         (format #f "/boot ~a ext4, rest "
                 (installer-size-label (installer-boot-size))))
       (if (eq? layout 'luks-btrfs) "LUKS2 + BTRFS" "BTRFS")))))

(define (installer-size-label mib)
  "Return @var{mib} as the summary counts it: whole GiB where it is one."
  (if (and (positive? mib) (zero? (remainder mib 1024)))
    (format #f "~a GiB" (quotient mib 1024))
    (format #f "~a MiB" mib)))

;; ===========================================
;; The questions
;; ===========================================

(define (installer-refresh-dialog-prose!)
  "Re-translate the title and the key line after the language answer.

The handle is made before the question is asked, so its two fixed lines are in
the medium's language; the answer is what they should be drawn in afterwards."
  (let ((dialog (installer-dialog)))
    (when dialog
      (set-dialog-backtitle! dialog (installer-G "Heks GNU/Linux installer"))
      (set-dialog-hline!
       dialog
       (installer-G "Tab = move   Enter = take it   Esc = leave")))))

(define (installer-read-ui-prefs-and-dialog)
  "Make the dialog handle and apply the answers a stopped install left."
  (let ((dialog (make-dialog
                 #:backtitle (installer-G "Heks GNU/Linux installer")
                 #:hline (installer-G
                          "Tab = move   Enter = take it   Esc = leave")
                 #:theme (and (file-exists? (installer-fact 'theme))
                           (installer-fact 'theme))
                 #:plain? 'auto)))
    (state-set! 'dialog dialog)
    (state-set! 'console-log? #t)
    (installer-read-ui-prefs)
    (installer-apply-accessibility)
    dialog))

(define (installer-ask-welcome)
  "Show what this is, what it will do, and what it cannot undo."
  (installer-message
   "Welcome"
   "Welcome to Heks GNU/Linux.

This medium puts the desktop on a disk of your choosing, and it carries
everything the install needs: the disk tools, the system it unpacks, and this
wizard.  Take your time, there is nothing here that hurries you.

This wizard asks for what it cannot know - the layout, the firmware, the disk or
the partitions, the network when the machine has none, the disk passphrase and
the swap file, the timezone, the language, the keyboard, the host name, the user
and its password, whether that account administers the machine, and root's
password - and defaults the rest, and then that disk holds one encrypted BTRFS
system with this desktop on it.  On a virtual machine it also asks whether to
install the guest tools the hypervisor wants.  The screen titles count them for
you.

The network is the only one you can skip: a cable, or a wireless
network and its password, because the steps below that fetch are fetched over
it.  That connection travels to the new system, so the machine is online the
first time it boots.

The disk is ERASED: everything on it goes.
The passphrase is asked once, at boot, by the initramfs.
The clock and the language are yours, not the medium's.
The account is the one the desktop was rendered for, renamed.
Root's password is replaced here: the image arrives with void-mklive's published
one, which is not a password on a machine you have installed.

After the disk is written it installs the two stores the desktop runs on - guix
and nix, a few gigabytes - and renders the desktop for your account.  That is the
one step the install cannot do offline: with no network the machine still
installs and boots, and heks-setup finishes the job when you are online.  With
one, it also upgrades the new system to what the repositories carry, so the first
boot is not spent downloading what already exists.

Moving around: Enter takes an answer, Tab and the arrow keys move between fields,
and Escape leaves the question.  Leaving before the last screen writes nothing -
the screen says so - and after it the disk is being written and the install stops
where it is."))

(define (installer-ask-accessibility)
  "Ask how the screens are drawn, before anything is installed."
  (let ((chosen (installer-checklist
                 "The screens"
                 "How should these screens be drawn?  Nothing here changes what is installed."
                 (list (list "plain" "Plain text: one line per question, no boxes"
                             (installer-on-off (state-ref 'plain-screens)))
                       (list "contrast" "High contrast: white ink on black"
                             (installer-on-off (state-ref 'contrast-screens)))))))
    (unless chosen (installer-cancel))
    (state-set! 'plain-screens (and (member "plain" chosen) #t))
    (state-set! 'contrast-screens (and (member "contrast" chosen) #t))
    (installer-apply-accessibility)))

(define (installer-ask-locale)
  "Ask which language the machine speaks, first, so every screen after it is drawn in it."
  (let* ((default (installer-fact 'language))
         (prompt
          (installer-G-format
           "The language the system speaks, as a locale name: a lowercase language, an \
underscore and a capitalised country.  $locale is what this desktop is built for.

It is written to /etc/locale.conf with .UTF-8 after it, which is what every program reads."
           (list (cons "$locale" default))))
         (candidates (installer-locale-candidates)))
    (let ((answer (if (pair? candidates)
                    (installer-pick-from-list
                     "The language" "Which language does this machine speak?"
                     "" default candidates)
                    (installer-input "The language" prompt
                                     #:default default))))
      (let loop ((answer answer))
        (if (and answer (string-match "^[a-z][a-z]_[A-Z][A-Z]$" answer))
          (begin
            (state-set! 'language answer)
            (installer-log-line (format #f "the language: ~a" answer))
            (setenv "LANG" (format #f "~a.UTF-8" answer))
            (setenv "LC_MESSAGES" (format #f "~a.UTF-8" answer))
            (setenv "LANGUAGE" (car (string-split answer #\_)))
            ;; Every screen after this one is drawn in the answer.
            (installer-setup-i18n!)
            (installer-refresh-dialog-prose!)
            answer)
          (begin
            (installer-message
             "The language"
             (installer-G-format
              "'$answer' is not a locale.

Two lowercase letters, an underscore and two capitals: nl_NL, en_US, de_DE,
pt_PT."
              (list (cons "$answer" answer))))
            (loop (installer-input "The language" prompt
                                   #:default default))))))))

(define (installer-locale-candidates)
  "Return every language the machine can speak, as @code{ll_CC}, sorted.

`locale -a' is the machine's own list and not a copy of one somebody has to
maintain: glibc-locales puts the prebuilt set in the archive and glibc prints it,
each name with its codeset after a dot.  Only the names that are a lowercase
language and a capitalised country are offered, because that is the shape the
answer is checked as - a codeset or a territory nobody names is not a row."
  (sort (delete-duplicates
         (filter-map
          (lambda (name)
            (let ((stripped (cond [(string-suffix? ".utf8" name)
                                   (string-drop-right name 5)]
                                  [(string-suffix? ".UTF-8" name)
                                   (string-drop-right name 6)]
                                  [else name])))
              (and (string-match "^[a-z][a-z]_[A-Z][A-Z]$" stripped) stripped)))
          (installer-lines (list "locale" "-a"))))
        string<?))

(define (installer-timezone-candidates)
  "Return every zone the database names, sorted.

The table is the database's own list: comments, then country, coordinates, the
zone name and the city.  Sorting it is what makes the menu an order a person can
read rather than the order a publisher wrote."
  (let ((path (format #f "~a/zone.tab" (installer-zoneinfo-dir))))
    (if (file-exists? path)
      (sort (delete-duplicates
             (filter-map
              (lambda (line)
                (let ((fields (string-split line #\tab)))
                  (and (>= (length fields) 3)
                    (not (string-prefix? "#" line))
                    (not (string-null? (third fields)))
                    (third fields))))
              (string-split (installer-read-file path) #\newline)))
            string<?)
      '())))

(define (installer-files-under dir)
  "Return every file under @var{dir}, recursively, and nothing when it is not there."
  (if (file-exists? dir)
    (append-map
     (lambda (name)
       (let ((path (format #f "~a/~a" dir name)))
         (if (eq? 'directory
                  (catch #t
                         (lambda () (stat:type (stat path)))
                         (lambda (key . args) 'unknown)))
           (installer-files-under path)
           (list path))))
     (scandir dir (lambda (name) (not (member name '("." ".."))))))
    '()))

(define (installer-keymap-candidates)
  "Return every layout kbd carries, by the name it is asked for, sorted.

The name is a file under the keymap tree, two or three directories down -
@file{i386/qwerty/us.map.gz}, @file{mac/...} - so the tree is walked and the
file's own name, without the suffix, is the answer."
  (sort (delete-duplicates
         (filter-map
          (lambda (path)
            (let* ((name (basename path))
                   (at (string-contains name ".map")))
              (and at (substring name 0 at))))
          (installer-files-under (installer-keymap-dir))))
        string<?))

(define (installer-pick-from-list label prompt filter default candidates)
  "Ask for one of @var{candidates}, narrowing the list with a filter.

The filter narrows what the menu shows, an empty filter shows everything, and a
filter that matches exactly one thing is the answer without a second question.
`search' is the menu's first row: it is not a candidate, and no zone, language or
keymap is named it."
  (let loop ((filter filter))
    (let* ((matches (if (string-null? filter)
                      candidates
                      (filter (lambda (candidate)
                                (not (eq? #f (string-contains-ci candidate filter))))
                              candidates)))
           (rows (length matches)))
      (cond
        [(zero? rows)
         (installer-message
          label
          (installer-G-format "Nothing here matches %s."
                              (list (cons "%s" filter))))
         (loop (installer-input label "Type part of a name to narrow the list."
                                #:default default))]
        [(= rows 1) (car matches)]
        [else
          (let* ((line (installer-G "%s (%s matches)"))
                 ;; The catalogue keeps two placeholders; the first is the
                 ;; question and the second the count, in that order.
                 (at (string-contains line "%s"))
                 (heading
                  (if at
                    (string-append
                     (substring line 0 at) prompt
                     (string-replace-substring
                      (substring line (+ at 2)) "%s" (number->string rows)))
                    (format #f "~a (~a matches)" prompt rows))))
            (let ((choice (installer-menu
                           label heading
                           (append (list (cons "search" "Narrow the list"))
                                   (map (lambda (candidate)
                                          (cons candidate candidate)) matches)))))
              (if (string=? choice "search")
                (loop (installer-input
                       label
                       "Type part of a name to narrow the list; an empty one keeps it whole."
                       #:default filter))
                choice)))]))))

(define (installer-ask-mode)
  "Ask which firmware this machine booted from."
  (let* ((default (state-ref 'default-mode))
         (other (if (eq? default 'uefi) 'mbr 'uefi))
         (choice (installer-menu
                  "Firmware"
                  (installer-G-format
                   "This machine booted from $default_mode.  The disk is laid out for \
the firmware it booted from."
                   (list (cons "$default_mode" (symbol->string default))))
                  (list (cons (symbol->string default)
                              (installer-mode-label default))
                        (cons (symbol->string other)
                              (installer-mode-label other)))
                  #:default (symbol->string default))))
    (state-set! 'mode (string->symbol choice))
    (installer-log-line (format #f "the firmware: ~a" choice))))

(define (installer-ask-layout)
  "Ask which shape the installed system has."
  (let ((choice (installer-menu
                 "The layout"
                 "What should the installed system look like?  The first two write a \
partition table of their own and erase everything on the disk you pick; the third mounts \
partitions you made yourself and writes nothing."
                 (map (lambda (layout)
                        (cons (symbol->string layout)
                              (installer-layout-label layout)))
                      (installer-layouts))
                 #:default (symbol->string (state-ref 'layout)))))
    (state-set! 'layout (string->symbol choice))
    (installer-log-line (format #f "the layout: ~a" choice))))

(define (installer-partition-candidates)
  "Return the partitions that carry a filesystem, by the name lsblk gives them.

Nothing here formats anything, so a partition with no filesystem is not a row:
the person made it for a filesystem and has not put one on it yet."
  (filter-map
   (lambda (line)
     (let ((fields (string-split line #\space)))
       (and (>= (length fields) 3)
         (not (string-null? (second fields)))
         (string=? (third fields) "part")
         (first fields))))
   (installer-lines (list "lsblk" "-rpno" "NAME,FSTYPE,TYPE"))))

(define (installer-ask-partitions)
  "Ask which partitions a person already made are /, /boot and the ESP."
  (let* ((partitions (installer-partition-candidates))
         (items (filter-map
                 (lambda (partition)
                   (if (installer-medium-partition? partition)
                     (begin
                       (installer-log-line
                        (format #f "refuse a partition this medium is using: ~a"
                                partition))
                       #f)
                     (cons partition (installer-partition-details partition))))
                 partitions)))
    (when (null? items)
      (installer-die
       "no formatted partition to install on: lay the disk out in a shell first
(cfdisk, fdisk, mkfs)"))
    (let ((root (installer-menu
                 "Which partition is /"
                 "The root filesystem: the partition you made for /, already formatted.  \
Nothing on these screens formats or erases it."
                 items)))
      (state-set! 'root-part root)
      (let ((boot (installer-menu
                   "Which partition is /boot"
                   (string-append
                    (installer-G
                     "The partition that holds the kernel and initramfs: it is mounted \
at /boot, inside the root you just chose.")
                    "\n\n" (installer-partition-details root))
                   items)))
        (state-set! 'boot-part boot))
      (when (installer-efi? (state-ref 'mode))
        (state-set! 'esp-part
                    (installer-menu
                     "Which partition is the ESP"
                     "The EFI System Partition: FAT32, and the firmware boots from it."
                     items)))
      (for-each (lambda (partition)
                  (when (and partition (not (installer-block-device? partition)))
                    (installer-die (format #f "~a is not a block device" partition))))
                (list (state-ref 'root-part) (state-ref 'boot-part)
                      (state-ref 'esp-part)))
      (when (string=? (state-ref 'root-part) (state-ref 'boot-part))
        (installer-die (format #f "~a cannot be both the root and /boot"
                               (state-ref 'root-part))))
      (when (and (state-ref 'esp-part)
              (or (string=? (state-ref 'esp-part) (state-ref 'root-part))
                (string=? (state-ref 'esp-part) (state-ref 'boot-part))))
        (installer-die (format #f "~a is already the root or /boot"
                               (state-ref 'esp-part))))
      (installer-log-line
       (format #f "the partitions: / on ~a, /boot on ~a~a"
               (state-ref 'root-part) (state-ref 'boot-part)
               (if (state-ref 'esp-part)
                 (format #f ", ESP on ~a" (state-ref 'esp-part))
                 ""))))))

(define (installer-ask-disk)
  "Ask which whole disk the install may erase."
  (let* ((disks (remove (lambda (disk)
                          (if (installer-target-disk? disk)
                            (begin
                              (installer-log-line
                               (format #f "refuse the disk this medium runs from: ~a"
                                       disk))
                              #t)
                            #f))
                        (installer-lines (list "lsblk" "-dpno" "NAME"))))
         (items (map (lambda (disk)
                       (cons (basename disk) (installer-disk-details disk)))
                     disks)))
    (when (null? items)
      (installer-die
       "no disk to install on: attach one, or free the one this medium runs from"))
    (let loop ()
      (let* ((choice (installer-menu
                      "Where should it live?"
                      "The whole disk is used: everything on it is erased.

Size, bus, model, table and contents are what the machine reports about each disk."
                      items))
             (disk (format #f "/dev/~a" choice))
             (size (installer-disk-size-gib disk)))
        (unless (installer-block-device? disk)
          (installer-die (format #f "~a is not a block device" disk)))
        (cond
          [(< size 8)
           (installer-message
            "Where should it live?"
            (installer-G-format
             "$disk is ${size_gib:-0} GiB.

The encrypted BTRFS layout needs at least 8 GiB before there is room for the
system, so this disk cannot hold it.  Choose another one."
             (list (cons "$disk" disk)
                   (cons "${size_gib:-0}" (number->string size)))))
           (loop)]
          [else
            (when (< size 20)
              (installer-message
               "Where should it live?"
               (installer-G-format
                "$disk is ${size_gib} GiB.

The system fits and little else will: the desktop's own packages are a few
gigabytes.  The install is not stopped, it is just going to be a small machine."
                (list (cons "$disk" disk)
                      (cons "${size_gib}" (number->string size))))))
            (state-set! 'disk disk)
            (installer-log-line (format #f "the target is ~a (~a GiB)" disk size))])))))

(define (installer-type-confirm disk)
  "Ask for the disk's own name in capitals, and ask again when it is mistyped.

A wrong answer is asked again rather than taken as a refusal: a wizard that
exits on a mistyped confirmation leaves the console to a shell prompt with
nothing written and nothing said."
  (let* ((wanted (basename disk))
         (details (installer-disk-details disk))
         (label (installer-G-format "Erase $wanted"
                                    (list (cons "$wanted" wanted)))))
    (let loop ()
      (let ((answer (installer-input
                     label
                     (installer-G-format
                      "$details

This ERASES $wanted and everything on it: the partition table, every filesystem and the \
data in them.  Type ERASE to continue."
                      (list (cons "$details" details)
                            (cons "$wanted" wanted)))
                     ;; The box names the disk it erases; the count is the
                     ;; target question's, which is the one it confirms.
                     #:step "Where should it live?")))
        (if (string=? answer "ERASE")
          #t
          (begin
            (installer-log-line
             (format #f "the confirmation was answered '~a': nothing is written, asking again"
                     answer))
            (installer-message
             label
             (installer-G-format
              "This screen needs ERASE, in capitals.  It was given:

    '$answer'

Nothing has been written: $wanted still holds everything it held.  Answer this
screen with the word, or leave it with Escape - leaving writes nothing."
              (list (cons "$answer" answer)
                    (cons "$wanted" wanted))))
            (loop)))))))

(define (installer-online?)
  "Return @code{#t} when this machine is on a network.

Three probes, and the order is the answer: NetworkManager first, because the
manager that made the connection knows it has one even on a network that drops
ICMP; then an HTTPS request to a resolver's own address, which no DNS failure and
no captive portal's redirect can turn into a false yes; `ping' last, for the
connection something else brought up.  A machine with none of the three programs
is given the benefit of the doubt: skipping the stores is not a thing to do to a
machine that could have fetched them."
  (or (and (command-on-path? "nmcli")
        (equal? (installer-output
                 (list "nmcli" "-t" "-f" "STATE" "general"))
                "connected"))
    (and (command-on-path? "curl")
      (zero? (car ((installer-capture)
                   (list "curl" "-fsS" "--max-time" "5" "-o" "/dev/null"
                         "https://1.1.1.1")))))
    (or (not (command-on-path? "ping"))
      (zero? (car ((installer-capture)
                   (list "ping" "-c1" "-W2" "1.1.1.1")))))))

(define (installer-net-interfaces)
  "Return the wired and wireless interfaces NetworkManager can see, as DEVICE TYPE."
  (filter-map
   (lambda (line)
     (let ((parts (string-split line #\:)))
       (and (= (length parts) 2)
         (not (string-null? (first parts)))
         (member (second parts) '("ethernet" "wifi"))
         (cons (first parts) (second parts)))))
   (installer-lines (list "nmcli" "-t" "-f" "DEVICE,TYPE" "device" "status"))))

(define (installer-interface-type device)
  "Return @var{device}'s type as NetworkManager spells it, or @code{#f}."
  (let ((entry (assoc device (installer-net-interfaces))))
    (and entry (cdr entry))))

(define (installer-wifi-networks device)
  "Return the networks @var{device} can hear, strongest first, one per line."
  (delete-duplicates
   (remove string-null?
           (installer-lines
            (list "nmcli" "-t" "-f" "SSID" "device" "wifi" "list"
                  "ifname" device)))))

(define (installer-wait-for-network)
  "Ask whether the machine is online ten times, one second apart."
  (let loop ((tries 10))
    (cond [(installer-online?) #t]
          [(zero? tries) #f]
          [else (sleep 1) (loop (- tries 1))])))

(define (installer-join-wifi device)
  "Pick a network on @var{device}, join it, and ask for its password when needed."
  (installer-forgive (list "rfkill" "unblock" "wifi"))
  (installer-forgive (list "nmcli" "device" "wifi" "rescan" "ifname" device))
  (let* ((networks (installer-wifi-networks device))
         (choice (if (pair? networks)
                   (installer-menu
                    "Wireless" "Which network?"
                    (append (map (lambda (ssid) (cons ssid ssid)) networks)
                            (list (cons "other" "A network this list does not show"))))
                   "other"))
         (ssid (if (string=? choice "other")
                 (installer-input "Wireless" "The network's name (SSID)." #:default "")
                 choice)))
    (unless (and ssid (not (string-null? ssid)))
      (installer-cancel))
    (if (zero? (installer-forgive
                (list "nmcli" "device" "wifi" "connect" ssid "ifname" device)))
      #t
      (let ((password (installer-secret
                       "Wireless"
                       (installer-G-format "Password for $ssid."
                                           (list (cons "$ssid" ssid))))))
        ;; shortcut: nmcli takes the pre-shared key as an argument, so it is in
        ;; `ps' for the second the join takes.  This medium has one account, and
        ;; the profile NetworkManager writes is 0600 in both systems; a booted
        ;; machine that grows other users wants `nmcli --ask' instead.
        (if (zero? (installer-forgive
                    (list "nmcli" "device" "wifi" "connect" ssid
                          "password" password "ifname" device)))
          #t
          (begin
            (installer-message
             "Wireless"
             (installer-G-format
              "Could not join $ssid.

Check the password and that the network is in range: the wizard tries again when
you pick a network."
              (list (cons "$ssid" ssid))))
            #f))))))

(define (installer-ask-network)
  "Bring a network up before the disk is written, when the machine has none."
  (if (installer-online?)
    (begin
      (installer-log-line "the machine is already on the network")
      (state-set! 'online? #t))
    (if (command-on-path? "nmcli")
      (let ((interfaces (installer-net-interfaces)))
        (if (null? interfaces)
          (begin
            (installer-message
             "The internet"
             "No wired and no wireless interface on this machine.

Everything except the desktop stores installs without a network.")
            (state-set! 'online? #f))
          (let loop ()
            (let* ((prompt
                    (installer-G
                     "Everything except the desktop stores installs without a network.  \
Bring one up first?

A wireless network asks for its name and password; a cable only has to be plugged in."))
                   (rows
                    (append
                     (map (lambda (entry)
                            (cons (car entry)
                                  (installer-G
                                   (format #f "~a (~a)" (car entry)
                                           (cdr entry)))))
                          interfaces)
                     (list (cons "skip"
                                 (installer-G "Carry on without a network")))))
                   (choice (dialog-menu
                            (installer-dialog)
                            (installer-screen! "The internet")
                            prompt rows
                            #:default "skip")))
              (cond
                [(or (not choice) (string=? choice "skip"))
                 (state-set! 'online? #f)]
                [(string=? (or (installer-interface-type choice) "") "wifi")
                 (if (and (installer-join-wifi choice)
                       (installer-wait-for-network))
                   (begin
                     (installer-log-line
                      (format #f "the network is up on ~a" choice))
                     (installer-message
                      "The internet"
                      "The machine is on the network.

The stores and the extras will be fetched during the install; the connection
travels to the new system as well, so the machine is online when it boots.")
                     (state-set! 'online? #t))
                   (loop))]
                [else
                  ;; The join is a DHCP handshake with no question in it: a
                  ;; lease takes seconds, and a lease that never comes takes
                  ;; the client its whole timeout.  The box says what the
                  ;; waiting is for instead of leaving the last question up.
                  (installer-info
                   (installer-G-format "Bringing $device up.  Waiting for an address."
                                       (list (cons "$device" choice))))
                  (installer-forgive (list "nmcli" "device" "connect" choice))
                  (if (installer-wait-for-network)
                    (begin
                      (installer-log-line
                       (format #f "the network is up on ~a" choice))
                      (state-set! 'online? #t))
                    (begin
                      (installer-message
                       "The internet"
                       (installer-G-format
                        "$choice has no address yet.

Check the cable, or pick the interface again - a wireless network is asked for
its name and its password.  Carrying on without a network is also an answer:
everything except the desktop stores installs offline."
                        (list (cons "$choice" choice))))
                      (loop)))])))))
      (begin
        (installer-message
         "The internet"
         "This medium carries no NetworkManager, so the wizard cannot bring a network up \
for you.

Everything except the desktop stores installs without one: carry on, or set it up
in a shell (ip link, dhcpcd) and the wizard will use it.")
        (state-set! 'online? #f)))))

(define (installer-ask-passphrase)
  "Ask twice for the passphrase that opens the container, and keep it in a file."
  (let loop ()
    (let ((first (installer-secret
                  "Encryption"
                  "Passphrase for the disk.  It is asked once, at boot, and typed there \
with a US keyboard: use letters and digits you can find blind.")))
      (if (< (string-length first) 8)
        (begin
          (installer-message "Encryption" "The passphrase is shorter than 8 characters.")
          (loop))
        (let ((second (installer-secret "Encryption"
                                        "The same passphrase again.")))
          (if (string=? first second)
            (let ((keyfile (or (installer-keyfile)
                             (format #f "/tmp/heks-key.~a" (getpid)))))
              ;; The state names the file before it is written: a write that
              ;; fails halfway leaves a partial passphrase, and the failure path
              ;; shreds the file the state names.
              (state-set! 'keyfile keyfile)
              (installer-write-secret-file keyfile first)
              (state-set! 'passphrase #f))
            (begin
              (installer-message "Encryption" "The two passphrases differ.")
              (loop))))))))

(define (installer-ask-swap)
  "Ask how large the swap file is, in GiB; zero is a real answer."
  (let loop ()
    (let ((answer (installer-input
                   "The swap file"
                   (format #f "The swap file the new system gets, in GiB.  0 is a \
machine with no swap.

It is /swap on the root filesystem and it starts at boot from fstab.  It is not \
configured for hibernation: resuming from a swap file needs the file's own offset on the \
kernel command line, and that offset changes the day the file is remade.")
                   #:default (number->string (state-ref 'swap)))))
      (if (and (string-match "^[0-9]+$" answer)
            (<= (string->number answer) 1024))
        (begin
          (state-set! 'swap (string->number answer))
          (installer-log-line (format #f "the swap file: ~a GiB" answer)))
        (begin
          (installer-message
           "The swap file"
           (installer-G-format
            "'$answer' is not a size.

Whole gibibytes, as digits: 4 is four, 0 is no swap at all."
            (list (cons "$answer" answer))))
          (loop))))))

(define (installer-keymap-exists? name)
  "Return @code{#t} when kbd carries the layout @var{name}.

The list the picker shows is the tree's own, so the check is the same list: a
layout in a directory this file has never heard of is still a layout the medium
carries."
  (or (file-exists? (format #f "~a/~a.map.gz" (installer-keymap-dir) name))
    (and (member name (installer-keymap-candidates)) #t)))

(define (installer-ask-timezone)
  "Ask which zone the clock keeps, from the database's own list."
  (let loop ((answer
              (if (file-exists?
                   (format #f "~a/zone.tab" (installer-zoneinfo-dir)))
                (installer-pick-from-list
                 "The clock" "Which zone is this machine in?" ""
                 (installer-fact 'timezone) (installer-timezone-candidates))
                (installer-input
                 "The clock" "Which zone is this machine in?"
                 #:default (installer-fact 'timezone)))))
    (if (and (string-match "^[A-Za-z][A-Za-z0-9_+-]*(/[A-Za-z0-9_+-]+)*$" answer)
          (file-exists? (format #f "~a/~a" (installer-zoneinfo-dir) answer)))
      (begin
        (state-set! 'timezone answer)
        (installer-log-line (format #f "the clock: ~a" answer)))
      (begin
        (installer-message
         "The clock"
         (installer-G-format
          "'$answer' is not a timezone.

The list is /usr/share/zoneinfo, and a name there is a continent and a city:
Europe/Amsterdam, America/Sao_Paulo, Asia/Tokyo - or UTC for a clock that never
moves."
          (list (cons "$answer" answer))))
        (loop (installer-input "The clock" "Which zone is this machine in?"
                               #:default (installer-fact 'timezone)))))))

(define (installer-ask-keymap)
  "Ask which layout this keyboard has, against the keymaps the medium carries."
  (let loop ((answer
              (if (and (file-exists? (installer-keymap-dir))
                    (pair? (installer-keymap-candidates)))
                (installer-pick-from-list
                 "The keyboard" "Which layout does this keyboard have?" ""
                 (installer-fact 'keymap) (installer-keymap-candidates))
                (installer-input
                 "The keyboard"
                 "The layout of this keyboard, as kbd names it: us, fr, de, es, pt-latin1."
                 #:default (installer-fact 'keymap)))))
    (if (and (string-match "^[a-z0-9][a-z0-9_-]*$" answer)
          (installer-keymap-exists? answer))
      (begin
        (state-set! 'keymap answer)
        (installer-log-line (format #f "the keyboard: ~a" answer)))
      (begin
        (installer-message
         "The keyboard"
         (installer-G-format
          "'$answer' is not a keymap.

The list is /usr/share/kbd/keymaps, and a name there is the layout's own:
us, fr, de, es, pt-latin1."
          (list (cons "$answer" answer))))
        (loop (installer-input
               "The keyboard"
               "The layout of this keyboard, as kbd names it: us, fr, de, es, pt-latin1."
               #:default (installer-fact 'keymap)))))))

(define (installer-ask-hostname)
  "Ask for the name the machine answers to."
  (let loop ((answer (installer-input
                      "Hostname"
                      "The name this machine answers to: letters, digits, dots and dashes."
                      #:default (state-ref 'hostname))))
    (if (and (string-match "^[A-Za-z0-9][A-Za-z0-9.-]*$" answer)
          (<= (string-length answer) 253))
      (state-set! 'hostname answer)
      (begin
        (installer-message
         "Hostname"
         (installer-G-format
          "'$answer' is not a hostname.

Letters, digits, dots and dashes, starting with a letter or a digit:
heks-linux, box, workstation.local."
          (list (cons "$answer" answer))))
        (loop (installer-input
               "Hostname"
               "The name this machine answers to: letters, digits, dots and dashes."
               #:default (state-ref 'hostname)))))))

(define (installer-ask-user)
  "Ask for the account's name, which the desktop is rendered for."
  (let loop ((answer (installer-input
                      "User"
                      "The account the desktop was rendered for: lowercase letters, \
digits, underscore and dash."
                      #:default (installer-fact 'placeholder))))
    (if (and (string-match "^[a-z_][a-z0-9_-]*$" answer)
          (<= (string-length answer) 32))
      (begin
        (state-set! 'user answer)
        (state-set! 'home (format #f "/home/~a" answer)))
      (begin
        (installer-message
         "User"
         (installer-G-format
          "'$answer' is not a user name.

Lowercase letters, digits, underscore and dash, starting with a letter or an
underscore, at most 32 characters: joe, joe_b, heks-1."
          (list (cons "$answer" answer))))
        (loop (installer-input
               "User"
               "The account the desktop was rendered for: lowercase letters, digits, \
underscore and dash."
               #:default (installer-fact 'placeholder)))))))

(define (installer-ask-userpass)
  "Ask for the account's password, twice."
  (let loop ()
    (let ((first (installer-secret
                  "User password"
                  (installer-G-format
                   "Password for $user_name."
                   (list (cons "$user_name" (state-ref 'user)))))))
      (if (string-null? first)
        (begin
          (installer-message "User password" "An empty password is not a password.")
          (loop))
        (let ((second (installer-secret "User password"
                                        "The same password again.")))
          (if (string=? first second)
            (state-set! 'userpass first)
            (begin
              (installer-message "User password" "The two passwords differ.")
              (loop))))))))

(define (installer-ask-identity)
  "Ask for the machine's name, the account's name and its password.

The three questions of one account and three steps of the wizard: each is a
screen of its own so the plan screen can send a person back to one of them - see
@code{installer-plan-rows}."
  (installer-ask-hostname)
  (installer-ask-user)
  (installer-ask-userpass))

(define (installer-ask-admin)
  "Ask whether the account administers the machine."
  (let ((choice (installer-menu
                 "Administration"
                 (installer-G-format
                  "Should $user_name administer this machine?

Yes is what a desktop's owner wants: sudo runs from the first login, and it asks
for $user_name's own password - the one typed a moment ago - every time.

No leaves root's password as the only way in.  Either way the account gets the
device groups its hardware needs, and either way nothing here is passwordless."
                  (list (cons "$user_name" (state-ref 'user))))
                 (list (cons "yes" "Yes: sudo, with the account password")
                       (cons "no" "No: only root changes the system"))
                 #:default "yes")))
    (state-set! 'admin (string=? choice "yes"))
    (installer-log-line
     (format #f "administration for ~a: ~a"
             (state-ref 'user) (if (state-ref 'admin) "yes" "no")))))

(define (installer-ask-rootpass)
  "Ask for root's own password, which the image's published one is not."
  (let loop ()
    (let ((first (installer-secret
                  "Root account"
                  "Password for root.  The desktop account administers this machine \
through sudo; this one is the way back in when that account cannot log in.

It is typed here rather than left as the image carries it: void-mklive sets root to the \
published password voidlinux, which is not a password at all on a machine anybody can \
reach a console of.")))
      (if (string-null? first)
        (begin
          (installer-message "Root account" "An empty password is not a password.")
          (loop))
        (let ((second (installer-secret "Root account"
                                        "The same password again.")))
          (if (string=? first second)
            (state-set! 'rootpass first)
            (begin
              (installer-message "Root account" "The two passwords differ.")
              (loop))))))))

(define (installer-ask-autologin)
  "Ask whether the machine starts its session without asking for a password.

The passphrase the initramfs asks for is the disk's; this is the login behind it,
and yes is a machine that comes up on its desktop with nothing to type.  The
answer travels as a file - @file{/etc/heks-linux/autologin} - because the table
greetd reads is `heks-setup''s to write: on this medium the installer finishes
the desktop itself, and on the Debian medium the same question is asked there."
  (let ((answer (installer-yes?
                 "The login"
                 (installer-G-format
                  "Should $user_name log in without a password?

Yes starts the desktop session by itself at boot: the machine comes up on its
session with nothing to type.  The disk's passphrase is asked once as it always
is, and another console is still a login prompt.

No keeps the prompt: the machine asks for $user_name's password, which is the
one typed a moment ago."
                  (list (cons "$user_name" (state-ref 'user)))))))
    (state-set! 'autologin answer)
    (installer-log-line
     (format #f "the login without a password: ~a" (if answer "yes" "no")))))

(define (installer-ask-extras)
  "Ask what else the new system should be ready with."
  (let ((chosen (installer-checklist
                 "A few last things"
                 "What else should the new system be ready with?

The first is the cheap one; the three below it pull from the network, and the
account's password is asked again by sudo while they run."
                 (installer-extras-checklist))))
    (state-set! 'extras (or chosen '()))))

(define (installer-dmi-text)
  "Return what this machine's firmware says about itself, lowercased."
  (string-downcase
   (string-join
    (filter-map (lambda (field)
                  (let ((path (format #f "~a/~a" (installer-dmi-dir) field)))
                    (and (file-exists? path)
                      (string-trim-both
                       (call-with-input-file path get-string-all)))))
                '("sys_vendor" "product_name" "board_vendor" "bios_vendor"))
    " ")))

(define (installer-virtual-machine-kind)
  "Return the hypervisor this machine runs under, or @code{#f}."
  (let ((text (installer-dmi-text)))
    (and (not (string-null? text))
      (any (lambda (row)
             (and (any (lambda (pattern)
                         (not (eq? #f (string-contains text pattern))))
                       (cdr row))
               (car row)))
           (or (installer-fact 'hypervisors) '())))))

(define (installer-virtual-machine-name kind)
  "Return @var{kind} as it is written where a person reads it, or @code{#f}."
  (and kind (assq-ref (or (installer-fact 'labels) '()) kind)))

(define (installer-guest-packages kind)
  "Return the guest packages @var{kind} wants, or @code{#f}."
  (and kind (assq-ref (or (installer-fact 'guest-packages) '()) kind)))

(define (installer-ask-guest)
  "Ask whether a guest wants its hypervisor's tools, on a machine that is one."
  (let* ((kind (installer-virtual-machine-kind))
         (name (installer-virtual-machine-name kind))
         (packages (installer-guest-packages kind)))
    (when kind
      (cond
        [(not packages)
         (installer-message
          "The virtual machine"
          (installer-G-format
           "This machine is a $name guest, and this tree knows no package
that makes it a better one.

The guest tools for this hypervisor are the vendor's own archive rather than a
package, so there is nothing here to install.  Everything else about the install
is the same."
           (list (cons "$name" name))))
         (state-set! 'guest #f)]
        [else
          (let ((choice (installer-menu
                         "The virtual machine"
                         (installer-G-format
                          "This machine is a $name guest.

The guest tools are what makes a guest comfortable: the clipboard and the
display size the host is told about, the clock kept in step with it, and a
shutdown the host can ask for.  The packages are $packages, installed after the
disk is written; without a network they are skipped, and:
    maak install-vm-guest
installs them later."
                          (list (cons "$name" name)
                                (cons "$packages" (string-join packages " "))))
                         (list (cons "yes" "Yes: install them")
                               (cons "no" "No: leave this machine bare"))
                         #:default "no")))
            (state-set! 'guest (string=? choice "yes"))
            (installer-log-line
             (format #f "this machine is a ~a guest: guest tools ~a"
                     name (if (state-ref 'guest) "yes" "no"))))]))))

(define (installer-plan-block)
  "Return the plan as the last two screens show it, one label and value per line."
  (let ((target (if (eq? (state-ref 'layout) 'existing)
                  (installer-partition-summary)
                  (installer-disk-details (state-ref 'disk)))))
    (string-append
     (format #f "~a ~a\n" (installer-G "Layout:")
             (installer-layout-label (state-ref 'layout)))
     (format #f "~a ~a\n" (installer-G "Firmware:") (state-ref 'mode))
     (format #f "~a ~a\n" (installer-G "Target:") target)
     (format #f "~a ~a GiB\n" (installer-G "Swap file:") (state-ref 'swap))
     (format #f "~a ~a\n" (installer-G "Hostname:") (state-ref 'hostname))
     (format #f "~a ~a\n" (installer-G "User:") (state-ref 'user)))))

(define (installer-plan-rows)
  "Return the answers the plan screen offers to change, as @code{(TAG LABEL ASK)}.

@var{LABEL} is the question's own title and the answer it holds now, and @var{ASK}
is the screen that changes it.  The plan screen is a menu of these, so changing
the clock is one choice and one question rather than the wizard asked again.

A question the plan does not have is not a row: the passphrase is one only when
the layout keeps one, and the guest tools only when a hypervisor named itself.
The passwords are shown as set and never as anything they are."
  (let* ((existing? (eq? (state-ref 'layout) 'existing))
         (guest (installer-virtual-machine-kind))
         (rows
          (list (list "language"
                      (format #f "~a ~a" (installer-G "Locale:")
                              (state-ref 'language))
                      installer-ask-locale)
                (list "firmware"
                      (format #f "~a ~a" (installer-G "Firmware:")
                              (state-ref 'mode))
                      installer-ask-mode)
                (list "layout"
                      (format #f "~a ~a" (installer-G "Layout:")
                              (installer-partition-summary))
                      ;; A layout that is a different shape of the disk is a
                      ;; different question after it: partitions of the person's
                      ;; own are asked for when the layout becomes `existing',
                      ;; and a disk when it stops being one and none was picked.
                      (lambda ()
                        (installer-ask-layout)
                        (cond
                          [(eq? (state-ref 'layout) 'existing)
                           (installer-ask-partitions)]
                          [(not (state-ref 'disk))
                           (installer-ask-disk)
                           (installer-type-confirm (state-ref 'disk))])))
                (list "target"
                      (format #f "~a ~a" (installer-G "Target:")
                              (if existing?
                                (state-ref 'root-part)
                                (installer-disk-details (state-ref 'disk))))
                      (if existing?
                        installer-ask-partitions
                        (lambda ()
                          (installer-ask-disk)
                          (installer-type-confirm (state-ref 'disk)))))
                (list "internet"
                      (format #f "~a: ~a" (installer-G "The internet")
                              (installer-G (if (state-ref 'online?)
                                             "connected"
                                             "not connected")))
                      installer-ask-network)
                (list "swap"
                      (format #f "~a ~a GiB" (installer-G "Swap file:")
                              (state-ref 'swap))
                      installer-ask-swap)
                (list "clock"
                      (format #f "~a ~a" (installer-G "Timezone:")
                              (state-ref 'timezone))
                      installer-ask-timezone)
                (list "keyboard"
                      (format #f "~a ~a" (installer-G "Keyboard:")
                              (state-ref 'keymap))
                      installer-ask-keymap)
                (list "hostname"
                      (format #f "~a ~a" (installer-G "Hostname:")
                              (state-ref 'hostname))
                      installer-ask-hostname)
                (list "user"
                      (format #f "~a ~a" (installer-G "User:")
                              (state-ref 'user))
                      installer-ask-user)
                (list "userpass"
                      (format #f "~a ~a" (installer-G "User password:")
                              (installer-G "set"))
                      installer-ask-userpass)
                (list "admin"
                      (format #f "~a ~a" (installer-G "Admin:")
                              (if (state-ref 'admin) "yes" "no"))
                      installer-ask-admin)
                (list "rootpass"
                      (format #f "~a ~a" (installer-G "Root password:")
                              (installer-G "set"))
                      installer-ask-rootpass)
                (list "autologin"
                      (format #f "~a ~a" (installer-G "Login without a password:")
                              (if (state-ref 'autologin) "yes" "no"))
                      installer-ask-autologin)
                (list "extras"
                      (format #f "~a ~a" (installer-G "Also:")
                              (if (pair? (state-ref 'extras))
                                (string-join (state-ref 'extras) ", ")
                                (installer-G "nothing else")))
                      installer-ask-extras)))
         (encryption
          (if (installer-layout-encrypted? (state-ref 'layout))
            (list (list "encryption"
                        (format #f "~a ~a" (installer-G "Encryption:")
                                (installer-G "on"))
                        installer-ask-passphrase))
            '()))
         (guest-row
          (if guest
            (list (list "guest"
                        (format #f "~a ~a" (installer-G "Guest tools:")
                                (installer-virtual-machine-name guest))
                        installer-ask-guest))
            '())))
    ;; The passphrase is asked after the network in `main', so it takes its row
    ;; in the same place here: the plan reads in the order the wizard asks.
    (append (list-head rows 5) encryption (list-tail rows 5) guest-row)))

(define (installer-ask-summary)
  "Show the plan, and answer @code{#t} when the disk should be written.

The screen is a menu of the answers and not a yes-or-no box: the row that writes
the disk is the first one, where the cursor starts; each of the rows after it is
one answer with what it holds now, and choosing one asks that question again and
returns here; the last row quits and writes nothing.

So a plan with one answer wrong costs one question and not the wizard again, and
what is on the screen before the disk is written is the plan as the answers are
now - which is also what the last screen shows when it is done."
  (let loop ()
    (let* ((network-note
            (if (state-ref 'online?)
              ""
              (string-append
               (installer-G
                "No network here: the install finishes without it, and the stores and the \
desktop are set up after the first boot, with heks-setup.")
               "\n")))
           (rows (installer-plan-rows))
           (text (string-append
                  (installer-G "Install with this plan?") "\n\n"
                  (if (eq? (state-ref 'layout) 'existing)
                    (string-append
                     (installer-G
                      "Nothing is formatted and nothing is erased: the partitions are yours.")
                     "\n")
                    (installer-G-format
                     "Everything on %s is destroyed.\n"
                     (list (cons "%s" (state-ref 'disk))
                           (cons "\\n" "\n"))))
                  (if (string-null? network-note)
                    ""
                    (format #f "\n~a" network-note))
                  "\n"
                  (installer-G
                   "Choose an answer below to change it; the first row writes the disk.")))
           (choice (dialog-menu (installer-dialog) (installer-screen! "The plan")
                                text
                                (append
                                 (list
                                  (cons "install"
                                        (installer-G
                                         "Write the disk: the plan above is what it gets")))
                                 (map (lambda (row)
                                        (cons (car row) (cadr row)))
                                      rows)
                                 (list (cons "quit"
                                             (installer-G "Quit: nothing is written"))))
                                #:default "install")))
      (cond
        [(or (not choice) (string=? choice "quit")) (installer-cancel)]
        [(string=? choice "install") #t]
        [else
          (let ((row (find (lambda (row) (string=? (car row) choice)) rows)))
            (when row ((caddr row)))
            (loop))]))))

;; ===========================================
;; Before the disk
;; ===========================================

(define (installer-bytes-label bytes)
  "Return @var{bytes} as a person reads it: GiB, MiB or bytes."
  (cond
    [(>= bytes 1073741824) (format #f "~,1f GiB" (/ bytes 1073741824.0))]
    [(>= bytes 1048576) (format #f "~,0f MiB" (/ bytes 1048576.0))]
    [else (format #f "~a bytes" bytes)]))

(define (installer-payload-unpacked-size)
  "Return how many bytes the payload takes once it is unpacked.

An xz payload says so in its own index, which is a seek rather than a read;
anything else - another compression, or none, which is what a tree-built medium
carries - is counted by its own length."
  (let ((payload (installer-fact 'payload)))
    (or (and (file-exists? payload) (command-on-path? "xz")
          (let ((listing (installer-output
                          (list "xz" "--robot" "--list" payload))))
            (and listing
              (let ((totals (find (lambda (line)
                                    (string-prefix? "totals" line))
                                  (string-split listing #\newline))))
                (and totals
                  (string->number
                   (list-ref (string-split totals #\tab) 4)))))))
      (and (file-exists? payload) (stat:size (stat payload)))
      0)))

(define (installer-required-payload-entries)
  "Return the paths a payload must hold for the install to go on."
  '("./etc" "./usr" "./boot" "./usr/local/bin/heks-setup"))

(define (installer-payload-check)
  "Check that the system this medium carries is readable and complete.

The failure this prevents is the worst shape a failure can have: a disk erased,
and then the system that was going to go on it turns out to be unreadable."
  (let ((payload (installer-fact 'payload)))
    (unless (file-exists? payload)
      (installer-die
       (format #f "the installed system is not on this medium (~a)" payload)))
    (let ((result ((installer-capture) (list "tar" "-tf" payload))))
      (unless (zero? (car result))
        (installer-die
         (format #f "the system on this medium cannot be read as a tarball
(~a): the medium is damaged - write it again." payload)))
      (let ((entries (remove string-null?
                             (string-split (cdr result) #\newline))))
        (for-each
         (lambda (needed)
           (unless (or (member needed entries)
                     (member (string-append needed "/") entries))
             (installer-die
              (format #f "the system on this medium has no ~a in it
The medium is incomplete: write it again." needed))))
         (installer-required-payload-entries))
        (installer-log-line
         (format #f "the payload reads: ~a, ~a files"
                 (installer-bytes-label (installer-payload-unpacked-size))
                 (length entries)))))))

(define (installer-target-check device)
  "Refuse a device something is using, and say which mountpoint was seen.

`wipefs' on a mounted device does not fail: it succeeds, and the kernel keeps
serving the mount from a table that is no longer on the disk."
  (let ((mounted (installer-output (list "lsblk" "-no" "MOUNTPOINT" device))))
    (when (and mounted (not (string-null? (string-trim mounted))))
      (let ((mountpoint (string-trim mounted)))
        (installer-die
         (format #f "~a is in use: something from it is mounted at ~a
Unmount it (umount -R ~a) in another console, then run
heks-install again.  Nothing on the disk has been written."
                 device mountpoint mountpoint)))))
  (let ((swaps (installer-lines (list "swapon" "--show=NAME" "--noheadings"))))
    (when (member device swaps)
      (installer-die
       (format #f "~a holds a swap partition that is in use
Turn it off (swapoff -a) in another console, then run heks-install again.
Nothing on the disk has been written." device))))
  (installer-log-line (format #f "nothing of ~a is mounted or in use" device)))

(define (installer-room-check device)
  "Refuse a target the payload and the swap file cannot fit on.

The number is the payload unpacked, plus the swap file, plus a gigabyte of room,
and it is compared against what the layout leaves for the root filesystem rather
than against the whole disk: an encrypted UEFI disk gives two gigabytes to the
ESP and /boot before the system gets a byte."
  (let* ((wanted (installer-payload-unpacked-size))
         (size-text (installer-output (list "lsblk" "-dbno" "SIZE" device)))
         (available (and size-text (string->number size-text))))
    (if available
      (let* ((free (if (eq? (state-ref 'layout) 'existing)
                     available
                     (- available
                        (if (installer-efi? (state-ref 'mode))
                          2147483648 1073741824))))
             (needed (+ wanted (* (or (state-ref 'swap) 0) 1073741824)
                        1073741824)))
        (when (< free needed)
          (installer-die
           (format #f "~a leaves ~a for the system
and this medium's is ~a unpacked.  The swap file alone is
~a GiB.  Use a bigger disk, a smaller swap file, or the unencrypted layout
- which gives /boot one gigabyte instead of two.  Nothing has been written."
                   (state-ref 'target-label)
                   (installer-bytes-label (max free 0))
                   (installer-bytes-label wanted)
                   (state-ref 'swap))))
        (installer-log-line
         (format #f "the room: ~a for ~a and ~a GiB"
                 (installer-bytes-label free)
                 (installer-bytes-label wanted)
                 (state-ref 'swap))))
      (installer-log-line
       (format #f "the size of ~a cannot be read: the room is not checked"
               device)))))

;; ===========================================
;; The files a booting machine needs, and the proofs of them
;; ===========================================

(define (installer-target-file path)
  "Return @var{path} inside the target mount."
  (format #f "~a/~a" (installer-target) path))

(define (installer-target-lines path)
  "Return the lines of @var{path} inside the target, or @code{'()}."
  (let ((text (installer-read-file (installer-target-file path))))
    (if text (string-split text #\newline) '())))

(define (installer-proof-check? description thunk)
  "Run one proof, say one line about it, and answer whether it held.

Nothing here writes: it reads the tree that is about to become the machine."
  (if (thunk)
    (begin
      (installer-log-line (format #f "  ok ~a" description))
      #t)
    (begin
      (installer-log-line (format #f "  MISSING: ~a" description))
      #f)))

(define (installer-has-kernel?)
  "Return @code{#t} when the target's /boot holds a kernel."
  (let ((boot (installer-target-file "boot")))
    (and (file-exists? boot)
      (pair? (remove string-null?
                     (filter (lambda (name)
                               (or (string-prefix? "vmlinuz" name)
                                 (string-prefix? "Image" name)))
                             (scandir boot)))))))

(define (installer-has-initramfs?)
  "Return @code{#t} when the target's /boot holds an initramfs."
  (let ((boot (installer-target-file "boot")))
    (and (file-exists? boot)
      (pair? (remove string-null?
                     (filter (lambda (name)
                               (or (string-prefix? "initramfs-" name)
                                 (string-prefix? "initrd" name)))
                             (scandir boot)))))))

(define (installer-menu-names-the-root?)
  "Return @code{#t} when the boot menu names the root UUID this install made."
  (let ((text (installer-read-file (installer-target-file "boot/grub/grub.cfg"))))
    (and text (state-ref 'root-uuid)
      (not (eq? #f (string-contains
                    text
                    (format #f "root=UUID=~a" (state-ref 'root-uuid))))))))

(define (installer-menu-names-the-container?)
  "Return @code{#t} when the boot menu names the container this install made."
  (if (eq? (state-ref 'layout) 'luks-btrfs)
    (let ((text (installer-read-file (installer-target-file "boot/grub/grub.cfg"))))
      (and text (state-ref 'luks-uuid)
        (not (eq? #f (string-contains
                      text
                      (format #f "rd.luks.uuid=~a" (state-ref 'luks-uuid)))))))
    #t))

(define (installer-symlink? path)
  "Return @code{#t} when @var{path} is a symbolic link."
  (catch 'system-error
         (lambda () (eq? 'symlink (stat:type (lstat path))))
         (lambda (key . args) #f)))

(define (installer-fstab-devices-exist?)
  "Return @code{#t} when fstab is there and every UUID it mounts is here."
  (and (file-exists? (installer-target-file "etc/fstab"))
    (every (lambda (line)
             (let ((match (string-match "^UUID=([^[:space:]]*).*" line)))
               (or (not match)
                 (zero? (installer-run-command
                         (list "blkid" "-U" (match:substring match 1)))))))
           (installer-target-lines "etc/fstab"))))

(define (installer-account-name)
  "Return the account's name, by the id the target's own database gave it."
  (let ((id (state-ref 'user-id)))
    (and id
      (any (lambda (line)
             (let ((fields (string-split line #\:)))
               (and (>= (length fields) 3)
                 (string=? (list-ref fields 2) (number->string id))
                 (car fields))))
           (installer-target-lines "etc/passwd")))))

(define (installer-account-has-a-home?)
  "Return @code{#t} when the account's passwd row names a home and a shell."
  (let ((id (state-ref 'user-id)))
    (and id
      (any (lambda (line)
             (let ((fields (string-split line #\:)))
               (and (>= (length fields) 7)
                 (string=? (list-ref fields 2) (number->string id))
                 (not (string-null? (list-ref fields 5)))
                 (not (string-null? (list-ref fields 6))))))
           (installer-target-lines "etc/passwd")))))

(define (installer-account-has-a-password?)
  "Return @code{#t} when shadow gives the account a password a prompt opens.

An empty second field, or one starting with @code{!} or @code{*}, is an account
no password opens - and that is the account the install was just given a
password for."
  (let ((name (installer-account-name)))
    (and name
      (any (lambda (line)
             (let ((fields (string-split line #\:)))
               (and (>= (length fields) 2)
                 (string=? (car fields) name)
                 (not (string-null? (second fields)))
                 (not (memv (string-ref (second fields) 0)
                            '(#\! #\*))))))
           (installer-target-lines "etc/shadow")))))

(define (installer-account-in-wheel?)
  "Return @code{#t} when the account is a member of the wheel group."
  (let ((name (installer-account-name)))
    (and name
      (any (lambda (line)
             (let ((fields (string-split line #\:)))
               (and (>= (length fields) 4)
                 (string=? (car fields) "wheel")
                 (member name (string-split (list-ref fields 3) #\,)))))
           (installer-target-lines "etc/group")))))

(define (installer-wheel-rule-is-what-was-answered?)
  "Return @code{#t} when the sudo rule matches the administration answer."
  (let ((rule (installer-target-file "etc/sudoers.d/10-heks-wheel")))
    (if (state-ref 'admin)
      (and (file-exists? rule)
        (positive? (stat:size (stat rule)))
        (installer-account-in-wheel?))
      (and (not (file-exists? rule))
        (not (installer-account-in-wheel?))))))

(define (installer-swap-file-is-there?)
  "Return @code{#t} when a machine that asked for swap has its swap file."
  (or (<= (or (state-ref 'swap) 0) 0)
    (let ((swap (installer-target-file "swap")))
      (and (file-exists? swap) (positive? (stat:size (stat swap)))))))

(define (installer-file-is-set? path)
  "Return @code{#t} when @var{path} inside the target exists and holds something."
  (let ((file (installer-target-file path)))
    (and (file-exists? file) (positive? (stat:size (stat file))))))

(define (installer-proof-checks)
  "Return the proof, as @code{(DESCRIPTION . THUNK)} pairs.

Every row is a way an install has finished and left a machine that could not be
used: no kernel the boot menu names, a menu that names a root UUID nothing has,
an fstab whose devices are not on the disk, an account whose password was never
written, and a sudo rule missing for an account that was told it administers the
machine."
  (list (cons "a kernel in /boot" installer-has-kernel?)
        (cons "an initramfs in /boot" installer-has-initramfs?)
        (cons "a boot menu naming the root it made" installer-menu-names-the-root?)
        (cons "a boot menu naming the container it made"
              installer-menu-names-the-container?)
        (cons "an fstab whose devices are on the disk"
              installer-fstab-devices-exist?)
        (cons (format #f "the account ~a, with a home and a shell"
                      (state-ref 'user))
              installer-account-has-a-home?)
        (cons "a password on that account" installer-account-has-a-password?)
        (cons "the sudo rule the administration answer asked for"
              installer-wheel-rule-is-what-was-answered?)
        (cons "the swap file fstab mounts" installer-swap-file-is-there?)
        (cons "the host name" (lambda () (installer-file-is-set? "etc/hostname")))
        (cons "the clock"
              (lambda ()
                (let ((clock (installer-target-file "etc/localtime")))
                  (or (installer-symlink? clock) (file-exists? clock)))))

        (cons "the language"
              (lambda () (installer-file-is-set? "etc/locale.conf")))
        (cons (format #f "the desktop answers, in the account's home")
              (lambda ()
                (file-exists?
                 (installer-target-file
                  (format #f "~a/.config/heks-linux/local-settings.scm"
                          (state-ref 'home))))))))

;; ===========================================
;; The phases
;; ===========================================

(define (installer-start-log-window)
  "Draw the record in a box that follows it, when the medium has dialog."
  (let ((dialog (state-ref 'dialog)))
    (when (and dialog (not (dialog-plain? dialog)))
      (let ((pid (dialog-tail dialog "Installing Heks GNU/Linux"
                              (installer-log))))
        (when pid
          (state-set! 'log-window pid)
          (state-set! 'console-log? #f))))))

(define (installer-log-meta)
  "Say what is being installed, in the words the answers use."
  (installer-log-line
   (format #f "Heks GNU/Linux ~a (~a): heks-install"
           (installer-fact 'version) (installer-fact 'arch)))
  (installer-log-line
   (format #f "installing: ~a on ~a"
           (state-ref 'layout) (installer-partition-summary)))
  (installer-log-line (format #f "  firmware: ~a" (state-ref 'mode)))
  (installer-log-line (format #f "  hostname: ~a" (state-ref 'hostname)))
  (installer-log-line (format #f "  clock: ~a" (state-ref 'timezone)))
  (installer-log-line (format #f "  language: ~a" (state-ref 'language)))
  (installer-log-line (format #f "  keyboard: ~a" (state-ref 'keymap)))
  (installer-log-line (format #f "  user: ~a" (state-ref 'user)))
  (installer-log-line (format #f "  also: ~a"
                              (if (pair? (state-ref 'extras))
                                (string-join (state-ref 'extras) " ")
                                "nothing else")))
  (installer-log-line (format #f "  swap file: ~a GiB" (state-ref 'swap))))

(define (installer-name-partitions!)
  "Name the partitions a whole-disk layout makes, and the target to report."
  (unless (eq? (state-ref 'layout) 'existing)
    (let ((disk (state-ref 'disk))
          (mode (state-ref 'mode)))
      (if (installer-efi? mode)
        (begin
          (state-set! 'esp-part (installer-partition-device disk 1 mode))
          (state-set! 'boot-part (installer-partition-device disk 2 mode))
          (state-set! 'root-part (installer-partition-device disk 3 mode)))
        (begin
          (state-set! 'boot-part (installer-partition-device disk 1 mode))
          (state-set! 'root-part (installer-partition-device disk 2 mode))
          (state-set! 'esp-part #f)))))
  (state-set! 'target-label
              (if (eq? (state-ref 'layout) 'existing)
                (state-ref 'root-part)
                (state-ref 'disk))))

(define (installer-layout-commands)
  "Return the commands the chosen layout runs, as argument vectors."
  (if (eq? (state-ref 'layout) 'existing)
    (installer-existing-mount-commands
     (state-ref 'mode)
     #:root-part (state-ref 'root-part)
     #:boot-part (state-ref 'boot-part)
     #:esp-part (or (state-ref 'esp-part) "")
     #:target (installer-target))
    (installer-mount-commands
     (state-ref 'mode)
     #:encrypted? (installer-layout-encrypted? (state-ref 'layout))
     #:disk (state-ref 'disk)
     #:target (installer-target)
     #:keyfile (state-ref 'keyfile)
     #:pbkdf-memory (state-ref 'pbkdf-memory))))

(define (installer-payload-phase)
  "Phase: the system this medium carries is readable and complete."
  (installer-payload-check))

(define (installer-target-phase)
  "Phase: the target is not in use, and it is big enough."
  (installer-forgive (list "swapoff" "-a"))
  (if (eq? (state-ref 'layout) 'existing)
    (begin
      (installer-target-check (state-ref 'root-part))
      (installer-room-check (state-ref 'root-part)))
    (begin
      (installer-target-check (state-ref 'disk))
      (installer-room-check (state-ref 'disk))))
  (installer-log-line
   (format #f "the target: ~a"
           (installer-disk-details (state-ref 'root-part)))))

(define (installer-disk-phase)
  "Phase: the partition table, the container and the subvolumes."
  (for-each
   (lambda (argv)
     (when (and (equal? (car argv) "cryptsetup")
             (member "luksFormat" argv))
       (installer-log-line
        "  .. creating the encrypted volume (argon2id, a few seconds)"))
     (when (equal? (car argv) "mkfs.btrfs")
       (installer-log-line "  .. making the filesystem"))
     (installer-run! argv))
   (installer-layout-commands))
  ;; From here the target is a mounted tree, and a failure has something to put
  ;; back.
  (state-set! 'disk-ready #t))

(define (installer-system-phase)
  "Phase: unpack the system this medium carries."
  (installer-log-line
   "  .. unpacking the installed system (a few minutes)")
  (installer-run!
   (list "tar" "-xpf" (installer-fact 'payload) "-C" (installer-target)))
  (installer-log-line "  ok the installed system is unpacked"))

(define (installer-collect-uuids!)
  "Read the identifiers the disk reports, and remember them."
  (let* ((layout (state-ref 'layout))
         (mode (state-ref 'mode))
         (root-part (state-ref 'root-part))
         (boot-part (state-ref 'boot-part))
         (esp-part (state-ref 'esp-part))
         (luks-uuid (and (eq? layout 'luks-btrfs)
                      (installer-output
                       (list "cryptsetup" "luksUUID" root-part))))
         (root-source (if (eq? layout 'luks-btrfs)
                        "/dev/mapper/cryptroot"
                        root-part))
         (root-uuid (installer-output
                     (list "blkid" "-s" "UUID" "-o" "value" root-source)))
         (boot-uuid (installer-output
                     (list "blkid" "-s" "UUID" "-o" "value" boot-part)))
         (root-fs (installer-output
                   (list "blkid" "-s" "TYPE" "-o" "value" root-source)))
         (boot-fs (installer-output
                   (list "blkid" "-s" "TYPE" "-o" "value" boot-part)))
         (esp-uuid (and (installer-efi? mode)
                     esp-part
                     (installer-output
                      (list "blkid" "-s" "UUID" "-o" "value" esp-part)))))
    (when (or (not root-uuid) (not boot-uuid))
      (installer-die "the partitions did not report their identifiers"))
    (state-set! 'luks-uuid luks-uuid)
    (state-set! 'root-source root-source)
    (state-set! 'root-uuid root-uuid)
    (state-set! 'boot-uuid boot-uuid)
    (state-set! 'root-fs root-fs)
    (state-set! 'boot-fs boot-fs)
    (state-set! 'esp-uuid esp-uuid)))

(define (installer-write-fstab)
  "Write @file{/etc/fstab} for the layout this install wrote."
  (if (eq? (state-ref 'layout) 'existing)
    (let ((root-fs (state-ref 'root-fs))
          (root-uuid (state-ref 'root-uuid))
          (boot-uuid (state-ref 'boot-uuid))
          (boot-fs (state-ref 'boot-fs))
          (esp-uuid (state-ref 'esp-uuid)))
      (installer-write-file
       (installer-target-file "etc/fstab")
       (string-append
        "# /etc/fstab -- written by heks-install\n"
        (if (string=? root-fs "btrfs")
          (format #f "UUID=~a  /  btrfs  compress=zstd,noatime  0 1\n"
                  root-uuid)
          (format #f "UUID=~a  /  ~a  defaults  0 1\n" root-uuid root-fs))
        (format #f "UUID=~a  /boot  ~a  defaults,nodev,nosuid,noexec  0 2\n"
                boot-uuid boot-fs)
        (if (installer-efi? (state-ref 'mode))
          (format #f "UUID=~a  /boot/efi  vfat  umask=0077,nodev,nosuid,noexec  0 2\n"
                  esp-uuid)
          "")))
      ;; The daily snapshots are of the subvolume layout this wizard makes, and
      ;; this is not it: a service that fails at every boot is worse than one
      ;; that is off.
      (let ((snapshot (installer-target-file
                       "etc/runit/runsvdir/default/heks-snapshot")))
        (when (file-exists? snapshot)
          (delete-file snapshot)
          (installer-log-line
           "the root is yours, not the subvolume layout: the daily snapshots are off"))))
    (installer-write-file
     (installer-target-file "etc/fstab")
     (installer-fstab (state-ref 'mode)
                      (list (cons 'root (state-ref 'root-uuid))
                            (cons 'boot (state-ref 'boot-uuid))
                            (cons 'esp (state-ref 'esp-uuid)))))))

(define (installer-write-swap)
  "Make the swap file and the fstab row that starts it at boot."
  (for-each installer-run!
            (installer-swap-commands (installer-target)
                                     #:size (state-ref 'swap)))
  (when (> (or (state-ref 'swap) 0) 0)
    (installer-log-line
     (format #f "  .. making a ~a GiB swap file on /" (state-ref 'swap)))
    (installer-append-file (installer-target-file "etc/fstab")
                           (installer-swap-lines))
    (installer-log-line
     "  ok the swap file is made, and fstab starts it at boot")))

(define (installer-write-grub)
  "Write the kernel command line and the boot menu's defaults."
  (let ((cmdline
         (case (state-ref 'layout)
           [(luks-btrfs)
            (installer-grub-cmdline #:luks (state-ref 'luks-uuid)
                                    #:root (state-ref 'root-uuid))]
           [(btrfs)
            (installer-grub-cmdline #:encrypted? #f
                                    #:root (state-ref 'root-uuid))]
           [else
             (installer-grub-cmdline #:encrypted? #f
                                     #:root (state-ref 'root-uuid)
                                     #:subvol? #f)])))
    (state-set! 'cmdline cmdline)
    (installer-mkdir-p (installer-target-file "etc/default"))
    (installer-mkdir-p (installer-target-file "etc/grub.d"))
    (installer-write-file
     (installer-target-file "etc/default/grub")
     (string-replace-substring (installer-fact 'grub-defaults)
                               "@CMDLINE@" cmdline))))

(define (installer-write-clock-and-language)
  "Write the clock, the language and the console's layout the person answered."
  (let ((hostname (state-ref 'hostname))
        (timezone (state-ref 'timezone))
        (language (state-ref 'language))
        (keymap (state-ref 'keymap)))
    (installer-write-file (installer-target-file "etc/hostname")
                          (string-append hostname "\n"))
    (installer-write-file
     (installer-target-file "etc/hosts")
     (format #f "127.0.0.1  localhost\n::1  localhost\n127.0.1.1  ~a\n"
             hostname))
    (installer-symlink (format #f "/usr/share/zoneinfo/~a" timezone)
                       (installer-target-file "etc/localtime"))
    (installer-write-file (installer-target-file "etc/locale.conf")
                          (format #f "LANG=~a.UTF-8\n" language))
    ;; Void reads the console's layout from KEYMAP in /etc/rc.conf.  A payload
    ;; that ever carries one keeps the rest of it and has the line replaced
    ;; rather than doubled.
    (let ((rc-conf (installer-target-file "etc/rc.conf")))
      (let ((text (installer-read-file rc-conf)))
        (if (and text (not (eq? #f (string-contains text "KEYMAP="))))
          (let* ((lines (map (lambda (line)
                               (if (string-prefix? "KEYMAP=" line)
                                 (format #f "KEYMAP=~a" keymap)
                                 line))
                             (string-split text #\newline)))
                 (joined (string-join lines "\n")))
            (installer-write-file rc-conf joined))
          (installer-append-file
           rc-conf
           (string-append
            (if (or (not text) (string-null? text))
              "# /etc/rc.conf -- written by heks-install\n"
              "")
            (format #f "KEYMAP=~a\n" keymap))))))
    (installer-log-line
     (format #f "the clock is ~a, the language is ~a, the keyboard is ~a"
             timezone language keymap))))

(define (installer-files-phase)
  "Phase: the files the installed system boots with."
  (installer-collect-uuids!)
  (installer-write-fstab)
  (installer-write-swap)
  (installer-write-grub)
  (let ((custom (installer-target-file "etc/grub.d/40_custom")))
    (if (file-exists? custom)
      (chmod custom #o755)
      (installer-log-line
       "no /etc/grub.d/40_custom on this payload: the menu has the entries grub-mkconfig \
generates")))
  (let* ((path (installer-fact 'grub-theme-path))
         (theme (and path
                  (installer-target-file
                   (if (string-prefix? "/" path) (substring path 1) path)))))
    (if (and theme (file-exists? theme))
      (installer-log-line
       "the boot menu is themed: green ink, the rain, and the keys under it")
      (installer-log-line
       "no boot theme on this payload: the menu falls back to the text one")))
  (installer-mkdir-p (installer-target-file "etc/dracut.conf.d"))
  (installer-write-file
   (installer-target-file "etc/dracut.conf.d/10-crypt.conf")
   (installer-dracut-conf
    #:encrypted? (eq? (state-ref 'layout) 'luks-btrfs)))
  (installer-write-clock-and-language)
  (installer-log-line
   "fstab, the kernel command line and the initramfs are written"))

(define (installer-bind-pseudo-filesystems)
  "Bind the host's /proc, /sys, /dev and /run into the target."
  (for-each
   (lambda (tree)
     (installer-forgive
      (list "mount" "--rbind" (format #f "/~a" tree)
            (format #f "~a/~a" (installer-target) tree))))
   '("proc" "sys" "dev" "run"))
  (installer-mkdir-p (installer-target-file "sys/firmware/efi/efivars"))
  (installer-forgive
   (list "mount" "-t" "efivarfs" "none"
         (installer-target-file "sys/firmware/efi/efivars"))))

(define (installer-copy-resolver)
  "Give the new system a resolver of its own, or a public one when offline."
  (let ((resolver "/etc/resolv.conf"))
    (if (and (file-exists? resolver) (positive? (stat:size (stat resolver))))
      (installer-write-file-mode
       (installer-target-file "etc/resolv.conf")
       (call-with-input-file resolver get-string-all)
       #o644)
      (begin
        (installer-write-file (installer-target-file "etc/resolv.conf")
                              "nameserver 1.1.1.1\nnameserver 9.9.9.9\n")
        (installer-log-line
         "the medium has no resolver: the new system carries a public one")))))

(define (installer-copy-connections)
  "Copy the NetworkManager connections the medium saved into the new system."
  (installer-mkdir-p
   (installer-target-file "etc/NetworkManager/system-connections"))
  (chmod (installer-target-file "etc/NetworkManager/system-connections") #o700)
  (let ((copied 0))
    (for-each
     (lambda (directory)
       (when (file-exists? directory)
         (for-each
          (lambda (name)
            (let ((profile (format #f "~a/~a" directory name)))
              (when (and (file-exists? profile)
                      (string-suffix? ".nmconnection" name))
                (catch #t
                       (lambda ()
                         (installer-write-file-mode
                          (installer-target-file
                           (format #f "etc/NetworkManager/system-connections/~a"
                                   name))
                          (call-with-input-file profile get-string-all)
                          #o600)
                         (set! copied (+ copied 1)))
                       (lambda (key . args)
                         (installer-log-line
                          (format #f "could not copy ~a: the new system will ask for \
that network again"
                                  profile)))))))
          (scandir directory))))
     (or (state-ref 'nm-profile-dirs)
       '("/etc/NetworkManager/system-connections"
         "/run/NetworkManager/system-connections")))
    (if (> copied 0)
      (installer-log-line
       (format #f "~a network connection(s) travel to the new system" copied))
      (installer-log-line
       "the medium saved no connection: the new system starts on its own defaults"))))

(define (installer-enable-service name)
  "Point the runlevel at @file{/etc/sv/NAME} when the payload carries it."
  (let ((run (installer-target-file (format #f "etc/sv/~a/run" name))))
    (if (and (file-exists? run) (access? run X_OK))
      (begin
        (installer-mkdir-p
         (installer-target-file "etc/runit/runsvdir/default"))
        (installer-symlink (format #f "/etc/sv/~a" name)
                           (installer-target-file
                            (format #f "etc/runit/runsvdir/default/~a" name)))
        (installer-log-line (format #f "~a starts at boot" name)))
      (installer-log-line
       (format #f "the payload carries no ~a service: the new system has none"
               name)))))

(define (installer-boot-disk)
  "Return the disk the root partition sits on, or @code{#f} when nothing names it.

A whole-disk layout names the disk in its answer; a layout built from partitions
somebody made named only the partitions, and the disk is the root partition's
parent - the one the BIOS boot code goes on and the one the firmware's entry
points at."
  (or (state-ref 'disk)
    (let ((parent (installer-output
                   (list "lsblk" "-no" "PKNAME" (state-ref 'root-part)))))
      (and parent
        (not (string-null? parent))
        (format #f "/dev/~a" parent)))))

(define (installer-write-efi-loader)
  "Install GRUB into the ESP and rebuild the firmware's entries."
  (let ((target (installer-target)))
    (installer-forgive
     (append (list "chroot" target)
             (installer-grub-install-command (state-ref 'mode) "")))
    (installer-forgive
     (list "chroot" target "grub-install" "--target=x86_64-efi"
           "--efi-directory=/boot/efi" "--removable"))
    (let ((named (installer-target-file
                  (format #f "boot/efi/EFI/~a/grubx64.efi"
                          (installer-bootloader-id))))
          (fallback (installer-target-file "boot/efi/EFI/BOOT/BOOTX64.EFI")))
      (let ((loader (cond [(file-exists? named)
                           (format #f "EFI/~a/grubx64.efi"
                                   (installer-bootloader-id))]
                          [(file-exists? fallback) "EFI/BOOT/BOOTX64.EFI"]
                          [else #f])))
        (unless loader
          (installer-die
           "no EFI loader is on the ESP: this disk would not boot (the lines above say why)"))
        (installer-log-line (format #f "the EFI loader is at ~a on the ESP" loader))
        (let ((entry (if (string=? loader "EFI/BOOT/BOOTX64.EFI")
                       "\\EFI\\BOOT\\BOOTX64.EFI"
                       (format #f "\\EFI\\~a\\grubx64.efi"
                               (installer-bootloader-id)))))
          (if (installer-output (list "chroot" target "efibootmgr"))
            (begin
              (for-each
               (lambda (line)
                 (let ((words (string-split line #\space)))
                   (when (and (>= (length words) 2)
                           (string=? (second words)
                                     (installer-bootloader-id)))
                     (let ((number (string-drop (first words) 4)))
                       (installer-forgive
                        (list "chroot" target "efibootmgr" "-b" number "-B"))))))
               (installer-target-lines-from
                (installer-output (list "chroot" target "efibootmgr"))))
              (let ((boot-disk (installer-boot-disk)))
                (installer-forgive
                 (if boot-disk
                   (list "chroot" target "efibootmgr" "-c" "-d" boot-disk
                         "-p" "1" "-L" (installer-bootloader-id) "-l" entry)
                   (list "chroot" target "efibootmgr" "-c"
                         "-L" (installer-bootloader-id) "-l" entry))))
              (installer-log-line
               (installer-output (list "chroot" target "efibootmgr" "-v"))))
            (installer-log-line
             "the firmware variables cannot be read here: this disk boots through \
EFI/BOOT")))))))

(define (installer-target-lines-from text)
  "Return @var{text} as lines, or @code{'()} when it is @code{#f}."
  (if text (remove string-null? (string-split text #\newline)) '()))

(define (installer-write-bios-loader)
  "Write GRUB's first stage into the disk's own boot sector."
  (let ((boot-disk (installer-boot-disk)))
    (unless boot-disk
      (installer-die
       "the BIOS boot code needs the disk the root partition is on: nothing names it"))
    (installer-log-line (format #f "the BIOS boot code goes on ~a" boot-disk))
    (when (string=? (or (installer-output
                         (list "lsblk" "-dno" "PTTYPE" boot-disk)) "")
                    "gpt")
      (installer-log-line
       "this disk is GPT: a BIOS boot from it needs a BIOS boot partition,")
      (installer-log-line
       "which this wizard makes for no layout - use the firmware other mode, or an msdos \
table"))
    (installer-run!
     (list "chroot" (installer-target) "grub-install" "--target=i386-pc"
           boot-disk))
    (unless (file-exists? (installer-target-file "boot/grub/i386-pc/core.img"))
      (installer-die
       "the boot sector is written but its core image is not: this disk would not boot"))
    (installer-log-line "the boot sector and its core image are written")))

(define (installer-bootloader-phase)
  "Phase: the boot loader, the menu and the initramfs."
  (let ((target (installer-target)))
    (installer-bind-pseudo-filesystems)
    (installer-copy-resolver)
    (installer-copy-connections)
    (installer-enable-service "NetworkManager")
    (installer-enable-service "bluetoothd")
    (if (installer-efi? (state-ref 'mode))
      (installer-write-efi-loader)
      (installer-write-bios-loader))
    (installer-run!
     (list "chroot" target "grub-mkconfig" "-o" "/boot/grub/grub.cfg"))
    (installer-log-line "  ok building the boot menu")
    (installer-run!
     (list "chroot" target "xbps-reconfigure" "-fa"))
    (installer-log-line "  ok building the initramfs (the slow one)")
    (installer-log-line
     "the boot loader and the initramfs are built for this disk")))

(define (installer-capture-input argv input)
  "Run @var{argv} with @var{input} on its standard input, and stop on failure."
  (let ((result ((installer-capture) argv #:input input)))
    (unless (zero? (car result))
      (installer-die (format #f "~a failed" (command-line-text argv))))))

(define (installer-user-phase)
  "Phase: the account, its password, its right and the desktop's answers."
  (let* ((target (installer-target))
         (placeholder (installer-fact 'placeholder))
         (user (state-ref 'user))
         (home (state-ref 'home)))
    (unless (string=? user placeholder)
      (installer-run! (list "chroot" target "usermod" "-l" user placeholder))
      (installer-run!
       (list "chroot" target "groupmod" "-n" user placeholder))
      (installer-run!
       (list "chroot" target "usermod" "-d" home "-m" user)))
    ;; `-c SHA512' is not a preference: shadow's chpasswd takes the PAM route
    ;; unless it is told the crypt method, and Void's `chage' stack is
    ;; `pam_permit', which returns success without writing anything.
    (installer-capture-input
     (list "chroot" target "chpasswd" "-c" "SHA512")
     (format #f "~a:~a\n" user (state-ref 'userpass)))
    (state-set! 'userpass #f)
    (installer-capture-input
     (list "chroot" target "chpasswd" "-c" "SHA512")
     (format #f "root:~a\n" (state-ref 'rootpass)))
    (state-set! 'rootpass #f)
    ;; Rootless Podman and distrobox run the account's containers as a range of
    ;; ids it does not own, and these two files say which range is whose.  The
    ;; payload's copy names the account the medium was built with - a name this
    ;; install has just renamed - so the target's is written here, for the
    ;; account a person answered with, or `podman run' stops at "cannot find
    ;; UID mapping" on the machine this is installing.
    (for-each (lambda (name)
                (installer-write-file-mode
                 (installer-target-file (format #f "etc/~a" name))
                 (containers-subordinate-ids user)
                 #o644))
              '("subuid" "subgid"))
    ;; `sudo' skips an include directory that is not root's and does not say so,
    ;; so the directory is handed to root on both answers.
    (installer-mkdir-p (installer-target-file "etc/sudoers.d"))
    (installer-run!
     (list "chown" "root:root" (installer-target-file "etc/sudoers.d")))
    (let ((rule (installer-target-file "etc/sudoers.d/10-heks-wheel")))
      (catch 'system-error
             (lambda () (delete-file rule))
             (lambda (key . args) #f))
      (if (state-ref 'admin)
        (begin
          (installer-write-file-mode rule "%wheel ALL=(ALL:ALL) ALL\n" #o440)
          ;; One call per group.  `usermod -aG a,b,c' fails whole, so a group
          ;; this target does not have - a package that did not arrive, a group a
          ;; newer libvirt creates - would take every other group with it, and
          ;; the account would be left with none of them.  A group that is not
          ;; there is one line in the record and the rest still apply.
          (for-each (lambda (group)
                      (installer-forgive
                       (list "chroot" target "usermod" "-aG" group user)))
                    '("wheel" "video" "audio" "input" "kvm" "plugdev"
                      "libvirt")))
        (installer-forgive
         (list "chroot" target "gpasswd" "-d" user "wheel"))))
    (let* ((user-id (installer-output (list "chroot" target "id" "-u" user)))
           (group-id (installer-output (list "chroot" target "id" "-g" user))))
      (state-set! 'user-id (and user-id (string->number user-id)))
      ;; ~/.config goes to the account whole: the render runs *as* the account
      ;; and makes a directory per surface under it.
      (installer-mkdir-p
       (installer-target-file (format #f "~a/.config/heks-linux" home)))
      (installer-write-file
       (installer-target-file
        (format #f "~a/.config/heks-linux/local-settings.scm" home))
       (format #f ";; heks-linux: the answers heks-install was given for this machine.
(heks-linux-timezone \"~a\")
(heks-linux-language \"~a\")
(heks-linux-keyboard-layout \"~a\")
(heks-linux-hostname \"~a\")
"
               (state-ref 'timezone) (state-ref 'language)
               (state-ref 'keymap) (state-ref 'hostname)))
      (installer-run!
       (list "chown" "-R" (format #f "~a:~a" user-id group-id)
             (installer-target-file (format #f "~a/.config" home))))
      ;; The login the person answered for, as a file: `heks-setup` writes the
      ;; table greetd reads when it names an account here, and nothing when the
      ;; file is empty.  A file rather than a sentence because the machine this
      ;; install could not finish reads it at its first boot, and the Debian
      ;; medium asks the same question there instead of here.
      (installer-mkdir-p (installer-target-file "etc/heks-linux"))
      (installer-write-file (installer-target-file "etc/heks-linux/autologin")
                            (if (state-ref 'autologin)
                              (format #f "~a\n" user)
                              ""))
      (installer-log-line
       "the answers travel to the desktop: timezone, language, keymap, hostname"))))

(define (installer-firstboot-script)
  "Return the stage 1 script that finishes the desktop at the first network."
  "#!/bin/sh
# ====== Heks-Linux: the first boot finishes the setup ======
#
# auto-generated file, DO NOT EDIT!
#
# The install could not build the desktop - it had no network, or the stores did
# not come up - and the person who installed it should not have to remember the
# command that finishes it.  Stage 1 sources every file in this directory once
# per boot; the work runs in the background, because a boot that waits an hour is
# not a boot.
#
# heks-setup removes this file when it succeeds, so a machine that is done never
# runs it again.
online() {
    # NetworkManager knows whether the connection it made is up.
    command -v nmcli >/dev/null 2>&1 \\
        && [ \"$(nmcli -t -f STATE general 2>/dev/null)\" = connected ] \\
        && return 0
    # An address rather than a name: this asks whether the network carries
    # packets, not whether DNS answers, and a resolver keeps its own HTTPS door.
    command -v curl >/dev/null 2>&1 \\
        && curl -fsS --max-time 5 -o /dev/null https://1.1.1.1 >/dev/null 2>&1 \\
        && return 0
    # And the oldest question last, which is the one a filtered network lies to.
    command -v ping >/dev/null 2>&1 || return 0
    ping -c1 -W2 1.1.1.1 >/dev/null 2>&1
}
(
    account=\"$(cat /etc/heks-linux/firstboot-account 2>/dev/null)\"
    if [ -z \"$account\" ]; then
        echo 'heks-firstboot: there is no account to set up'
        exit 0
    fi
    tries=0
    while [ \"$tries\" -lt 60 ]; do
        if online; then
            exec /usr/local/bin/heks-setup \"$account\"
        fi
        sleep 10
        tries=$((tries + 1))
    done
    echo \"heks-firstboot: no network after ten minutes: run heks-setup $account when \
there is one\"
) >>/var/log/heks-firstboot.log 2>&1 &
")

(define (installer-desktop-phase)
  "Phase: the stores and the desktop, or the first boot that finishes them."
  (if (installer-online?)
    (begin
      (installer-log-line
       (format #f "set the desktop up for ~a: the two stores, then the render"
               (state-ref 'user)))
      (if (zero? (installer-forgive
                  (list "chroot" (installer-target)
                        "/usr/local/bin/heks-setup" (state-ref 'user))))
        (state-set! 'desktop-ready #t)
        (installer-log-line
         "the desktop is not set up: the machine finishes it by itself at the first boot \
that has a network")))
    (installer-log-line
     "no network: the stores and the desktop are set up after the first boot, with heks-setup"))
  (unless (state-ref 'desktop-ready)
    (installer-mkdir-p (installer-target-file "etc/runit/core-services"))
    (installer-mkdir-p (installer-target-file "etc/heks-linux"))
    (installer-write-file (installer-target-file "etc/heks-linux/firstboot-account")
                          (format #f "~a\n" (state-ref 'user)))
    (installer-write-file-mode
     (installer-target-file
      (format #f "etc/runit/core-services/~a" (installer-fact 'firstboot)))
     (installer-firstboot-script)
     #o755)
    (installer-log-line
     "the machine finishes the desktop itself at its first boot with a network")))

(define (installer-run-task project task)
  "Run @var{task} of @var{project} as the account inside the new system.

The shell string is a constant and the project and task are arguments: the
account's home is validated, and no word of an answer is read as shell."
  (installer-forgive
   (list "chroot" (installer-target) "runuser" "-u" (state-ref 'user) "--"
         "bash" "-lc"
         "cd \"$HOME/Hacking/$1\" && exec maak \"$2\""
         "heks" project task)))

(define (installer-clone-project-sources)
  "Clone or update every project the desktop is made of, as the account."
  (let ((user (state-ref 'user))
        (home (state-ref 'home)))
    (for-each
     (lambda (project)
       (let ((dest (format #f "~a/Hacking/~a" home (car project))))
         (if (file-exists? (installer-target-file (format #f "~a/.git" dest)))
           (installer-forgive
            (list "chroot" (installer-target) "runuser" "-u" user "--"
                  "git" "-C" dest "pull" "--ff-only"))
           (installer-forgive
            (list "chroot" (installer-target) "runuser" "-u" user "--"
                  "git" "clone" "--depth" "1" (cdr project) dest)))))
     (installer-project-sources))))

(define (installer-run-extra extra)
  "Run one checklist answer, as the account, inside the new system."
  (let ((task (assq-ref extra 'task)))
    (if (eq? task 'clone)
      (installer-clone-project-sources)
      (begin
        (let ((clone (assq-ref extra 'clone)))
          (when clone
            (let ((dest (format #f "~a/Scratch/emacs-build" (state-ref 'home))))
              (unless (file-exists?
                       (installer-target-file (format #f "~a/.git" dest)))
                (installer-forgive
                 (list "chroot" (installer-target) "runuser" "-u"
                       (state-ref 'user) "--" "git" "clone" "--depth" "1"
                       clone dest))))))
        (installer-run-task (or (assq-ref extra 'project) "heks-linux")
                            (symbol->string task))))))

(define (installer-extras-phase)
  "Phase: what the checklist left on, run as the account."
  (if (state-ref 'desktop-ready)
    (for-each
     (lambda (extra)
       (when (member (symbol->string (assq-ref extra 'key))
                     (or (state-ref 'extras) '()))
         (installer-log-line (assq-ref extra 'label))
         (installer-run-extra extra)))
     (installer-extras))
    (installer-log-line
     "the extras are skipped: they need the stores heks-setup installs")))

(define (installer-guest-tools-later)
  "Leave the guest answer where the machine reads it at its first boot."
  (installer-mkdir-p (installer-target-file "etc/heks-linux"))
  (installer-write-file (installer-target-file "etc/heks-linux/vm-guest-tools")
                        ""))

(define (installer-guest-phase)
  "Phase: the guest tools, which need the network and nothing else."
  (cond
    [(not (state-ref 'guest))
     (installer-log-line "no guest packages are installed")]
    [(not (installer-online?))
     (installer-guest-tools-later)
     (installer-log-line "no network: the guest packages are skipped")
     (installer-log-line "heks-setup installs them when the machine has one")]
    [else
      (let ((packages (installer-guest-packages
                       (installer-virtual-machine-kind))))
        (cond
          [(not packages)
           (installer-log-line
            "this hypervisor has no guest package this tree names")]
          [(zero? (installer-forgive
                   (append (list "chroot" (installer-target)
                                 "xbps-install" "-S" "--yes")
                           packages)))
           (installer-log-line "the guest tools are installed")]
          [else
            (installer-guest-tools-later)
            (installer-log-line
             "the guest packages did not install: run maak install-vm-guest")]))]))

(define (installer-upgrade-system)
  "Upgrade the new system, once more when the transaction does not finish.

A transaction that failed has not touched the disk: @code{xbps-install -Suy}
asks for the same set again, and a signature the mirror did not hand over is
worth a second ask.  Answers @code{#t} when the system is what the repositories
carry."
  (let loop ((tries 2))
    (cond
      [(zero? (installer-forgive
               (list "chroot" (installer-target) "xbps-install" "-Suy" "--yes")))
       #t]
      [(> tries 1)
       (installer-log-line
        "the transaction did not finish: asking the repositories once more")
       (loop (- tries 1))]
      [else #f])))

(define (installer-update-phase)
  "Phase: upgrade the new system before anybody is handed a login prompt."
  (if (installer-online?)
    (if (installer-upgrade-system)
      (begin
        (installer-log-line
         "  ok upgrading the new system to what the repositories carry")
        ;; An upgrade that replaced the kernel replaced the files the boot menu
        ;; names, so the menu is written again.
        (installer-forgive
         (list "chroot" (installer-target) "grub-mkconfig" "-o"
               "/boot/grub/grub.cfg")))
      (installer-log-line
       "the upgrade did not finish: the new system keeps the packages the medium carries"))
    (installer-log-line
     "no network: the new system keeps the packages the medium carries")))

(define (installer-proof-phase)
  "Phase: the last question - is this the machine it said it made?"
  (let ((failures
         (remove (lambda (entry)
                   (installer-proof-check? (car entry) (cdr entry)))
                 (installer-proof-checks))))
    (when (pair? failures)
      (installer-die
       (format #f "~a thing(s) a booting machine needs are missing
The lines above name them, and the record has the rest.  The disk is not the
machine it was meant to be, so this install does not call itself finished."
               (length failures))))
    (installer-log-line
     "the proof passes: kernel, initramfs, boot menu, fstab, account, password")))

(define (installer-done-phase)
  "Phase: the record's total, the unmounts and the screen that says goodbye."
  (installer-stop-log-window)
  (installer-log-line
   (format #f "the install took ~a"
           (installer-elapsed
            (- (installer-now) (state-ref 'install-started)))))
  (installer-log-line "what it spent it on:")
  (for-each
   (lambda (part)
     (installer-log-line
      (format #f "  ~a: ~a" (car part) (installer-elapsed (cdr part)))))
   (reverse (state-ref 'phase-times)))
  (installer-forgive (list "sync"))
  (installer-unmount-target)
  ;; Only a layout with a container has one to close; on the others cryptsetup
  ;; answers that there is nothing called cryptroot, which reads like a failure.
  (when (installer-layout-encrypted? (state-ref 'layout))
    (installer-forgive (list "cryptsetup" "close" "cryptroot")))
  (let ((text (string-append
               (installer-G-format
                "Heks GNU/Linux is installed on $target_label."
                (list (cons "$target_label"
                            (or (state-ref 'target-label) "the disk"))))
               "\n\n"
               (installer-plan-block)
               (format #f "~a ~a\n\n" (installer-G "Also:")
                       (if (pair? (state-ref 'extras))
                         (string-join (state-ref 'extras) ", ")
                         (installer-G "nothing else")))
               (installer-G
                "Remove the medium before starting the machine again: the passphrase is \
asked once, by the initramfs.")
               "\n"
               (installer-G-format
                "If the desktop was not set up here: the machine finishes it by itself \
at the first boot that has a network, and heks-setup $user_name finishes it by hand."
                (list (cons "$user_name" (state-ref 'user))))
               "\n"
               (installer-G-format
                "The whole install is recorded in $LOG."
                (list (cons "$LOG" (installer-log))))
               "\n\n"
               (installer-G "Power the machine off now?"))))
    (when (installer-yes? "Heks GNU/Linux" text)
      (installer-forgive (list "poweroff")))))

;; ===========================================
;; The phases, in the order they must run
;; ===========================================

;; The thirteen phases of an install, in the order they must run.
(define installer-phases
  (list (cons "the payload" installer-payload-phase)
        (cons "the target" installer-target-phase)
        (cons "the disk" installer-disk-phase)
        (cons "the system" installer-system-phase)
        (cons "the files" installer-files-phase)
        (cons "the bootloader" installer-bootloader-phase)
        (cons "the user" installer-user-phase)
        (cons "the desktop" installer-desktop-phase)
        (cons "the extras" installer-extras-phase)
        (cons "the guest" installer-guest-phase)
        (cons "the update" installer-update-phase)
        (cons "the proof" installer-proof-phase)
        (cons "done" installer-done-phase)))

(define (installer-phase name)
  "Close the phase before, open @var{name}, and say how long it all took."
  (let ((previous (state-ref 'phase-name)))
    (when previous
      (state-set! 'phase-times
                  (cons (cons previous
                              (- (installer-now) (state-ref 'phase-started)))
                        (state-ref 'phase-times)))))
  (state-set! 'steps (+ 1 (or (state-ref 'steps) 0)))
  (state-set! 'phase-name name)
  (state-set! 'phase-started (installer-now))
  (installer-log-line "")
  (installer-log-line
   (format #f "========== phase ~a/~a: ~a (elapsed ~a) =========="
           (state-ref 'steps) (length installer-phases) name
           (installer-elapsed
            (- (installer-now) (state-ref 'install-started))))))

(define (installer-work)
  "Run the phases, in the order @code{installer-phases} names them.

@code{installer-work} assumes the answers hold and writes the disk; @code{main}
asks for them and then calls it.  The split is what lets the spec run the
phases with answers a person would have typed, without a keyboard."
  (state-set! 'writing #t)
  (state-set! 'steps 0)
  (state-set! 'phase-times '())
  (state-set! 'install-started (installer-now))
  (state-set! 'console-log? #t)
  (installer-setup-i18n!)
  (installer-mkdir-p (dirname (installer-log)))
  (installer-write-file (installer-log) "")
  (installer-start-log-window)
  (installer-name-partitions!)
  (installer-log-meta)
  (for-each (lambda (entry)
              (installer-phase (car entry))
              ((cdr entry)))
            installer-phases))

;; ===========================================
;; The program
;; ===========================================

(define (installer-pbkdf-cost)
  "Return the Argon2id cost this machine can afford, in KiB.

Argon2id locking a gibibyte of memory is right on a workstation and is a machine
that cannot boot when its initramfs has to allocate that much on a laptop with
two."
  (let* ((text (installer-read-file "/proc/meminfo"))
         (match (and text
                  (string-match "MemTotal:[[:space:]]*([0-9]+)" text)))
         (kb (if match (string->number (match:substring match 1)) 0)))
    (cond [(>= kb 4194304) (installer-pbkdf-memory)]
          [(>= kb 2097152) 524288]
          [else 262144])))

(define (installer-manual-guide)
  "Show the commands the manual install is made of."
  (installer-message
   "A fully manual install"
   "A fully manual install.

Nothing on this medium does any of this for you - and nothing needs to, because
it is a short list of commands.  The installation page of the heks-linux
repository has the whole chapter, comments and failure modes included.

  1. Partition: cfdisk /dev/sdX draws the disk; fdisk /dev/sdX is the one that
     exists on everything.  The wizard's own layout is a 1 GiB EFI System
     Partition, a 1 GiB /boot and the rest for /; on an MBR disk the boot flag
     goes on the first partition.

  2. Filesystems, and a container if you want one:

       mkfs.vfat -F32 /dev/sdX1
       mkfs.ext4 -L boot /dev/sdX2
       mkfs.btrfs -L heks /dev/sdX3     # or mkfs.ext4
       cryptsetup luksFormat /dev/sdX3  # only if you want encryption
       cryptsetup open /dev/sdX3 cryptroot

  3. Mount it and unpack the system this medium carries:

       mount /dev/mapper/cryptroot /mnt     # or the partition itself
       mkdir -p /mnt/boot && mount /dev/sdX2 /mnt/boot
       mkdir -p /mnt/boot/efi && mount /dev/sdX1 /mnt/boot/efi
       tar -xpf <payload> -C /mnt

  4. Finish it inside the unpacked system: /etc/fstab, /etc/default/grub,
     /etc/dracut.conf.d, the hostname, the clock, the account - and then
     grub-install, grub-mkconfig and xbps-reconfigure -fa with /proc, /sys and
     /dev bound in.

heks-help opens the quickstart this medium carries, and the repository's
installation page is the long version of the four steps above."))

(define (installer-ask-main-menu)
  "Ask whether to install, work from the medium or reboot."
  (let ((choice (installer-menu
                 "Heks GNU/Linux"
                 "Install the desktop on this machine, or work from the medium first."
                 (list (cons "install" "Guided install: this wizard picks the disk, you \
answer the rest")
                       (cons "manual" "A fully manual install: fdisk or cfdisk, then \
unpack it yourself")
                       (cons "shell" "A shell on the live medium")
                       (cons "reboot" "Reboot"))
                 #:default "install")))
    (case (string->symbol choice)
      [(install) #t]
      [(manual) (installer-manual-guide) (execlp "bash" "bash" "-li")]
      [(shell) (execlp "bash" "bash" "-li")]
      [(reboot) (execlp "reboot" "reboot")])))

(define (installer-shred-keyfile)
  "Remove the passphrase file, by shredding it when the machine has shred.

A failed install must not leave the passphrase in /tmp for the next person at
the machine, and the disk phase's `shred` is after the command that can fail."
  (let ((keyfile (state-ref 'keyfile)))
    (when (and keyfile (file-exists? keyfile))
      (if (command-on-path? "shred")
        (installer-forgive (list "shred" "-u" keyfile))
        (catch #t
               (lambda () (delete-file keyfile))
               (lambda (key . args) #f))))))

(define (installer-process-alive? pid)
  "Return @code{#t} when @var{pid} is a process the kernel still has."
  (and (integer? pid)
    (catch 'system-error
           (lambda () (kill pid 0) #t)
           (lambda (key . args) #f))))

(define (installer-take-lock!)
  "Take the one-wizard lock, or answer @code{#f} when another holds it.

The lock is a file created with @code{O_EXCL}, so the create is the test.  A
file left by a crash is not a running wizard: the pid inside is asked about, and
a pid the kernel does not know is removed and the lock taken again."
  (let loop ((tries 2))
    (let ((taken?
           (catch 'system-error
                  (lambda ()
                    (let ((port (open (installer-lock)
                                      (logior O_WRONLY O_CREAT O_EXCL)
                                      #o600)))
                      (format port "~a\n" (getpid))
                      (close-port port)
                      #t))
                  (lambda (key . args) #f))))
      (or taken?
        (and (> tries 0)
          (not (installer-process-alive?
                (string->number
                 (string-trim-right
                  (or (installer-read-file (installer-lock)) "")
                  #\newline))))
          (begin
            (catch 'system-error
                   (lambda () (delete-file (installer-lock)))
                   (lambda (key . args) #f))
            (loop (- tries 1))))))))

(define* (main argv #:optional facts)
  "Run the installer: ask for the answers, then write the disk.

@var{facts} is the alist the launcher rendered from the modules the medium may
not carry; without one the module's defaults are what a tree-built medium
answers with."
  (when facts (installer-facts facts))
  (installer-state '())
  (state-set! 'layout (installer-layout))
  (state-set! 'mode (if (file-exists? "/sys/firmware/efi") 'uefi 'mbr))
  (state-set! 'default-mode (state-ref 'mode))
  (state-set! 'swap (installer-swap-size))
  (state-set! 'hostname "heks-linux")
  (state-set! 'timezone (installer-fact 'timezone))
  (state-set! 'language (installer-fact 'language))
  (state-set! 'keymap (installer-fact 'keymap))
  (state-set! 'admin #t)
  (state-set! 'autologin #f)
  (state-set! 'extras '())
  (state-set! 'guest #f)
  (state-set! 'pbkdf-memory (installer-pbkdf-cost))
  (installer-mkdir-p (dirname (installer-log)))
  (installer-write-file (installer-log) "")
  (unless (equal? (installer-output (list "id" "-un")) "root")
    (installer-say
     "heks-install partitions a disk and writes another system: run it as root")
    (exit 1))
  (installer-mkdir-p (dirname (installer-lock)))
  (unless (installer-take-lock!)
    (installer-say "another heks-install is already running")
    (exit 1))
  (dynamic-wind
    (lambda () #t)
    (lambda ()
      ;; An exception the phases did not expect is still a failure with a name:
      ;; the cleanup puts the machine back, the record says what was thrown,
      ;; and the console gets the message a half-written disk deserves.
      (catch #t
             (lambda ()
               (installer-read-ui-prefs-and-dialog)
               (installer-ask-locale)
               (installer-ask-accessibility)
               (installer-ask-welcome)
               (let loop ()
                 (installer-ask-main-menu)
                 (installer-ask-mode)
                 (installer-ask-layout)
                 (if (eq? (state-ref 'layout) 'existing)
                   (installer-ask-partitions)
                   (begin
                     (installer-ask-disk)
                     (installer-type-confirm (state-ref 'disk))))
                 (installer-ask-network)
                 (when (eq? (state-ref 'layout) 'luks-btrfs)
                   (installer-ask-passphrase))
                 (installer-ask-swap)
                 (installer-ask-timezone)
                 (installer-ask-keymap)
                 (installer-ask-identity)
                 (installer-ask-admin)
                 (installer-ask-rootpass)
                 (installer-ask-autologin)
                 (installer-ask-extras)
                 (installer-ask-guest)
                 (if (installer-ask-summary)
                   (installer-work)
                   (loop))))
             (lambda (key . args)
               (installer-die (format #f "~a: ~a" key args)))))
    (lambda ()
      (installer-shred-keyfile)
      (catch #t (lambda () (delete-file (installer-lock)))
             (lambda (key . args) #f)))))

;; ===========================================
;; Writing it
;; ===========================================

(define* (installer-script #:key (load-path "/usr/local/lib/heks-linux/src"))
  "Return @file{heks-install}: a launcher that runs this module's @code{main}.

@var{load-path} is where the payload installs the modules, and it is in the
@code{#!} line as a @command{guile} option: nothing has to be found at startup.
The facts the launcher carries are the ones the build rendered from the modules
the medium may not carry."
  (format #f "#!/usr/bin/env -S guile --no-auto-compile -L ~a -s
!#
;; auto-generated by heks-linux, DO NOT EDIT!

(use-modules (heks-linux installer))

(main (command-line) '~s)
" load-path (installer-facts)))

;;; installer.scm ends here
