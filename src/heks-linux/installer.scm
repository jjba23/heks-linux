;; heks-linux
;;
;; SPDX-License-Identifier: MIT
;; Copyright © Josep Bigorra <jjbigorra@gmail.com>

;;; Commentary:
;;
;; The installer: one plan, and one wizard that carries it out.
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

;;; Code:

(define-module (heks-linux installer)
  #:declarative? #t
  #:use-module (heks-linux image)
  #:use-module (heks-linux boot)
  #:use-module (heks-linux grub)
  #:use-module (heks-linux platform)
  #:use-module (heks-linux prelude)
  #:use-module (heks-linux user-settings)
  #:use-module (heks-linux virtual-machine)
  #:use-module (ice-9 format)
  #:use-module (ice-9 string-fun)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-13)
  #:export (installer-boot-modes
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
            installer-log
            installer-lock
            installer-script-filename
            installer-payload-dir
            installer-partitions
            installer-subvolumes
            installer-fstab
            installer-grub-cmdline
            installer-dracut-conf
            installer-grub-install-command
            installer-mount-commands
            installer-existing-mount-commands
            installer-swap-lines
            installer-projects-base
            installer-project-sources
            installer-extras
            installer-extras-checklist
            installer-extras-dispatch
            installer-script
            install-installer-config))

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
    [(uefi) "UEFI (recommended)"]
    [(mbr) "Legacy MBR (no EFI firmware)"]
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
    [(luks-btrfs) "One disk, encrypted (LUKS2 + BTRFS), everything on it erased"]
    [(btrfs) "One disk, unencrypted (BTRFS), everything on it erased"]
    [(existing) "Partitions I have already made - nothing is erased"]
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
(define installer-lock
  (make-parameter "/run/heks-install.lock"))

;; Where the medium carries the installed system heks-install unpacks.
(define installer-payload-dir
  (make-parameter "/usr/local/lib/heks-linux"))

(define installer-script-filename
  (make-parameter "heks-install"))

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
graphics cannot draw on still asks it.  @code{splash} in this value instead is
what a machine does to get the theme (see @code{(heks-linux boot)})."
  (string-append
   (if encrypted? (format #f "rd.luks.uuid=~a " luks) "")
   (format #f "root=UUID=~a" root)
   (if subvol? " rootflags=subvol=@,compress=zstd,noatime" "")
   (format #f " rw ~a" plymouth-kernel-argument)))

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

(define (installer-subvolume-root? subvolume)
  "Return @code{#t} when @var{subvolume} is the one mounted at @file{/}."
  (string=? (second subvolume) "/"))

(define* (installer-subvolume-mount subvolume #:optional (source "/dev/mapper/cryptroot"))
  "Return the command that mounts @var{subvolume} at its mountpoint.

The root subvolume lands on the target itself; the others on the directory
their mountpoint names inside it.  @var{source} is the volume holding them -
the opened container, or the root partition when there is no container."
  (format #f "mount -o ~a,subvol=~a ~a ~a"
          (installer-subvolume-options (second subvolume))
          (first subvolume)
          source
          (if (installer-subvolume-root? subvolume)
            "\"$target\""
            (format #f "\"$target~a\"" (second subvolume)))))

(define* (installer-mount-commands mode #:key (encrypted? #t))
  "Return the commands that lay out and mount @var{mode}'s BTRFS root.

They are shell lines, in the order the script runs them, and they speak in this
script's own variables: @code{$disk} for the whole disk, @code{$esp_part},
@code{$boot_part} and @code{$root_part} for its partitions, @code{$target} for
the mount point and @code{$keyfile} for the file holding the passphrase.
Returning lines rather than a string keeps the order testable while the script
prints it.

@var{encrypted?} is the difference between the two whole-disk layouts: with it
the root partition holds a LUKS2 container and BTRFS inside that, without it the
partition holds the filesystem itself.  Everything after the filesystem - the
subvolumes, their mountpoints and the boot partition - is the same list either
way, because it is the same layout.
"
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
         ;; What holds the filesystem the subvolumes live in.  The script mounts
         ;; this variable, so the two arms below differ in one word and not in
         ;; every line that follows.
         (root-source (if encrypted? "/dev/mapper/cryptroot" "\"$root_part\""))
         ;; Partition paths differ by disk: /dev/vda1 but /dev/nvme0n1p1.  The
         ;; script decides the suffix, so the commands name its result.
         ;;
         ;; The table and the filesystems on it are two lists because they are
         ;; two moments: `parted' writes a table the kernel has not read yet,
         ;; and /dev/vda1 does not exist until something asks it to.  Formatting
         ;; before that probe is "no such device or address" on the ESP, and an
         ;; install stopped there with the table written and nothing else.
         (table
          (if (installer-efi? mode)
            (list "parted -s \"$disk\" mklabel gpt"
                  (format #f "parted -s \"$disk\" unit MiB mkpart ESP fat32 ~a ~a"
                          esp-start esp-end)
                  (format #f "parted -s \"$disk\" unit MiB mkpart boot ext4 ~a ~a"
                          boot-start boot-end)
                  (format #f "parted -s \"$disk\" unit MiB mkpart root ~a 100%"
                          root-start)
                  "parted -s \"$disk\" set 1 esp on")
            (list "parted -s \"$disk\" mklabel msdos"
                  (format #f "parted -s \"$disk\" unit MiB mkpart primary ext4 ~a ~a"
                          boot-start boot-end)
                  (format #f "parted -s \"$disk\" unit MiB mkpart primary ~a 100%"
                          root-start)
                  "parted -s \"$disk\" set 1 boot on")))
         (formats
          (if (installer-efi? mode)
            (list "mkfs.vfat -F32 -n EFI \"$esp_part\""
                  "mkfs.ext4 -L boot \"$boot_part\"")
            (list "mkfs.ext4 -L boot \"$boot_part\""))))
    (append
     (list
      ;; A disk that held something is not a disk that is empty: the old
      ;; signatures survive a rewrite of the table and confuse blkid later.
      "wipefs -a \"$disk\""
      "swapoff -a || true")
     table
     (list "partprobe \"$disk\""
           "udevadm settle || true")
     formats
     (if encrypted?
       (list
        ;; The key comes from a file, never from the command line: `ps' is
        ;; world-readable, and a passphrase in argv is on the record.
        "step 'creating the encrypted volume (argon2id, a few seconds)' \\"
        "    cryptsetup luksFormat --type luks2 --pbkdf argon2id \\"
        "    --pbkdf-memory \"$pbkdf_memory\" --pbkdf-parallel 4 \\"
        "    --key-file \"$keyfile\" \"$root_part\""
        "cryptsetup open --key-file \"$keyfile\" \"$root_part\" cryptroot"
        "shred -u \"$keyfile\""
        (format #f "step 'making the filesystem' mkfs.btrfs -L heks ~a"
                root-source))
       (list (format #f "step 'making the filesystem' mkfs.btrfs -L heks ~a"
                     root-source)))
     (list (format #f "mount ~a \"$target\"" root-source))
     ;; The subvolumes come from one list, so what is created here is what
     ;; fstab mounts and what the summary promises.
     (map (lambda (subvolume)
            (format #f "btrfs subvolume create \"$target/~a\""
                    (first subvolume)))
          (installer-subvolumes))
     (list "umount \"$target\""
           "mkdir -p \"$target\"")
     (list (installer-subvolume-mount (find installer-subvolume-root?
                                            (installer-subvolumes))
                                      root-source))
     (list (format #f "mkdir -p ~a"
                   (string-join
                    (append (map (lambda (subvolume)
                                   (format #f "\"$target~a\""
                                           (second subvolume)))
                                 (remove installer-subvolume-root?
                                         (installer-subvolumes)))
                            (list "\"$target/boot\""))
                    " "))
           "mount \"$boot_part\" \"$target/boot\"")
     ;; The ESP's mountpoint is made after the boot partition is mounted, not
     ;; with the others: /boot/efi lives inside the boot partition, so one made
     ;; before this mount is hidden by it, and the mount under it is then a path
     ;; that does not exist.
     (if (installer-efi? mode)
       (list "mkdir -p \"$target/boot/efi\""
             "mount \"$esp_part\" \"$target/boot/efi\"")
       '())
     (map (lambda (subvolume)
            (installer-subvolume-mount subvolume root-source))
          (remove installer-subvolume-root? (installer-subvolumes))))))

(define (installer-existing-mount-commands mode)
  "Return the commands that mount partitions the person made themselves.

Nothing is written: no table, no filesystem, no container and no subvolume.  The
answers are the partitions, and this is the smallest sequence that puts them
where the rest of the install expects them - root on the target, /boot under it,
and on UEFI the ESP inside that, in that order, because each mountpoint lives
inside the one before it."
  (append
   (list "step 'mounting the partitions you chose' mount \"$root_part\" \"$target\""
         "mkdir -p \"$target/boot\""
         "mount \"$boot_part\" \"$target/boot\"")
   (if (installer-efi? mode)
     (list "mkdir -p \"$target/boot/efi\""
           "mount \"$esp_part\" \"$target/boot/efi\"")
     '())))

(define (installer-swap-lines)
  "Return the shell that makes the swap file and writes its fstab row.

The file is made the one way that works on every layout this wizard can leave
behind: an empty file with copy-on-write off before anything is written into it,
then @command{fallocate}, then @command{mkswap}.  @command{btrfs filesystem
mkswapfile} would do the first two and is one btrfs-progs version away from not
being there, and the two lines it replaces are the two lines that make a swap
file on ext4 as well.

Appending to fstab is what activates it: Void's stage 1 runs @command{swapon -a}
after the filesystems are mounted.  Nothing here configures hibernation - resume
from a swap file needs the file's physical offset on the kernel command line,
and an offset that changes the day the file is recreated is a machine that
hibernates into the wrong blocks.  @var{swap} is an integer the wizard checked,
which is why it is the only thing on these lines that came from a person."
  "# The swap file lives on the root filesystem, which is mounted and writable by
# now; the size is the answer, in GiB, and 0 is a machine with no swap.
if [ \"$swap\" -gt 0 ]; then
    log \"  .. making a ${swap} GiB swap file on /\"
    touch \"$target/swap\"
    chattr +C \"$target/swap\"
    fallocate -l \"${swap}G\" \"$target/swap\"
    chmod 600 \"$target/swap\"
    mkswap \"$target/swap\" >/dev/null
    printf '/swap  none  swap  defaults  0 0\\n' >> \"$target/etc/fstab\"
    log '  ok the swap file is made, and fstab starts it at boot'
fi")

;; ===========================================
;; The wizard
;; ===========================================

;; ===========================================
;; What the new system can be ready with
;; ===========================================

;; The two projects the desktop is built from that are not heks-*; the medium
;; carries the three that are, cloned at build time from image-upstream.
(define installer-projects-base
  (make-parameter "https://github.com/jjba23"))

(define (installer-project-sources)
  "Return every project the desktop is made of, as @code{(NAME . URL)} pairs.

The three heks projects come from the checkout base the image was built from;
the collection's programs and the dock have their own pages.  One list, so the
install-time cloner and the build-time cloner cannot disagree about where the
desktop comes from."
  (append (map (lambda (checkout)
                 (cons (car checkout)
                       (format #f "~a/~a.git" (image-upstream) (car checkout))))
               (image-checkouts))
          (map (lambda (project)
                 (cons project
                       (format #f "~a/~a.git" (installer-projects-base)
                               project)))
               '("balkr" "gagn" "gna" "hittir" "kveld" "loka" "skyla"
                 "vindauga" "lambdock"))))

(define (installer-extras)
  "Return what the wizard offers after the disk is written, as data.

Each extra is an alist: its @code{key} (the tag the checklist returns), the
@code{label} the checklist shows, whether it is @code{default?} and the shell
that carries it out inside the new system.

The defaults are what a person who just installed a workstation wants: the
checkouts, because the two builds below read them, the package sets, because a
desktop without the compilers and the command line it was built for is a
desktop that asks for `maak install-xbps` on the first day, and the
applications, because the keys that open a browser and a file manager are part
of the desktop - a machine that installs neither has keys that say nothing.  The
two that pull more than a few gigabytes are offered off - the Flatpak catalog
registers Flathub and installs forty applications, and Emacs is an hour of
compilation - because a wizard that starts those unless told otherwise is not a
friendly wizard.  They are one keystroke away, which is what \"out of the box\"
means here."
  (list (list (cons 'key 'checkouts)
              (cons 'default? #t)
              (cons 'label "Clone the desktop programs into ~/Hacking")
              (cons 'command "clone_or_update_all"))
        (list (cons 'key 'packages)
              (cons 'default? #t)
              (cons 'label "Install the workstation package sets (network, a few GB)")
              (cons 'command
                    (string-append
                     "run_as_user \"cd $home/Hacking/heks-linux && maak install-xbps\""
                     " \\\n"
                     "|| log 'the package sets did not install: "
                     "run maak install-xbps after booting'")))
        (list (cons 'key 'apps)
              (cons 'default? #t)
              (cons 'label
                    "Install the desktop applications (browser, files, GIMP, OBS, vault)")
              (cons 'command
                    (string-append
                     "run_as_user \"cd $home/Hacking/heks-linux && maak install-apps\""
                     " \\\n"
                     "|| log 'the applications did not install: run maak install-apps'")))
        (list (cons 'key 'shell-emacs)
              (cons 'default? #t)
              (cons 'label "Configure the shell and the editor (Emacs, heks-bash, heks-emacs)")
              (cons 'command
                    (string-append
                     "run_as_user \"cd $home/Hacking/heks-linux && maak install-shell-emacs\""
                     " \\\n"
                     "|| log 'the shell or the editor did not install: "
                     "run maak install-shell-emacs'")))
        (list (cons 'key 'assistant)
              (cons 'default? #t)
              (cons 'label "Install the ECA assistant the editor runs (network)")
              (cons 'command
                    (string-append
                     "run_as_user \"cd $home/Hacking/heks-linux && maak install-eca\""
                     " \\\n"
                     "|| log 'the assistant did not install: run maak install-eca'")))
        (list (cons 'key 'flatpak)
              (cons 'default? #f)
              (cons 'label "Install the Flatpak applications (Flathub, a few GB)")
              (cons 'command
                    (string-append
                     "run_as_user \"cd $home/Hacking/heks-linux && maak install-flatpak\""
                     " \\\n"
                     "|| log 'the Flatpak applications did not install: "
                     "run maak install-flatpak after booting'")))
        (list (cons 'key 'sandbox)
              (cons 'default? #f)
              ;; Off by default, like the Flatpak set: the runner is a program a
              ;; machine opts into by declaring a profile, and a boundary nobody
              ;; asked for is a program that breaks unexplainably.
              (cons 'label "Render the path sandbox runner (a program, its grants)")
              (cons 'command
                    (string-append
                     "run_as_user \"cd $home/Hacking/heks-linux && maak install-sandbox\""
                     " \\\n"
                     "|| log 'the sandbox runner did not install: "
                     "run maak install-sandbox after booting'")))
        (list (cons 'key 'emacs)
              (cons 'default? #f)
              (cons 'label "Build Emacs master with PGTK (network, about an hour)")
              (cons 'command
                    (string-append
                     "[ -d \"$home/Scratch/emacs-build/.git\" ] \\\n"
                     "|| run_as_user \"git clone --depth 1 "
                     "https://github.com/emacs-mirror/emacs.git "
                     "$home/Scratch/emacs-build\"\n"
                     "run_as_user \"cd $home/Hacking/heks-emacs && maak emacs-update\" \\\n"
                     "|| log 'the Emacs build did not finish: "
                     "run maak emacs-update after booting'")))))

(define (installer-extras-checklist)
  "Return the @code{dialog --checklist} items for the extras, as one string.

A tag becomes the argument @code{has_extra} asks about, so it is written without
quotes and the label - a sentence, so it can hold spaces - in single quotes."
  (string-join
   (map (lambda (extra)
          (format #f "~a $\"~a\" ~a"
                  (assq-ref extra 'key)
                  (assq-ref extra 'label)
                  (if (assq-ref extra 'default?) "on" "off")))
        (installer-extras))
   " "))

(define (installer-indent text spaces)
  "Return @var{text} with every line indented by @var{spaces} spaces."
  (let ((pad (make-string spaces #\space)))
    (string-join (map (lambda (line) (string-append pad line))
                      (string-split text #\newline))
                 "\n")))

(define (installer-extras-dispatch)
  "Return the shell that runs the extras the checklist left on."
  (string-join
   (map (lambda (extra)
          (format #f "if has_extra ~a; then\n    log ~s\n~a\nfi"
                  (assq-ref extra 'key)
                  (assq-ref extra 'label)
                  (installer-indent (assq-ref extra 'command) 4)))
        (installer-extras))
   "\n"))

(define (installer-clone-commands)
  "Return one @code{clone_or_update} line per project the desktop is made of."
  (string-join
   (map (lambda (project)
          (format #f "clone_or_update ~a ~a" (car project) (cdr project)))
        (installer-project-sources))
   "\n"))

(define (installer-careful-lines)
  "Return the helpers that make the script answerable to a person.

Two of them are safety: @code{is_target_disk} refuses the disk the live system
is running from, and @code{type_confirm} takes the one answer that cannot be
given by accident.  @code{disk_details} is what the screens that ask about a disk
show about it - the size, the bus, the model, the table and what it already
holds - so a disk is chosen by what it is rather than by the letter it was
given.  The rest are the screen the questions are asked on, and they fall back
to plain prompts on a medium without dialog - a medium that cannot draw a menu
can still install."
  "
# --- the screen ---------------------------------------------------------------
# Every screen wears the same title, so a person scrolling back through a
# terminal knows which program asked.
backtitle='Heks GNU/Linux installer'
ui=dialog
command -v dialog >/dev/null 2>&1 || ui=plain

# The questions, in the order main asks them.  The list is the count as well as
# the order: every screen's title says how far along the wizard is, because a
# wizard that answers \"how much longer\" before it is asked is one a person
# finishes rather than one they abandon.  A question added without a line here is
# a screen somebody notices, not a count that quietly lies.
questions='accessibility layout mode disk partitions network passphrase swap timezone
locale keymap identity admin rootpass extras guest summary'
ask_total=0
for asked in $questions; do
    ask_total=$((ask_total + 1))
done
ask_count=0
screen_title='Heks GNU/Linux'
# Whether the one question that changes the count has already been counted: a
# person who comes back from the summary is not one question shorter than the
# wizard, so `ask_layout' subtracts the half it does not ask exactly once.
layout_counted=0

# screen TITLE: the title this question wears, in $screen_title.

# It sets a variable rather than printing: the title is used as an argument to a
# question, and a question is asked inside a command substitution - a subshell,
# where the count it just incremented would be forgotten by the next screen.
screen() {
    ask_count=$((ask_count + 1))
    screen_title=\"$1 ($ask_count/$ask_total)\"
}

# The palette this medium ships - green ink on a dark screen, warm title - read
# by dialog from the one file both systems keep.  A medium without it is not a
# failure: dialog draws its own colours and the wizard goes on.
if [ -r <theme> ]; then
    DIALOGRC=<theme>
    export DIALOGRC
fi

# One line at the foot of every boxed screen: the buttons are dialog's, and what
# a person cannot see is that Tab moves and Escape leaves.
keys_hint='Tab = move   Enter = take it   Esc = leave'

ui_msg() {
    if [ \"$ui\" = dialog ]; then
        dialog --stdout --backtitle \"$backtitle\" --title 'Heks GNU/Linux' \\
            --hline \"$keys_hint\" --msgbox \"$1\" 0 0
    else
        printf '\\n%s\\n\\n' \"$1\"
        read -r -p $\"press enter to continue \" _ || true
    fi
}

# yesno PROMPT [TITLE]: yes is the exit status, no is not.
ui_yesno() {
    local prompt=\"$1\" title=\"${2:-Heks GNU/Linux}\"
    if [ \"$ui\" = dialog ]; then
        dialog --backtitle \"$backtitle\" --title \"$title\" \\
            --hline \"$keys_hint\" --yesno \"$prompt\" 0 0
    else
        local answer
        read -r -p \"$prompt [y/N] \" answer || return 1
        case \"$answer\" in
            [yY]*) return 0 ;;
            *) return 1 ;;
        esac
    fi
}

# menu TITLE PROMPT TAG LABEL [TAG LABEL ...]: the chosen tag on stdout.
ui_menu() {
    local title=\"$1\" prompt=\"$2\" rows
    shift 2
    # As tall as its list.  Left to itself, dialog gives a two-disk machine one
    # visible row and a scroll bar, and a person picking a disk should not have
    # to scroll through two of them; a list longer than the screen still
    # scrolls.
    rows=$(( $# / 2 ))
    if [ \"$ui\" = dialog ]; then
        dialog --stdout --backtitle \"$backtitle\" --title \"$title\" \\
            --hline \"$keys_hint\" --menu \"$prompt\" 0 0 \"$rows\" \"$@\"
    else
        local tag label choice
        # The questions go to stderr and only the answer to stdout: this is
        # called inside a command substitution, and a menu printed there lands
        # in the answer - which made every plain-medium choice the text of the
        # menu it was chosen from.
        printf '\\n%s\\n%s\\n\\n' \"$title\" \"$prompt\" >&2
        while [ \"$#\" -gt 0 ]; do
            tag=\"$1\" label=\"$2\"
            shift 2
            printf '  %s) %s\\n' \"$tag\" \"$label\" >&2
        done
        read -r -p $\"choice: \" choice || return 1
        printf '%s\\n' \"$choice\"
    fi
}

# checklist TITLE PROMPT TAG LABEL ONOFF [TAG LABEL ONOFF ...]: chosen tags.
ui_checklist() {
    local title=\"$1\" prompt=\"$2\" lines
    shift 2
    lines=$(( $# / 3 ))
    if [ \"$ui\" = dialog ]; then
        dialog --stdout --backtitle \"$backtitle\" --title \"$title\" \\
            --hline \"$keys_hint\" --checklist \"$prompt\" 0 0 \"$lines\" \"$@\"
    else
        local tag label state defaults='' chosen=''
        printf '\\n%s\\n%s\\n\\n' \"$title\" \"$prompt\" >&2
        while [ \"$#\" -gt 0 ]; do
            tag=\"$1\" label=\"$2\" state=\"$3\"
            shift 3
            printf '  %s) [%s] %s\\n' \"$tag\" \"$state\" \"$label\" >&2
            if [ \"$state\" = on ]; then
                defaults=\"$defaults $tag\"
            fi
        done
        read -r -p $\"keep which? (tags separated by spaces, empty for the defaults) \" \\
            chosen >&2 || return 1
        printf '%s\\n' \"${chosen:-$defaults}\"
    fi
}

# input TITLE PROMPT DEFAULT: the answer on stdout.
ui_input() {
    if [ \"$ui\" = dialog ]; then
        dialog --stdout --backtitle \"$backtitle\" --title \"$1\" \\
            --hline \"$keys_hint\" --inputbox \"$2\" 0 0 \"$3\"
    else
        local answer
        # The title first, as dialog draws it: a medium without dialog still says
        # which question this is and how many are left.  An empty line is the
        # default, and it says so: a plain screen has no button to read that from.
        printf '\\n%s\\n' \"$1\" >&2
        printf '\\n%s\\n' \"$2\" >&2
        printf $\"(empty line keeps it: %s)\\n\" \"$3\" >&2
        read -r -p '> ' answer || return 1
        printf '%s\\n' \"${answer:-$3}\"
    fi
}

# password TITLE PROMPT: the answer on stdout, never echoed.
ui_password() {
    if [ \"$ui\" = dialog ]; then
        dialog --stdout --insecure --backtitle \"$backtitle\" --title \"$1\" \\
            --hline \"$keys_hint\" --passwordbox \"$2\" 0 0
    else
        local answer
        read -r -s -p \"$2 \" answer || return 1
        printf '\\n' >&2
        printf '%s\\n' \"$answer\"
    fi
}

# --- the hand, not the screen -------------------------------------------------
# Everything below runs inside the new system, as the account it was installed
# for: a home rendered by root is a home its owner cannot write to.
run_as_user() {
    chroot \"$target\" runuser -u \"$user_name\" -- bash -lc \"$1\"
}

# The guest tools were asked for and not installed here: leave the answer where
# the machine reads it at its first boot, so an answer of yes is not undone by a
# network that was not up yet.  heks-setup runs the same task and takes the file
# away.
guest_tools_later() {
    install -d \"$target/etc/heks-linux\"
    : > \"$target/etc/heks-linux/vm-guest-tools\"
}

# Was EXTRA left on on the checklist?
has_extra() {
    case \" $extras \" in
        *\" $1 \"*) return 0 ;;
    esac
    return 1
}

# --- the machine, when it is somebody's guest ---------------------------------
# The hypervisor is read from the firmware's own strings, and both the question
# and the check about it come from the same tables the task uses: a medium whose
# wizard decided this by hand would be a second answer to a question this tree
# already answers.  (heks-linux virtual-machine) renders both functions.
<vm_detection>

# Is this machine on the network?  The stores are the one phase that needs it,
# so the question is asked once, before the disk is written, and answered in the
# summary the person confirms.  It is the three probes the first boot's retry
# asks with, rendered from one module: two answers to one question was a medium
# that skipped the whole setup on a machine whose network dropped ICMP and
# carried HTTPS perfectly well.
<network_ready>
network_ready() { online; }

# --- the network --------------------------------------------------------------
# The medium carries NetworkManager, and the wizard drives it rather than asking
# a person to open another console and type nmcli: the stores and the extras are
# what needs the network, and a laptop whose card is fine but unjoined finishes
# offline whether or not anybody wanted that.

# The wired and wireless interfaces NetworkManager can see, as DEVICE TYPE.
net_interfaces() {
    nmcli -t -f DEVICE,TYPE device status 2>/dev/null \\
        | grep -E ':(ethernet|wifi)$' | tr ':' ' '
}

# interface_type DEVICE: ethernet or wifi, as NetworkManager spells it.
interface_type() {
    local device type
    while read -r device type; do
        if [ \"$device\" = \"$1\" ]; then
            printf '%s\\n' \"$type\"
            return 0
        fi
    done <<EOF
$(net_interfaces)
EOF
}

# The networks one interface can hear, strongest first, one SSID per line: what
# a person picks from is what the radio hears now, not what it heard at boot.
wifi_networks() {
    nmcli -t -f SSID device wifi list ifname \"$1\" 2>/dev/null \\
        | awk 'NF && !seen[$0]++'
}

# A lease is not instant, and the phase after this one asks whether there is a
# network at all: ten seconds of asking is the difference between connected and
# connected-before-anybody-noticed.
wait_for_network() {
    local tries=10
    while [ \"$tries\" -gt 0 ]; do
        network_ready && return 0
        sleep 1
        tries=$((tries - 1))
    done
    return 1
}

# join_wifi DEVICE: pick a network, join it, and ask for the password only when
# joining without one failed - nothing here has to know what the network's
# security field says, and an open network is one screen shorter.
join_wifi() {
    local device=\"$1\"
    local -a items=()
    local ssid password line
    # A radio can be there and switched off: the soft block a laptop's key
    # combination leaves behind looks exactly like a machine with no wireless.
    rfkill unblock wifi >/dev/null 2>&1 || true
    nmcli device wifi rescan ifname \"$device\" >/dev/null 2>&1 || true
    while IFS= read -r line; do
        [ -n \"$line\" ] || continue
        items+=(\"$line\" \"$line\")
    done <<EOF
$(wifi_networks \"$device\")
EOF
    if [ ${#items[@]} -gt 0 ]; then
        ssid=\"$(ui_menu $\"Wireless\" $\"Which network?\" \"${items[@]}\" \\
            other $\"A network this list does not show\")\" || return 1
        [ \"$ssid\" = other ] && ssid=''
    fi
    if [ -z \"$ssid\" ]; then
        ssid=\"$(ui_input $\"Wireless\" $\"The network's name (SSID).\" '')\" \\
            || return 1
        [ -n \"$ssid\" ] || return 1
    fi
    if nmcli device wifi connect \"$ssid\" ifname \"$device\" >/dev/null 2>&1; then
        return 0
    fi
    password=\"$(ui_password $\"Wireless\" $\"Password for $ssid.\")\" || return 1
    # shortcut: nmcli takes the pre-shared key as an argument, so it is in `ps'
    # for the second the join takes.  This medium has one account, and the
    # profile NetworkManager writes is 0600 in both systems; a booted machine
    # that grows other users wants `nmcli --ask' instead.
    if nmcli device wifi connect \"$ssid\" password \"$password\" ifname \"$device\" \\
        >/dev/null 2>&1; then
        password=''
        return 0
    fi
    password=''
    ui_msg $\"Could not join $ssid.

Check the password and that the network is in range: the wizard tries again when
you pick a network.\"
    return 1
}

# join_ethernet DEVICE: a cable is either there or it is not; NetworkManager's
# own profile does the rest.
join_ethernet() {
    nmcli device connect \"$1\" >/dev/null 2>&1 || true
}


# clone_or_update NAME URL: the checkout in the user's Hacking directory,
# pulled when it is already there and cloned when it is not.
clone_or_update() {
    local name=\"$1\" url=\"$2\" dest=\"$home/Hacking/$1\"
    if [ -d \"$dest/.git\" ]; then
        run_as_user \"git -C $dest pull --ff-only\" || log \"could not update $name\"
    else
        run_as_user \"git clone --depth 1 $url $dest\" || log \"could not clone $name\"
    fi
}

clone_or_update_all() {
<clone_commands>
}

# The disk the live system is running from cannot be the target: erasing it
# would take the installer with it, mid-write.
is_target_disk() {
    local disk=\"$1\" root_source root_disk
    if [ -n \"$(lsblk -no MOUNTPOINT \"$disk\" 2>/dev/null | tr -d '[:space:]')\" ]; then
        return 0
    fi
    root_source=\"$(findmnt -no SOURCE / 2>/dev/null || true)\"
    if [ -n \"$root_source\" ]; then
        root_disk=\"$(lsblk -dpno NAME \"$root_source\" 2>/dev/null || true)\"
        [ -n \"$root_disk\" ] && [ \"$root_disk\" = \"$disk\" ] && return 0
    fi
    return 1
}

# What a person picks a disk by.  A row that says nothing but `/dev/sda' is what
# makes somebody erase the wrong disk: the same letter names the old spinning
# disk, the new enclosure and the card reader somebody left plugged in, and a
# menu of three bare device names is a menu of three identical rows.  So a row
# carries what the machine knows about the disk - the size, how it is attached,
# the name the disk gives itself, the table on it and the filesystems it already
# holds - and a disk a person recognises is a disk they do not erase by accident.
#
# Every field may be missing: a virtio disk reports no transport, a disk that was
# never partitioned reports no table, and a row with a short field is still a row
# a person can pick.
disk_details() {
    local disk=\"$1\" size bus model table contents
    size=\"$(lsblk -dbno SIZE \"$disk\" 2>/dev/null \\
        | awk '{ printf \"%d\", $1 / 1073741824 }')\"
    bus=\"$(lsblk -dno TRAN \"$disk\" 2>/dev/null | tr -d '[:space:]')\"
    # No transport is a disk that is not on a bus this kernel names - a virtio
    # disk, a loop device - and its rotation flag still says what it is.
    [ -n \"$bus\" ] || bus=\"$(lsblk -dno ROTA \"$disk\" 2>/dev/null | tr -d '[:space:]')\"
    case \"$bus\" in
        0) bus=ssd ;;
        1) bus=disk ;;
    esac
    model=\"$(lsblk -dno MODEL \"$disk\" 2>/dev/null | sed 's/[[:space:]]*$//')\"
    table=\"$(lsblk -dno PTTYPE \"$disk\" 2>/dev/null | tr -d '[:space:]')\"
    # The filesystems of the disk and of its partitions, each named once: what a
    # disk holds now is the fact a person recognises it by.
    contents=\"$(lsblk -rno FSTYPE \"$disk\" 2>/dev/null \\
        | awk 'NF && !seen[$0]++ { printf \"%s%s\", separator, $0; separator = \", \" }')\"
    printf '%s  %s GiB' \"$disk\" \"${size:-0}\"
    [ -z \"$bus\" ] || printf '  %s' \"$bus\"
    [ -z \"$model\" ] || printf '  %s' \"$model\"
    [ -z \"$table\" ] || printf '  %s' \"$table\"
    # A disk that holds nothing gets a word for it rather than an empty column:
    # the row says what the disk is, and `empty' is prose like the rest of it.
    [ -n \"$contents\" ] || contents=$\"empty\"
    printf '  %s\\n' \"$contents\"
}

# Is this partition one the medium itself is using?  A partition of the disk the
# live system runs from, or anything already mounted, is refused for the same
# reason a whole disk is: the install would write over the system it is running
# from.
is_medium_partition() {
    local part=\"$1\" parent
    [ -n \"$(lsblk -no MOUNTPOINT \"$part\" 2>/dev/null | tr -d '[:space:]')\" ] && return 0
    parent=\"$(lsblk -no PKNAME \"$part\" 2>/dev/null | head -1)\"
    [ -n \"$parent\" ] || return 1
    is_target_disk \"/dev/$parent\"
}

# What a person picks a partition by, on the screen where they name the root: the
# partition, its size, the filesystem it already carries and the label it was
# given.  Nothing here formats anything, so the filesystem is the fact that says
# \"this is the one I made\".
partition_details() {
    local part=\"$1\" size fs label
    size=\"$(lsblk -dbno SIZE \"$part\" 2>/dev/null \\
        | awk '{ printf \"%d\", $1 / 1073741824 }')\"
    fs=\"$(lsblk -no FSTYPE \"$part\" 2>/dev/null | tr -d '[:space:]')\"
    label=\"$(lsblk -no LABEL \"$part\" 2>/dev/null | sed 's/[[:space:]]*$//')\"
    printf '%s  %s GiB' \"$part\" \"${size:-0}\"
    [ -z \"$fs\" ] || printf '  %s' \"$fs\"
    [ -z \"$label\" ] || printf '  %s' \"$label\"
    printf '\\n'
}

# One menu entry is one keystroke away from the wrong disk; the name is the one
# answer that cannot be given by accident.  A wrong answer is asked again rather
# than taken as a refusal: a wizard that exits on a mistyped confirmation leaves
# the console to a shell prompt with nothing written and nothing said, which
# reads as a crash - and is what this screen did before it asked twice.
type_confirm() {
    local disk=\"$1\" wanted answer details
    wanted=\"$(basename \"$disk\")\"
    # The same description the menu showed, on the screen that erases it: this is
    # the moment to notice that the 476 GiB Samsung is not the 32 GiB stick
    # somebody meant to use.
    details=\"$(disk_details \"$disk\")\"
    while :; do
        answer=\"$(ui_input $\"Erase $wanted\" \\
            $\"$details

This ERASES $wanted and everything on it: the partition table, every filesystem and the data in them.  Type ERASE to continue.\" \"\")\" || cancel
        if [ \"$answer\" = ERASE ]; then
            return 0
        fi
        # Said in the record as well as on the screen: the reason the question is
        # back is the answer it was given, and a person who typed the word into
        # the wrong window deserves to see what arrived.
        log \"the confirmation was answered '$answer': nothing is written, asking again\"
        ui_msg $\"This screen needs ERASE, in capitals.  It was given:

    '$answer'

Nothing has been written: $wanted still holds everything it held.  Answer this
screen with the word, or leave it with Escape - leaving writes nothing.\"
    done
}
")

(define (installer-questions-lines)
  "Return the questions, in the order the wizard asks them.

Everything with a default is a default; the disk, the passphrase, the machine's
name and the user's with the password it gets are the four answers a person has
to give, root's password is the fifth, and whether the account administers the
machine is a sixth that arrives on."
  "
# --- the questions ------------------------------------------------------------
# The layout is the first answer because the two questions after it are its
# consequences: one layout asks for a disk to erase, the other for the partitions
# it mounts.
layout=\"<layout>\"
mode=\"$default_mode\"
disk=\"\"
root_part=\"\"
boot_part=\"\"
esp_part=\"\"
hostname=\"heks-linux\"
# The clock and the language default to the ones the desktop declares, so the
# wizard and the render that follows it cannot disagree; the answer replaces
# them, because it is the one fact about this machine the medium cannot know.
timezone='<timezone>'
locale='<locale>'
keymap='<keymap>'
user_name=\"<placeholder>\"
passphrase=\"\"
userpass=\"\"
# The swap file the installed system gets, in GiB.  It is an answer rather than
# a constant because the machine is the person's: 0 is a machine with no swap.
swap=\"<swap>\"
# Whether the account administers this machine.  It is a question with a default
# of yes, because the person who installs a desktop is the one who configures
# it, and an account that cannot install a package is a machine that needs
# root's password to be used.
admin=\"yes\"
rootpass=\"\"
# Where the medium's NetworkManager keeps the connections it saved: the first is
# a profile it was told to keep, the second the one it makes for a device out of
# its own defaults - which is what a machine installed over a cable has.  Both
# travel to the new system; a variable, so the spec can point it at a directory
# that is not this machine's /etc.
nm_profile_dirs='/etc/NetworkManager/system-connections /run/NetworkManager/system-connections'
extras=''
# Whether the guest tools go in.  Empty until a hypervisor is detected, and the
# question is not asked on a machine no hypervisor made: see ask_guest.
guest=''
home=''

# The first screen is not a question: it says what this is, what it will do and
# what it cannot undo.
# --- how the screens are drawn ------------------------------------------------
# A wizard is read before it is answered, and a frame of coloured glyphs is not
# what everybody reads best: a screen reader reads a line of text with nothing
# drawn around it, and a low-vision reader reads white on black better than green.
# Both answers are asked before anything else, neither changes what is installed,
# and the answer is kept beside the log so an install that stopped and is started
# again is read the same way.
ui_prefs=\"${LOG%/*}/heks-install-ui\"
plain_screens=0
contrast_screens=0
on_off() {
    if [ \"$1\" = 1 ]; then printf 'on'; else printf 'off'; fi
}
read_ui_prefs() {
    [ -r \"$ui_prefs\" ] || return 0
    if grep -qx plain \"$ui_prefs\" 2>/dev/null; then plain_screens=1; fi
    if grep -qx contrast \"$ui_prefs\" 2>/dev/null; then contrast_screens=1; fi
    return 0
}
apply_accessibility() {
    if [ \"$plain_screens\" = 1 ]; then
        ui=plain
    fi
    if [ \"$contrast_screens\" = 1 ] && [ -r <theme_contrast> ]; then
        DIALOGRC=<theme_contrast>
        export DIALOGRC
    fi
    install -d -m 755 \"${ui_prefs%/*}\"
    : > \"$ui_prefs\"
    if [ \"$plain_screens\" = 1 ]; then printf 'plain\\n' >> \"$ui_prefs\"; fi
    if [ \"$contrast_screens\" = 1 ]; then printf 'contrast\\n' >> \"$ui_prefs\"; fi
    if [ \"$ui\" = plain ]; then
        log 'the screens are plain text, one line per question'
    else
        log 'the screens are boxed'
    fi
    if [ \"$contrast_screens\" = 1 ]; then
        log 'high contrast is on: white ink on black, no colour'
    fi
}

ask_accessibility() {
    local chosen
    read_ui_prefs
    screen $\"The screens\"
    chosen=\"$(ui_checklist \"$screen_title\" \\
        $\"How should these screens be drawn?  Nothing here changes what is installed.\" \\
        plain $\"Plain text: one line per question, no boxes\" \\
            \"$(on_off \"$plain_screens\")\" \\
        contrast $\"High contrast: white ink on black\" \\
        \"$(on_off \"$contrast_screens\")\")\" || cancel
    case \" $chosen \" in *\" plain \"*) plain_screens=1 ;; *) plain_screens=0 ;; esac
    case \" $chosen \" in *\" contrast \"*) contrast_screens=1 ;; *) contrast_screens=0 ;; esac
    apply_accessibility
}

ask_welcome() {
    ui_msg $\"Welcome to Heks GNU/Linux.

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

The medium can also leave the new system ready with the rest of the projects,
the package sets, the applications the desktop's keys open and the editor, if you
want them - that list comes before anything is written.

Moving around: Enter takes an answer, Tab and the arrow keys move between fields,
and Escape leaves the question.  Leaving before the last screen writes nothing -
the screen says so - and after it the disk is being written and the install stops
where it is.  The last screen can take you back to the questions instead, so a
host name typed wrong costs one screen rather than the whole wizard.

Nothing on this screen needs a mouse, and nothing is hidden: Ctrl+Alt+F2 is a
shell on this medium, and the whole record of an install is written to
$LOG as it happens.

Lost?  Type heks-help in a shell: it opens the quickstart this medium carries.\"
}

main_menu() {
    local choice
    choice=\"$(ui_menu $\"Heks GNU/Linux\" \\
        $\"Install the desktop on this machine, or work from the medium first.\" \\
        install $\"Guided install: this wizard picks the disk, you answer the rest\" \\
        manual $\"A fully manual install: fdisk or cfdisk, then unpack it yourself\" \\
        shell $\"A shell on the live medium\" \\
        reboot $\"Reboot\")\" || cancel
    case \"$choice\" in
        install) ;;
        manual) manual_guide; exec bash -li ;;
        shell) exec bash -li ;;
        reboot) reboot ;;
    esac
}

# The fourth door, and the one that does nothing for anybody: the manual install
# is the same disk work this wizard does, typed by hand.  The commands are named
# because the alternative is a person guessing, and the guide is named because
# those commands have a page with the escape hatches in it.
manual_guide() {
    ui_msg $\"A fully manual install.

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
installation page is the long version of the four steps above.\"
}

ask_layout() {
    local choice
    screen $\"The layout\"
    # The items are written into this script rather than built from a variable:
    # a label is a sentence, and a menu handed \"$items\" splits it at every
    # space - the one thing the menus in here must never do.
    choice=\"$(ui_menu \"$screen_title\" \\
        $\"What should the installed system look like?  The first two write a partition table of their own and erase everything on the disk you pick; the third mounts partitions you made yourself and writes nothing.\" \\
        <layout_items>)\" || cancel
    layout=\"$choice\"
    # Every run asks exactly one of \"the disk\" and \"the partitions\": the count
    # is the list minus the half of that question this layout does not ask.  Once
    # per run, not once per pass: coming back here from the summary is a second
    # answer to the same question, not a shorter wizard.
    if [ \"$layout_counted\" = 0 ]; then
        ask_total=$((ask_total - 1))
        layout_counted=1
    fi
    log \"the layout: $layout\"
}

# The partitions of a machine whose disk was already laid out: which one is the
# root, which one holds /boot, and on UEFI which one is the EFI System Partition.
# Nothing is formatted here, so the screen shows the filesystem each one already
# carries - the person recognises the one they made.
ask_partitions() {
    local line tag label answer chosen
    local -a items=()
    while read -r line; do
        [ -n \"$line\" ] || continue
        tag=\"${line%% *}\"
        if is_medium_partition \"$tag\"; then
            log \"refuse a partition this medium is using: $tag\"
            continue
        fi
        label=\"$(partition_details \"$tag\")\"
        items+=(\"$tag\" \"$label\")
    done <<EOF
$(lsblk -rpno NAME,FSTYPE,TYPE | awk '$3 == \"part\" { printf \"%s %s\\n\", $1, $2 }')
EOF
    if [ ${#items[@]} -eq 0 ]; then
        die 'no formatted partition to install on: lay the disk out in a shell first (cfdisk, fdisk, mkfs)'
    fi
    screen $\"Which partition is /\"
    answer=\"$(ui_menu \"$screen_title\" \\
        $\"The root filesystem: the partition you made for /, already formatted.  Nothing on these screens formats or erases it.\" \\
        \"${items[@]}\")\" || cancel
    root_part=\"$answer\"
    screen $\"Which partition is /boot\"
    # The root a moment ago, named by its own details: the screen is where a
    # person notices they picked the 40 GiB disk and not the 1 TiB one.
    answer=\"$(ui_menu \"$screen_title\" \"$(printf '%s\\n\\n%s' \\
        $\"The partition that holds the kernel and initramfs: it is mounted at /boot, inside the root you just chose.\" \\
        \"$(partition_details \"$root_part\")\")\" \\
        \"${items[@]}\")\" || cancel
    boot_part=\"$answer\"
    if [ \"$mode\" = uefi ]; then
        screen $\"Which partition is the ESP\"
        answer=\"$(ui_menu \"$screen_title\" \\
            $\"The EFI System Partition: FAT32, and the firmware boots from it.\" \\
            \"${items[@]}\")\" || cancel
        esp_part=\"$answer\"
    fi
    for chosen in \"$root_part\" \"$boot_part\" \"${esp_part:-}\"; do
        [ -n \"$chosen\" ] || continue
        [ -b \"$chosen\" ] || die \"$chosen is not a block device\"
    done
    [ \"$root_part\" != \"$boot_part\" ] \\
        || die \"$root_part cannot be both the root and /boot\"
    [ -z \"$esp_part\" ] || { [ \"$esp_part\" != \"$root_part\" ] \\
        && [ \"$esp_part\" != \"$boot_part\" ]; } \\
        || die \"$esp_part is already the root or /boot\"
    log \"the partitions: / on $root_part, /boot on $boot_part${esp_part:+, ESP on $esp_part}\"
}

# The swap file.  It is one screen with a default, because the size is the one
# number in this wizard a person may have an opinion about, and 0 is a real
# answer: a machine with memory to spare does not need one.
ask_swap() {
    local answer
    screen $\"The swap file\"
    while :; do
        answer=\"$(ui_input \"$screen_title\" \\
            $\"The swap file the new system gets, in GiB.  0 is a machine with no swap.

It is /swap on the root filesystem and it starts at boot from fstab.  It is not configured for hibernation: resuming from a swap file needs the file's own offset on the kernel command line, and that offset changes the day the file is remade.\" \"$swap\")\" \\
            || cancel
        if printf '%s' \"$answer\" | grep -Eq '^[0-9]+$' && [ \"$answer\" -le 1024 ]; then
            swap=\"$answer\"
            log \"the swap file: ${swap} GiB\"
            return 0
        fi
        ui_msg $\"'$answer' is not a size.

Whole gibibytes, as digits: 4 is four, 0 is no swap at all.\"
    done
}

ask_mode() {
    local choice
    screen $\"Firmware\"
    choice=\"$(ui_menu \"$screen_title\" \\
        $\"This machine booted from $default_mode.  The disk is laid out for the firmware it booted from.\" \\
        \"$default_mode\" \"$(mode_label \"$default_mode\")\" \\
        \"$other_mode\" \"$(mode_label \"$other_mode\")\")\" || cancel
    mode=\"$choice\"
}

ask_disk() {
    local tag line choice size_gib
    local -a items=()
    while read -r line; do
        [ -n \"$line\" ] || continue
        if is_target_disk \"$line\"; then
            log \"refuse the disk this medium runs from: $line\"
            continue
        fi
        tag=\"$(basename \"$line\")\"
        # The row is the disk's own name and its own details, worked out as the
        # list is built: a description rendered once and repeated would be read
        # as a fact about every disk in the menu.  A tag and a label are two
        # arguments, kept as two array elements: the description has spaces in
        # it, and a menu handed one long string splits it at every one, which is
        # a screen asking between \"GiB\" and \"sata\" instead of between disks.
        items+=(\"$tag\" \"$(disk_details \"$line\")\")
    done <<EOF
$(lsblk -dpno NAME)
EOF
    if [ ${#items[@]} -eq 0 ]; then
        die 'no disk to install on: attach one, or free the one this medium runs from'
    fi
    # A disk too small is not a choice, it is a trap: the encrypted layout needs
    # room for the system before there is room for anything of yours.  Asking
    # again costs one screen; finding out two minutes into the copy costs the
    # installer and the disk.
    screen $\"Where should it live?\"
    while :; do
        # No SC2086: the array is what keeps one disk's description one argument.
        choice=\"$(ui_menu \"$screen_title\" \\
            $\"The whole disk is used: everything on it is erased.

Size, bus, model, table and contents are what the machine reports about each disk.\" \\
            \"${items[@]}\")\" || cancel
        disk=\"/dev/$choice\"
        [ -b \"$disk\" ] || die \"$disk is not a block device\"
        size_gib=\"$(lsblk -dbno SIZE \"$disk\" 2>/dev/null \\
            | awk '{ printf \"%d\", $1 / 1073741824 }')\"
        if [ \"${size_gib:-0}\" -lt 8 ]; then
            ui_msg $\"$disk is ${size_gib:-0} GiB.

The encrypted BTRFS layout needs at least 8 GiB before there is room for the
system, so this disk cannot hold it.  Choose another one.\"
            continue
        fi
        if [ \"${size_gib:-0}\" -lt 20 ]; then
            ui_msg $\"$disk is ${size_gib} GiB.

The system fits and little else will: the desktop's own packages are a few
gigabytes.  The install is not stopped, it is just going to be a small machine.\"
        fi
        log \"the target is $disk (${size_gib:-0} GiB)\"
        break
    done
}

# The network, before anything is written: a machine that is already online - a
# cable, usually - has nothing to answer here, and one that is not is offered
# the interfaces it actually has.  Nothing about the install depends on this
# answer except the two phases that fetch: the stores and the extras.
ask_network() {
    local -a items=()
    local device type choice
    # Counted before the questions it may not ask: a machine that is already
    # online skips this screen, and the ones after it still know where they are.
    screen $\"The internet\"
    if network_ready; then
        log 'the machine is already on the network'
        return 0
    fi
    if ! command -v nmcli >/dev/null 2>&1; then
        ui_msg $\"This medium carries no NetworkManager, so the wizard cannot bring a network up for you.

Everything except the desktop stores installs without one: carry on, or set it up
in a shell (ip link, dhcpcd) and the wizard will use it.\"
        return 0
    fi
    while read -r device type; do
        [ -n \"$device\" ] || continue
        items+=(\"$device\" \"$device ($type)\")
    done <<EOF
$(net_interfaces)
EOF
    if [ ${#items[@]} -eq 0 ]; then
        ui_msg $\"No wired and no wireless interface on this machine.

Everything except the desktop stores installs without a network.\"
        return 0
    fi
    while :; do
        choice=\"$(ui_menu \"$screen_title\" \\
            $\"Everything except the desktop stores installs without a network.  Bring one up first?

A wireless network asks for its name and password; a cable only has to be plugged in.\" \\
            \"${items[@]}\" skip 'Carry on without a network')\" || choice=skip
        [ \"$choice\" = skip ] && return 0
        case \"$(interface_type \"$choice\")\" in
            wifi)
                join_wifi \"$choice\" || continue
                ;;
            *)
                join_ethernet \"$choice\"
                ;;
        esac
        if wait_for_network; then
            log \"the network is up on $choice\"
            ui_msg $\"The machine is on the network.

The stores and the extras will be fetched during the install; the connection
travels to the new system as well, so the machine is online when it boots.\"
            return 0
        fi
        ui_msg $\"$choice has no address yet.

Check the cable, or pick the interface again - a wireless network is asked for
its name and its password.  Carrying on without a network is also an answer:
everything except the desktop stores installs offline.\"
    done
}

ask_passphrase() {
    local first second
    screen $\"Encryption\"
    while :; do
        first=\"$(ui_password \"$screen_title\" \\
            $\"Passphrase for the disk.  It is asked once, at boot, and typed there with a US keyboard: use letters and digits you can find blind.\")\" \\
            || cancel
        if [ \"${#first}\" -lt 8 ]; then
            ui_msg $\"The passphrase is shorter than 8 characters.\"
            continue
        fi
        second=\"$(ui_password $\"Encryption\" $\"The same passphrase again.\")\" \\
            || cancel
        [ \"$first\" = \"$second\" ] && break
        ui_msg $\"The two passphrases differ.\"
    done
    passphrase=\"$first\"
    # A file only its owner can read, and never a command line.
    keyfile=\"$(mktemp /tmp/heks-key.XXXXXX)\"
    ( umask 077; printf '%s' \"$passphrase\" > \"$keyfile\" )
    passphrase=\"\"
}

# The clock and the language: the two facts about a machine that the medium
# cannot know.  The payload carries the values the image was built with, and a
# wizard that left them there would put every machine in one city speaking one
# language.  Both answers are checked before they are taken - the timezone by its
# shape and then against the zone database, the language by the shape of a locale
# name - because a typo here is a machine whose clock is wrong and whose programs
# have no language, and neither says a word until it boots.  The shape check
# comes first because the answer becomes a link target inside the new system.
# --- picking from a list ------------------------------------------------------
# The three answers that are chosen rather than typed: the zone the clock keeps,
# the language the system speaks and the layout the keyboard has.  All come from
# a list the machine already carries - /usr/share/zoneinfo/zone.tab,
# `locale -a' and /usr/share/kbd/keymaps - and all are asked as a filter and then
# a menu, because four hundred zones read as a list of four hundred is a question
# nobody answers well.  The answer is the same string a typed one used to be, so
# nothing downstream knows the difference.
#
# shortcut: the filter is a substring match and the menu is capped by nothing:
# a medium whose kbd carries a thousand maps is a menu somebody narrows first.
# Revisit if a person ever has to scroll to find a zone they know.

# timezone_candidates: every zone the database names, one per line.
timezone_candidates() {
    # The table is the database's own list: comments, then country,
    # coordinates, the zone name and the city.  Sorting it is what makes the
    # menu an order a person can read rather than the order a publisher wrote.
    awk -F'\\t' '!/^#/ && NF >= 3 { print $3 }' /usr/share/zoneinfo/zone.tab \
        | sort -u
}

# locale_candidates: every language the machine can speak, as ll_CC, one per
# line - the form the answer is checked as and the form locale.conf gets.
locale_candidates() {
    # `locale -a' is the machine's own list and not a copy of one somebody has to
    # maintain: glibc-locales puts the prebuilt set in the archive and glibc
    # prints it, each name with its codeset after a dot.  Only the UTF-8 ones are
    # offered, because what is written to locale.conf is `$locale.UTF-8': a locale
    # without that variant is a language no program on the installed machine can
    # resolve.  The shape filter is the check the answer is given, so a name the
    # screen would refuse is never a row the menu offers.
    locale -a 2>/dev/null \
        | sed -n 's/\\.utf8$//p; s/\\.UTF-8$//p' \
        | grep -E '^[a-z][a-z]_[A-Z][A-Z]$' \
        | sort -u
}

# keymap_candidates: every layout kbd carries, by the name it is asked for.
keymap_candidates() {
    find /usr/share/kbd/keymaps -name '*.map*' 2>/dev/null \
        | sed 's|.*/||; s|\\.map.*$||' \
        | sort -u
}

# pick_from_list TITLE PROMPT FILTER DEFAULT CANDIDATE...
#
# Prints the choice, or fails when the person leaves.  The filter narrows what
# the menu shows, an empty filter shows everything, and a filter that matches
# exactly one thing is the answer without a second question.  `search' is the
# menu's first row: it is not a candidate, and no zone, language or keymap is
# named it.
pick_from_list() {
    local title=\"$1\" prompt=\"$2\" filter=\"$3\" default=\"$4\"
    shift 4
    local all=(\"$@\") matches rows choice
    while :; do
        matches=\"$(printf '%s\n' \"${all[@]}\" \
            | { if [ -n \"$filter\" ]; then grep -iF -- \"$filter\" || true; else cat; fi; })\"
        rows=\"$(printf '%s\n' \"$matches\" | grep -c . || true)\"
        case \"$rows\" in
            0)
                ui_msg \"$(printf $\"Nothing here matches %s.\" \"$filter\")\" || return 1
                filter=\"$(ui_input \"$title\" \\
                    $\"Type part of a name to narrow the list.\" \"$default\")\" || return 1
                ;;
            1)
                printf '%s\n' \"$matches\"
                return 0
                ;;
            *)
                # One row to search again, then the matches: each candidate is
                # its own label, because the name is what the answer is.
                local rows_args=()
                for choice in $matches; do
                    rows_args+=(\"$choice\" \"$choice\")
                done
                choice=\"$(ui_menu \"$title\" \
                    \"$(printf $\"%s (%s matches)\" \"$prompt\" \"$rows\")\" \
                    search $\"Narrow the list\" \"${rows_args[@]}\")\" || return 1
                case \"$choice\" in
                    search)
                        filter=\"$(ui_input \"$title\" \
                            $\"Type part of a name to narrow the list; an empty one keeps it whole.\" \\
                            \"$filter\")\" || return 1
                        ;;
                    *)
                        printf '%s\n' \"$choice\"
                        return 0
                        ;;
                esac
                ;;
        esac
    done
}

# --- the clock and the keyboard -----------------------------------------------
# The answer is a name the machine has to know: a zone from the database it will
# link /etc/localtime into, a layout the console and the session both take.  The
# list is the database's, so an answer that is in it is an answer that works.
ask_timezone() {
    local answer
    screen $\"The clock\"
    if [ -r /usr/share/zoneinfo/zone.tab ]; then
        answer=\"$(pick_from_list \"$screen_title\" \
            $\"Which zone is this machine in?\" \"\" \"$timezone\" \
            $(timezone_candidates))\" || cancel
    else
        # A medium without the table has no list to offer: the question is the
        # one this used to be, and the answer is checked the way it was.
        answer=\"$(ui_input \"$screen_title\" \
            \"The timezone this machine is in, as the zone database names it: Europe/Amsterdam, America/Sao_Paulo, Asia/Tokyo.  UTC is a clock that never moves.

A wrong answer is a wrong hour, not a broken machine.\" \"$timezone\")\" || cancel
    fi
    while :; do
        if printf '%s' \"$answer\" | grep -Eq '^[A-Za-z][A-Za-z0-9_+-]*(/[A-Za-z0-9_+-]+)*$' &&
            [ -e \"/usr/share/zoneinfo/$answer\" ]; then
            timezone=\"$answer\"
            log \"the clock: $timezone\"
            return 0
        fi
        ui_msg $\"'$answer' is not a timezone.

The list is /usr/share/zoneinfo, and a name there is a continent and a city:
Europe/Amsterdam, America/Sao_Paulo, Asia/Tokyo - or UTC for a clock that never
moves.\"
        answer=\"$(ui_input \"$screen_title\" \
            \"The timezone this machine is in, as the zone database names it.\" \\
            \"$timezone\")\" \\
            || cancel
    done
}


ask_locale() {
    local answer
    screen $\"The language\"
    if [ -n \"$(locale_candidates | head -n 1)\" ]; then
        answer=\"$(pick_from_list \"$screen_title\" \\
            $\"Which language does this machine speak?\" \"\" \"$locale\" \\
            $(locale_candidates))\" || cancel
    else
        # A medium whose glibc carries nothing but C has no list to offer, and
        # the question is the one this used to be.
        answer=\"$(ui_input \"$screen_title\" \\
            $\"The language the system speaks, as a locale name: a lowercase language, an underscore and a capitalised country.  $locale is what this desktop is built for.

It is written to /etc/locale.conf with .UTF-8 after it, which is what every program reads.\" \"$locale\")\" \\
            || cancel
    fi
    while :; do
        if printf '%s' \"$answer\" | grep -Eq '^[a-z][a-z]_[A-Z][A-Z]$'; then
            locale=\"$answer\"
            log \"the language: $locale\"
            # The rest of the wizard is in the language just chosen: bash asks
            # gettext again for every `$\"...\"' it reaches, and these three are
            # the ones that were drawn before the answer existed.
            export LANG=\"$locale.UTF-8\" LC_MESSAGES=\"$locale.UTF-8\"
            export LANGUAGE=\"${locale%%_*}\"
            backtitle=$\"Heks GNU/Linux installer\"
            screen_title=$\"Heks GNU/Linux ($ask_count/$ask_total)\"
            keys_hint=$\"Tab = move   Enter = take it   Esc = leave\"
            return 0
        fi
        ui_msg $\"'$answer' is not a locale.

Two lowercase letters, an underscore and two capitals: nl_NL, en_US, de_DE,
pt_PT.\"
    done
}

# The console's keymap: Void takes it from `KEYMAP' in /etc/rc.conf, and the
# session's layout from this tree's own settings, so the answer is checked
# against the keymaps the system actually carries and written in both places.
# The name is a file under /usr/share/kbd/keymaps, two or three directories
# down - i386/qwerty/us.map.gz, mac/... - which is why the check is a glob and
# not a list of layouts somebody wrote down here.
keymap_exists() {
    local candidate
    for candidate in /usr/share/kbd/keymaps/\"$1\".map* \\
                     /usr/share/kbd/keymaps/*/\"$1\".map* \\
                     /usr/share/kbd/keymaps/*/*/\"$1\".map* \\
                     /usr/share/kbd/keymaps/*/*/*/\"$1\".map*; do
        [ -e \"$candidate\" ] && return 0
    done
    return 1
}

ask_keymap() {
    local answer
    screen $\"The keyboard\"
    if [ -d /usr/share/kbd/keymaps ] && [ -n \"$(keymap_candidates | head -n 1)\" ]; then
        answer=\"$(pick_from_list \"$screen_title\" \
            $\"Which layout does this keyboard have?\" \"\" \"$keymap\" \
            $(keymap_candidates))\" || cancel
    else
        # A medium that carries no keymaps has no list to offer, and the question
        # is the one this used to be.
        answer=\"$(ui_input \"$screen_title\" \
            \"The layout of this keyboard, as kbd names it: us, fr, de, es, pt-latin1.\" \\
            \"$keymap\")\" \\
            || cancel
    fi
    while :; do
        if printf '%s' \"$answer\" | grep -Eq '^[a-z0-9][a-z0-9_-]*$' &&
            keymap_exists \"$answer\"; then
            keymap=\"$answer\"
            log \"the keyboard: $keymap\"
            return 0
        fi
        ui_msg $\"'$answer' is not a keymap.

The list is /usr/share/kbd/keymaps, and a name there is the layout's own:
us, fr, de, es, pt-latin1.\"
        answer=\"$(ui_input \"$screen_title\" \
            \"The layout of this keyboard, as kbd names it.\" \"$keymap\")\" || cancel
    done
}

ask_identity() {
    local first second answer
    screen $\"Hostname\"
    while :; do
        answer=\"$(ui_input \"$screen_title\" \\
            $\"The name this machine answers to: letters, digits, dots and dashes.\" \"$hostname\")\" \\
            || cancel
        # The hostname becomes /etc/hostname, the settings the desktop render
        # reads, and a line in the resolver's file: a shape it cannot have is a
        # machine that introduces itself as nothing.
        if printf '%s' \"$answer\" | grep -Eq '^[A-Za-z0-9][A-Za-z0-9.-]*$' &&
            [ \"${#answer}\" -le 253 ]; then
            hostname=\"$answer\"
            break
        fi
        ui_msg $\"'$answer' is not a hostname.

Letters, digits, dots and dashes, starting with a letter or a digit:
heks-linux, box, workstation.local.\"
    done
    while :; do
        answer=\"$(ui_input $\"User\" \\
            $\"The account the desktop was rendered for: lowercase letters, digits, underscore and dash.\" \"$placeholder_user\")\" \\
            || cancel
        # The account name is a path, a command line and the owner of the
        # settings the render reads; the shape is the one useradd accepts.
        if printf '%s' \"$answer\" | grep -Eq '^[a-z_][a-z0-9_-]*$' &&
            [ \"${#answer}\" -le 32 ]; then
            user_name=\"$answer\"
            break
        fi
        ui_msg $\"'$answer' is not a user name.

Lowercase letters, digits, underscore and dash, starting with a letter or an
underscore, at most 32 characters: joe, joe_b, heks-1.\"
    done
    while :; do
        first=\"$(ui_password $\"User password\" $\"Password for $user_name.\")\" \\
            || cancel
        if [ -z \"$first\" ]; then
            ui_msg $\"An empty password is not a password.\"
            continue
        fi
        second=\"$(ui_password $\"User password\" $\"The same password again.\")\" \\
            || cancel
        [ \"$first\" = \"$second\" ] && break
        ui_msg $\"The two passwords differ.\"
    done
    userpass=\"$first\"
    home=\"/home/$user_name\"
}

# Whether that account administers the machine.  It is the one question here
# whose answer is a permission, so it is asked in the open rather than decided
# for somebody: yes puts the account in wheel and writes the %wheel rule into
# sudoers' include directory, which are the two halves of one right and are
# written together or not at all.  sudo still asks for the account's own password
# - the rule is not a NOPASSWD one - because an administration right that never
# asks is a machine anybody at the keyboard can change.
ask_admin() {
    local choice
    screen $\"Administration\"
    choice=\"$(ui_menu \"$screen_title\" \\
        $\"Should $user_name administer this machine?

Yes is what a desktop's owner wants: sudo runs from the first login, and it asks
for $user_name's own password - the one typed a moment ago - every time.

No leaves root's password as the only way in.  Either way the account gets the
device groups its hardware needs, and either way nothing here is passwordless.\" \\
        yes 'Yes: sudo, with the account password' \\
        no 'No: only root changes the system')\" || cancel
    admin=\"$choice\"
    log \"administration for $user_name: $admin\"
}

# Root's own account.  The desktop account administers the machine through sudo,
# so this is not what makes the machine usable - it is what makes it reachable
# when that account cannot log in.  The rootfs carries void-mklive's default
# (`voidlinux'), which is a published password and so not one at all: the
# installer replaces it with one only this machine knows.
ask_rootpass() {
    local first second
    screen $\"Root account\"
    while :; do
        first=\"$(ui_password \"$screen_title\" \\
            $\"Password for root.  The desktop account administers this machine through sudo; this one is the way back in when that account cannot log in.

It is typed here rather than left as the image carries it: void-mklive sets root to the published password voidlinux, which is not a password at all on a machine anybody can reach a console of.\")\" \\
            || cancel
        if [ -z \"$first\" ]; then
            ui_msg $\"An empty password is not a password.\"
            continue
        fi
        second=\"$(ui_password $\"Root account\" $\"The same password again.\")\" \\
            || cancel
        [ \"$first\" = \"$second\" ] && break
        ui_msg $\"The two passwords differ.\"
    done
    rootpass=\"$first\"
}

# The extras are one screen: space toggles, Enter accepts, and the defaults are
# the ones the next phase can do without pulling a gigabyte.
ask_extras() {
    screen $\"A few last things\"
    extras=\"$(ui_checklist \"$screen_title\" \\
        $\"What else should the new system be ready with?

The first is the cheap one; the three below it pull from the network, and the
account's password is asked again by sudo while they run.\" \\
        <extras_checklist>)\" || extras=''
}

# A guest is a desktop with three things missing - the clipboard and the display
# size the host is told about, the clock, and a shutdown the host can ask for -
# and every hypervisor ships a program for them.  The question is asked only on
# a machine that is somebody's guest, and it is asked here rather than among the
# extras because it is not an extra: it needs the network and nothing else, not
# the stores the checklist above waits for.
ask_guest() {
    local kind name packages choice
    screen $\"The virtual machine\"
    kind=\"$(detect_virtual_machine)\"
    [ -n \"$kind\" ] || return 0
    name=\"$(virtual_machine_name \"$kind\")\"
    packages=\"$(virtual_machine_packages \"$kind\")\"
    if [ -z \"$packages\" ]; then
        ui_msg $\"This machine is a $name guest, and this tree knows no package
that makes it a better one.

The guest tools for this hypervisor are the vendor's own archive rather than a
package, so there is nothing here to install.  Everything else about the install
is the same.\"
        return 0
    fi
    choice=\"$(ui_menu \"$screen_title\" \\
        $\"This machine is a $name guest.

The guest tools are what makes a guest comfortable: the clipboard and the
display size the host is told about, the clock kept in step with it, and a
shutdown the host can ask for.  The packages are $packages, installed after the
disk is written; without a network they are skipped, and:
    maak install-vm-guest
installs them later.\" \\
        yes 'Yes: install them' \\
        no 'No: leave this machine bare')\" || cancel
    guest=\"$choice\"
    log \"this machine is a $name guest: guest tools $guest\"
}

# The plan, as the last two screens show it: one label and the value it names per
# line.  It is built rather than written into the prompt, so a translator gets
# the words and the script keeps the substitutions - a translated block with a
# command substitution in the middle of it is a translator editing the script.
plan_block() {
    local target_line
    # The target, named the way the menu named it: a disk with everything the
    # machine reports about it - this is the screen where noticing that it is the
    # wrong disk still costs nothing - or the partitions a person chose.
    target_line=\"$(partition_summary)\"
    if [ \"$layout\" != existing ]; then
        target_line=\"$(disk_details \"$disk\")\"
    fi
    printf '%-13s %s\\n' $\"Layout:\" \"$(layout_label \"$layout\")\"
    printf '%-13s %s\\n' $\"Firmware:\" \"$mode\"
    printf '%-13s %s\\n' $\"Target:\" \"$target_line\"
    printf '%-13s %s\\n' $\"Swap file:\" \"${swap} GiB\"
    printf '%-13s %s\\n' $\"Hostname:\" \"$hostname\"
    printf '%-13s %s\\n' $\"User:\" \"$user_name\"
}

ask_summary() {
    local network_note='' guest_line choice
    screen $\"The plan\"
    # The one caveat a plan can carry: without a network the stores and the
    # desktop are the first boot's job, not this screen's.
    if ! network_ready; then
        network_note=\"$(printf '%s\\n' \\
            $\"No network here: the install finishes without it, and the stores and the desktop are set up after the first boot, with heks-setup.\")\"
    fi
    # The guest tools are on the summary only when there is a hypervisor to want
    # them: a line saying \"not a virtual machine\" on a laptop is a line that
    # makes a person wonder what they answered.
    guest_line=''
    if [ \"$guest\" = yes ]; then
        guest_tools=\"$(virtual_machine_name \"$(detect_virtual_machine)\")\"
        guest_line=\"$(printf '%-13s %s\\n' $\"Guest tools:\" \"$guest_tools\")\"
    fi
    choice=\"$(ui_menu \"$screen_title\" \"$(
        printf '%s\\n\\n' $\"Install with this plan?\"
        plan_block
        printf '%-13s %s\\n' $\"Timezone:\" \"$timezone\"
        printf '%-13s %s\\n' $\"Locale:\" \"$locale\"
        printf '%-13s %s\\n' $\"Keyboard:\" \"$keymap\"
        printf '%-13s %s\\n' $\"Admin:\" \"$admin\"
        printf '%-13s %s\\n' $\"Also:\" \"${extras:-nothing else}\"
        [ -z \"$guest_line\" ] || printf '%s' \"$guest_line\"
        if [ \"$layout\" = existing ]; then
            printf '%s\\n' \\
                $\"Nothing is formatted and nothing is erased: the partitions are yours.\"
        else
            printf $\"Everything on %s is destroyed.\\n\" \"$disk\"
        fi
        [ -z \"$network_note\" ] || printf '\\n%s\\n' \"$network_note\"
    )\" \\
        install $\"Write the disk: the plan above is what it gets\" \\
        change $\"Change an answer: back to the questions, nothing written yet\" \\
        quit $\"Quit: nothing is written\")\" || cancel
    case \"$choice\" in
        install) return 0 ;;
        change) log 'the plan was not confirmed: the questions are asked again'
                return 1 ;;
        quit) cancel ;;
    esac
}
")

(define (installer-preflight-lines)
  "Return the questions asked before the first byte of the disk changes.

Three of them, and each one is a failure this installer has met: a payload that
cannot be read, which is a disk erased for nothing; a disk with something
mounted on it, which is a `wipefs' that succeeds while the kernel goes on
serving the old data from its cache; and a target too small for the system it is
about to receive, which is a copy that stops halfway.

They are here, in the phases before the disk's, because the value of a check is
what it costs when it fails.  Before the write it costs a screen; after it costs
the machine."
  "
# --- before the disk ----------------------------------------------------------
# The size a payload takes once it is unpacked.  An xz payload says so in its own
# index, which is a seek rather than a read; anything else - another
# compression, or none, which is what a tree-built medium carries - is counted by
# its own length.
payload_unpacked_size() {
    local bytes=''
    if [ -r \"$payload\" ] && command -v xz >/dev/null 2>&1; then
        bytes=\"$(xz --robot --list \"$payload\" 2>/dev/null \\
            | awk -F'\\t' '$1 == \"totals\" { print $5; exit }')\"
    fi
    if [ -z \"$bytes\" ] && [ -r \"$payload\" ]; then
        bytes=\"$(stat -c %s \"$payload\" 2>/dev/null)\"
    fi
    printf '%s\\n' \"${bytes:-0}\"
}

# A number of bytes as a person reads it: the units in the log are the ones the
# screens use, so `4.2 GiB' here and `32 GiB' in the disk menu mean the same
# thing.
size_label() {
    awk -v bytes=\"${1:-0}\" 'BEGIN {
        if (bytes >= 1073741824) printf \"%.1f GiB\", bytes / 1073741824
        else if (bytes >= 1048576) printf \"%.0f MiB\", bytes / 1048576
        else printf \"%d bytes\", bytes
    }'
}

# The system this medium carries is readable, is a tarball, and holds the parts
# the install goes on to use - checked in one pass over it, because a listing of
# a couple of gigabytes is a read and three listings are three reads.  The
# failure this prevents is the worst shape a failure can have: a disk erased, and
# then the system that was going to go on it turns out to be unreadable.
payload_check() {
    local listing entries needed
    [ -r \"$payload\" ] || die \"the installed system is not on this medium ($payload)\"
    listing=\"$(mktemp \"${TMPDIR:-/tmp}/heks-payload.XXXXXX\")\"
    if ! tar -tf \"$payload\" >\"$listing\" 2>/dev/null; then
        rm -f \"$listing\"
        die \"the system on this medium cannot be read as a tarball
($payload): the medium is damaged - write it again.\"
    fi
    entries=\"$(wc -l <\"$listing\")\"
    # A directory is listed with its trailing slash by every tar that makes one,
    # so the two spellings are the same answer.
    for needed in ./etc ./usr ./boot ./usr/local/bin/heks-setup; do
        if ! grep -qx -- \"$needed\" \"$listing\" &&
            ! grep -qx -- \"$needed/\" \"$listing\"; then
            rm -f \"$listing\"
            die \"the system on this medium has no $needed in it
The medium is incomplete: write it again.\"
        fi
    done
    rm -f \"$listing\"
    log \"the payload reads: $(size_label \"$(payload_unpacked_size)\"), $entries files\"
}

# Nothing of the target may be in use.  The disk menu refuses the disk this
# medium is running from; this refuses one somebody is using - mounted in another
# console while the questions were answered, or holding a swap partition - and
# says which mountpoint it saw, because `wipefs' on a mounted device does not
# fail: it succeeds, and the kernel keeps serving the mount from a table that is
# no longer on the disk.
target_check() {
    local device=\"$1\" mounted mounted_in
    mounted_in=\"$(lsblk -no MOUNTPOINT \"$device\" 2>/dev/null \\
        | grep -v '^[[:space:]]*$' | head -1 || true)\"
    if [ -n \"$mounted_in\" ]; then
        die \"$device is in use: something from it is mounted at $mounted_in
Unmount it (umount -R \"$mounted_in\") in another console, then run
heks-install again.  Nothing on the disk has been written.\"
    fi
    if command -v swapon >/dev/null 2>&1 &&
        swapon --show=NAME --noheadings 2>/dev/null | grep -q \"^$device\"; then
        die \"$device holds a swap partition that is in use
Turn it off (swapoff -a) in another console, then run heks-install again.
Nothing on the disk has been written.\"
    fi
    log \"nothing of $device is mounted or in use\"
}

# The target has to hold what is coming.  The number is the payload unpacked,
# plus the swap file, plus a gigabyte of room, and it is compared against what
# the layout leaves for the root filesystem rather than against the whole disk:
# an encrypted UEFI disk gives two gigabytes to the ESP and /boot before the
# system gets a byte.  A machine that is short is refused here, with both
# numbers, instead of stopping in the middle of a copy an hour from now.
room_check() {
    local device=\"$1\" wanted available needed
    wanted=\"$(payload_unpacked_size)\"
    available=\"$(lsblk -dbno SIZE \"$device\" 2>/dev/null | head -1)\"
    if [ -z \"$available\" ]; then
        log \"the size of $device cannot be read: the room is not checked\"
        return 0
    fi
    if [ \"$layout\" != existing ]; then
        case \"$mode\" in
            uefi) available=$((available - 2147483648)) ;;
            *) available=$((available - 1073741824)) ;;
        esac
    fi
    needed=$((wanted + swap * 1073741824 + 1073741824))
    if [ \"$available\" -lt \"$needed\" ]; then
        die \"$target_label leaves $(size_label \"$available\") for the system
and this medium's is $(size_label \"$wanted\") unpacked.  The swap file alone is
${swap} GiB.  Use a bigger disk, a smaller swap file, or the unencrypted layout
- which gives /boot one gigabyte instead of two.  Nothing has been written.\"
    fi
    log \"the room: $(size_label \"$available\") for $(size_label \"$wanted\") and ${swap} GiB\"
}
")

(define (installer-proof-lines)
  "Return the check that runs before the install calls itself done.

Every line here is a way an install has finished and left a machine that could
not be used: no kernel the boot menu names, a menu that names a root UUID
nothing has, an fstab whose devices are not on the disk, an account whose
password was never written - which is what Void's `pam_permit' chpasswd stack
did before `-c SHA512' - and a `sudo' rule missing for an account that was told
it administers the machine.

The hard ones stop the install, because an install that says it is done and is
not leaves a person with no console to read the log on.  They are one line each,
so the record and the console both name what is missing."
  "
# --- the proof ----------------------------------------------------------------
# check DESCRIPTION COMMAND [ARGUMENT ...]: run it, say one line about it, and
# count the ones that are missing.  Nothing here writes: it reads the tree that
# is about to become the machine.
proof_failures=0
check() {
    local description=\"$1\"
    shift
    if \"$@\" >/dev/null 2>&1; then
        log \"  ok $description\"
        return 0
    fi
    log \"  MISSING: $description\"
    proof_failures=$((proof_failures + 1))
    # A check that returns non-zero would be the ERR trap's business, and the
    # install would stop on the first missing thing with the rest unread.  It
    # answers with its own count instead.
    return 0
}

# The files the boot menu names.  The payload carries them and the update may
# have replaced them, so what is asked is whether there is one, not which.
# A glob that matches nothing is passed through as itself, which is why the
# answer is the first name that exists rather than an `ls' that would fail on
# the second pattern whatever the first found.
has_kernel() {
    local candidate
    for candidate in \"$target\"/boot/vmlinuz* \"$target\"/boot/Image*; do
        if [ -e \"$candidate\" ]; then
            return 0
        fi
    done
    return 1
}
has_initramfs() {
    local candidate
    for candidate in \"$target\"/boot/initramfs-*.img \"$target\"/boot/initrd*; do
        if [ -e \"$candidate\" ]; then
            return 0
        fi
    done
    return 1
}
# The menu names a root by UUID, and the UUID is the one this install made.  A
# menu that names nothing is a machine that boots to a grub prompt; one that
# names another disk's UUID boots into an initramfs with no root to find.
menu_names_the_root() {
    grep -q \"root=UUID=$root_uuid\" \"$target/boot/grub/grub.cfg\" 2>/dev/null
}
menu_names_the_container() {
    if [ \"$layout\" != luks-btrfs ]; then
        return 0
    fi
    grep -q \"rd.luks.uuid=$luks_uuid\" \"$target/boot/grub/grub.cfg\" 2>/dev/null
}
# Every UUID fstab mounts has to name a device that is here.  One digit wrong in
# a UUID is a machine that drops to an emergency shell at its first boot.
fstab_devices_exist() {
    local uuid
    while read -r uuid; do
        [ -n \"$uuid\" ] || continue
        blkid -U \"$uuid\" >/dev/null 2>&1 || return 1
    done < <(sed -n 's/^UUID=\\([^[:space:]]*\\).*/\\1/p' \"$target/etc/fstab\")
}
# The account, by the id the target's own database gave it: the name was changed
# a phase ago and the payload's file may still carry the old one.
account_name() {
    awk -F: -v id=\"$user_id\" '$3 == id { print $1; exit }' \"$target/etc/passwd\" 2>/dev/null
}
account_has_a_home() {
    awk -F: -v id=\"$user_id\" \\
        '$3 == id && $6 != \"\" && $7 != \"\" {
             found = 1
         } END { exit !found }' \"$target/etc/passwd\" 2>/dev/null
}
# shadow's second field: empty, or starting with `!' or `*', is an account no
# password opens - and that is the account the install was just given a
# password for.
account_has_a_password() {
    local name
    name=\"$(account_name)\"
    [ -n \"$name\" ] || return 1
    awk -F: -v name=\"$name\" \\
        '$1 == name && $2 != \"\" && $2 !~ /^[!*]/ {
             found = 1
         } END { exit !found }' \"$target/etc/shadow\" 2>/dev/null
}
# `sudo' reads the drop-in, not the file it ships, so the answer to `does this
# account administer the machine' is the presence of that file - and the name of
# the account inside the group its rule names, which is the other half.  The rule
# alone is not the right: a `%wheel' rule for an account that is not in wheel is
# the file sudo reads and finds nobody for, which is the \"not in the sudoers
# file\" a person meets at their first `sudo' - and the install forgives a
# `usermod -aG' that fails, so a machine was handed over with the rule in place
# and no right to use it.
account_is_in_wheel() {
    local name
    name=\"$(account_name)\"
    [ -n \"$name\" ] || return 1
    awk -F: -v name=\"$name\" \\
        '$1 == \"wheel\" {
             count = split($4, member, \",\")
             for (i = 1; i <= count; i++) {
                 if (member[i] == name) found = 1
             }
         } END { exit !found }' \"$target/etc/group\" 2>/dev/null
}
wheel_rule_is_what_was_answered() {
    if [ \"$admin\" = yes ]; then
        [ -s \"$target/etc/sudoers.d/10-heks-wheel\" ] && account_is_in_wheel
    else
        [ ! -e \"$target/etc/sudoers.d/10-heks-wheel\" ] && ! account_is_in_wheel
    fi
}
# The swap file lives on the root filesystem, where fstab starts it: one that is
# not there is a boot that logs a failure every time.
swap_file_is_there() {
    if [ \"$swap\" -gt 0 ]; then
        [ -s \"$target/swap\" ]
    else
        return 0
    fi
}
hostname_is_set() {
    [ -s \"$target/etc/hostname\" ]
}
# The clock is a link into the new system's own zoneinfo database, and its
# *target* is an absolute path inside that system - so asking from here whether
# it resolves asks about the medium's zoneinfo, not the machine's.  What this
# install did is make the link; whether the zone exists is what the clock
# question checked, against the same database the payload carries.
clock_is_set() {
    [ -L \"$target/etc/localtime\" ] || [ -e \"$target/etc/localtime\" ]
}
language_is_set() {
    [ -s \"$target/etc/locale.conf\" ]
}
# The desktop's answers were handed to the account, without which its first login
# renders a desktop in somebody else's city.
answers_belong_to_the_account() {
    [ -f \"$target$home/.config/heks-linux/local-settings.scm\" ]
}
")

(define (installer-run-lines)
  "Return the phases that carry the answers out, and the entry point.

@code{work} assumes the answers hold and writes the disk; @code{main} asks for
them and then calls it.  The split is what lets the spec run the phases: the
fake disk sources this script and calls @code{work} with the answers set,
instead of answering every screen with a keyboard that is not there."
  "
<preflight>

<proof>

# --- the work -----------------------------------------------------------------
# The phases, in the order they must run.  They speak in this script's own
# variables: $disk and $mode from the answers, $target for the mount point,
# $payload for the system the medium carries.
work() {
# From here on the disk is written: a cancellation is a failure from this line,
# and the box that follows the log is up for as long as the work is.
writing=1
# An interruption is a failure with a name, not a signal that kills the script
# with the log window still drawing: a closed terminal, a Ctrl+C, a hangup on
# the console.  Before this line those keys belong to the screens and to dialog,
# which is why the trap is set here and not at the top of the file.
trap 'die \"interrupted (SIGINT/SIGTERM/SIGHUP)\"' INT TERM HUP
start_log_window
log \"Heks GNU/Linux <version> (<arch>): heks-install\"
log \"installing: $layout on $(partition_summary)\"
log \"  firmware: $mode\"
log \"  hostname: $hostname\"
log \"  clock: $timezone\"
log \"  language: $locale\"
log \"  keyboard: $keymap\"
log \"  user: $user_name\"
log \"  also: ${extras:-nothing else}\"
log \"  swap file: ${swap} GiB\"

# Where the partitions are.  A whole-disk layout names them from the disk, and a
# disk is named /dev/vda1 or /dev/nvme0n1p1 - the suffix depends on whether the
# disk's own name ends in a digit - while the existing-partitions layout was
# given them by the person and has nothing to work out.
if [ \"$layout\" != existing ]; then
    sep=''
    case \"$disk\" in
        *[0-9]) sep=p ;;
    esac
    if [ \"$mode\" = uefi ]; then
        esp_part=\"${disk}${sep}1\"
        boot_part=\"${disk}${sep}2\"
        root_part=\"${disk}${sep}3\"
    else
        boot_part=\"${disk}${sep}1\"
        root_part=\"${disk}${sep}2\"
    fi
fi
# What the last screen names: the disk a layout erased, or the root partition a
# person chose.
target_label=\"$disk\"
if [ \"$layout\" = existing ]; then
    target_label=\"$root_part\"
fi

phase 'the payload'
payload_check

phase 'the target'
# Swap first, and before the table is written rather than after it: a swap
# partition whose signature has already been wiped cannot be turned off, and
# `swapoff -a' on a medium that has no swap is a no-op.
swapoff -a || log 'swap could not be turned off: a target holding swap would fail to be written'
if [ \"$layout\" = existing ]; then
    target_check \"$root_part\"
    room_check \"$root_part\"
else
    target_check \"$disk\"
    room_check \"$disk\"
fi
log \"the target: $(disk_details \"$root_part\")\"

phase 'the disk'
<mount_commands>
# From here the target is a mounted tree, and a failure has something to put
# back: `die' unmounts it and closes the container so a second attempt starts
# from a machine it recognises.  A failure before this line has nothing to undo.
disk_ready=1

phase 'the system'
step 'unpacking the installed system (a few minutes)' tar -xpf \"$payload\" -C \"$target\"

phase 'the files'
# What holds the root filesystem: the opened container, or the partition itself.
# Everything below reads one of these two variables and not the layout.
luks_uuid=''
root_source=\"$root_part\"
if [ \"$layout\" = luks-btrfs ]; then
    luks_uuid=\"$(cryptsetup luksUUID \"$root_part\")\"
    root_source=/dev/mapper/cryptroot
fi
root_uuid=\"$(blkid -s UUID -o value \"$root_source\")\"
boot_uuid=\"$(blkid -s UUID -o value \"$boot_part\")\"
root_fs=\"$(blkid -s TYPE -o value \"$root_source\")\"
boot_fs=\"$(blkid -s TYPE -o value \"$boot_part\")\"
esp_uuid=\"\"
if [ \"$mode\" = uefi ]; then
    esp_uuid=\"$(blkid -s UUID -o value \"$esp_part\")\"
fi
[ -n \"$root_uuid\" ] && [ -n \"$boot_uuid\" ] \\
    || die 'the partitions did not report their identifiers'

# fstab.  The two whole-disk layouts mount the subvolumes they made, and fstab is
# the same file for both of them - a subvolume row per mountpoint, then /boot and
# the ESP.  A root that was already laid out is mounted as it is, so its row is
# the partition and whatever filesystem the person put on it.
if [ \"$layout\" = existing ]; then
    {
        printf '# /etc/fstab -- written by heks-install\\n'
        if [ \"$root_fs\" = btrfs ]; then
            printf 'UUID=%s  /  btrfs  compress=zstd,noatime  0 1\\n' \"$root_uuid\"
        else
            printf 'UUID=%s  /  %s  defaults  0 1\\n' \"$root_uuid\" \"$root_fs\"
        fi
        printf 'UUID=%s  /boot  %s  defaults,nodev,nosuid,noexec  0 2\\n' \\
            \"$boot_uuid\" \"$boot_fs\"
        if [ \"$mode\" = uefi ]; then
            printf 'UUID=%s  /boot/efi  vfat  umask=0077,nodev,nosuid,noexec  0 2\\n' \\
                \"$esp_uuid\"
        fi
    } > \"$target/etc/fstab\"
    # The daily snapshots are of the subvolume layout this wizard makes, and this
    # is not it: a service that fails at every boot is worse than one that is off,
    # and the log says which it is.
    if [ -L \"$target/etc/runit/runsvdir/default/heks-snapshot\" ]; then
        rm -f \"$target/etc/runit/runsvdir/default/heks-snapshot\"
        log 'the root is yours, not the subvolume layout: the daily snapshots are off'
    fi
else
    cat > \"$target/etc/fstab\" <<EOF
<fstab>
EOF
    if [ \"$mode\" = uefi ]; then
        cat >> \"$target/etc/fstab\" <<EOF
<esp_fstab>
EOF
    fi
fi
<swap_lines>
install -d \"$target/etc/default\" \"$target/etc/grub.d\"
# The kernel command line names the container only when there is one, and the
# subvolume only when the wizard made the subvolumes.
case \"$layout\" in
    luks-btrfs) cmdline=\"<cmdline_luks>\" ;;
    btrfs) cmdline=\"<cmdline_plain>\" ;;
    *) cmdline=\"<cmdline_existing>\" ;;
esac
# The boot menu: the payload carries the theme and the entries this wizard does
# not generate, and this file is the one part only the install knows - the
# kernel command line the layout needs.  Written over the payload's copy rather
# than appended to: two GRUB_CMDLINE lines are a machine that boots with the
# last one and nobody able to say which.
cat > \"$target/etc/default/grub\" <<EOF
<grub_defaults>
EOF
# 40_custom is what makes the rescue shell, the splash and the firmware settings
# menu entries; grub-mkconfig runs it only if it is executable.
if [ -f \"$target/etc/grub.d/40_custom\" ]; then
    chmod 755 \"$target/etc/grub.d/40_custom\"
else
    log 'no /etc/grub.d/40_custom on this payload: the menu has the entries grub-mkconfig generates'
fi
if [ -f \"$target<grub_theme_path>\" ]; then
    log 'the boot menu is themed: green ink, the rain, and the keys under it'
else
    log 'no boot theme on this payload: the menu falls back to the text one'
fi
install -d \"$target/etc/dracut.conf.d\"
if [ \"$layout\" = luks-btrfs ]; then
    cat > \"$target/etc/dracut.conf.d/10-crypt.conf\" <<EOF
<dracut_encrypted>
EOF
else
    cat > \"$target/etc/dracut.conf.d/10-crypt.conf\" <<EOF
<dracut_plain>
EOF
fi
printf '%s\\n' \"$hostname\" > \"$target/etc/hostname\"
# The name is also how the machine looks itself up.  A hostname that is not in
# /etc/hosts is a name every program resolves by asking the network - a lookup
# that hangs on a machine with none, and one that answers with somebody else's
# address on a network whose resolver has never heard of it.
printf '127.0.0.1  localhost\\n::1  localhost\\n127.0.1.1  %s\\n' \"$hostname\" \\
    > \"$target/etc/hosts\"
# The clock and the language are the person's answers, not the medium's: the
# payload arrives with whatever the image was built with, and these two lines are
# the whole of what a Void system reads for them - a link into the zone database,
# and one line in locale.conf that every program takes its language from.
ln -sfn \"/usr/share/zoneinfo/$timezone\" \"$target/etc/localtime\" \\
    || log \"no zone database on this medium: the installed system keeps the one it carries\"
printf 'LANG=%s.UTF-8\\n' \"$locale\" > \"$target/etc/locale.conf\"
# The console reads its layout from KEYMAP in /etc/rc.conf - Void sources that
# file in its runit stages - and the payload carries no such file, so it is
# written here; a payload that ever does carry one keeps the rest of it and has
# the line replaced rather than doubled.
if [ -f \"$target/etc/rc.conf\" ] && grep -q '^KEYMAP=' \"$target/etc/rc.conf\"; then
    sed -i \"s|^KEYMAP=.*|KEYMAP=$keymap|\" \"$target/etc/rc.conf\"
else
    [ -s \"$target/etc/rc.conf\" ] \\
        || printf '# /etc/rc.conf -- written by heks-install\\n' >> \"$target/etc/rc.conf\"
    printf 'KEYMAP=%s\\n' \"$keymap\" >> \"$target/etc/rc.conf\"
fi
log \"the clock is $timezone, the language is $locale, the keyboard is $keymap\"
log 'fstab, the kernel command line and the initramfs are written'

phase 'the bootloader'
for tree in proc sys dev run; do
    mount --rbind \"/$tree\" \"$target/$tree\" 2>/dev/null || true
done
install -d \"$target/sys/firmware/efi/efivars\"
mount -t efivarfs none \"$target/sys/firmware/efi/efivars\" 2>/dev/null \\
    || log 'no efivarfs: the firmware variables will not be written'
# The new system gets a resolver of its own, because the setup that may follow
# runs inside it and talks to the network.  A machine with no network never got
# one written on the medium, and `install' of a file that is not there - or of a
# dangling symlink into /run, which is what NetworkManager leaves behind -
# stopped the install on the line before GRUB.  Installing with no network is a
# supported thing to do, so the file is written rather than required.
if [ -s /etc/resolv.conf ]; then
    install -D -m 644 /etc/resolv.conf \"$target/etc/resolv.conf\"
else
    printf 'nameserver 1.1.1.1\\nnameserver 9.9.9.9\\n' > \"$target/etc/resolv.conf\"
    log 'the medium has no resolver: the new system carries a public one'
fi
# The connection this install was brought up with is the one the machine will
# want after the reboot, and asking for the wifi password a second time on a
# machine that just typed it is what makes an install feel unfinished.  Every
# profile is copied root-owned and private: a pre-shared key lives inside them,
# which is also why they are not world-readable in either system.  Both places
# NetworkManager keeps one are read - /etc for a profile it was told to keep,
# /run for the one it invents for a device, which is what a machine installed
# over a cable has and which never reaches /etc on its own.
install -d -m 700 \"$target/etc/NetworkManager/system-connections\"
copied=0
for profile_dir in $nm_profile_dirs; do
    [ -d \"$profile_dir\" ] || continue
    for profile in \"$profile_dir\"/*.nmconnection; do
        [ -e \"$profile\" ] || continue
        # A profile the medium cannot read is one the new system asks for again,
        # not a reason to stop: this runs after the disk is written and one line
        # before GRUB, and a disk with no boot loader on it is the worse failure.
        if install -m 600 \"$profile\" \"$target/etc/NetworkManager/system-connections/\"; then
            copied=$((copied + 1))
        else
            log \"could not copy $profile: the new system will ask for that network again\"
        fi
    done
done
if [ \"$copied\" -gt 0 ]; then
    log \"$copied network connection(s) travel to the new system\"
else
    log 'the medium saved no connection: the new system starts on its own defaults'
fi
# And the service that reads them is enabled, whatever the payload did: profiles
# with nothing reading them are a machine that boots without a network.
if [ -x \"$target/etc/sv/NetworkManager/run\" ]; then
    install -d \"$target/etc/runit/runsvdir/default\"
    ln -sfn /etc/sv/NetworkManager \"$target/etc/runit/runsvdir/default/\"
    log 'NetworkManager starts at boot'
else
    log 'the payload carries no NetworkManager service: the new system has no network manager'
fi
# Bluetooth is the same shape and a lower stake.  The link is made here for the
# same reason - whatever the payload did - and a machine without it is not a
# machine with a stopped service: `bluetoothctl' waits for a daemon nobody
# started, so the reading never arrives and the process it waits in has to be
# killed.  Said and not fatal: a desktop without Bluetooth is still a desktop.
if [ -x \"$target/etc/sv/bluetoothd/run\" ]; then
    install -d \"$target/etc/runit/runsvdir/default\"
    ln -sfn /etc/sv/bluetoothd \"$target/etc/runit/runsvdir/default/\"
    log 'bluetoothd starts at boot'
else
    log 'the payload carries no bluetoothd service: the new system has no Bluetooth daemon'
fi
if [ \"$mode\" = uefi ]; then
    # Two loaders, because a virtual machine's firmware is the least reliable
    # thing in this install: an entry it cannot write, or one left behind by the
    # system that used to be on this disk, is a machine that answers Not Found at
    # its first boot however right everything else is.  The named entry is what a
    # working firmware uses; EFI/BOOT/BOOTX64.EFI is the path the specification
    # says to try when no entry can be used at all, and every firmware
    # implements that one.  A failure of either is said and not fatal: what
    # decides is whether a loader is on the ESP.
    step 'writing the EFI boot loader' \\
        chroot \"$target\" grub-install --target=x86_64-efi --efi-directory=/boot/efi \\
        --bootloader-id=<bootloader_id> \\
        || log 'grub-install could not write the named loader: the fallback below decides'
    step 'writing the loader the firmware falls back to' \\
        chroot \"$target\" grub-install --target=x86_64-efi --efi-directory=/boot/efi \\
        --removable \\
        || log 'the fallback loader did not install'
    esp_loader=''
    for candidate in 'EFI/<bootloader_id>/grubx64.efi' 'EFI/BOOT/BOOTX64.EFI'; do
        if [ -f \"$target/boot/efi/$candidate\" ]; then
            esp_loader=\"$candidate\"
            break
        fi
    done
    if [ -z \"$esp_loader\" ]; then
        die 'no EFI loader is on the ESP: this disk would not boot (the lines above say why)'
    fi
    log \"the EFI loader is at $esp_loader on the ESP\"
    # The entry names the loader that is actually there, so a firmware that takes
    # the named one and a disk whose named one failed cannot disagree.
    case \"$esp_loader\" in
        'EFI/BOOT/BOOTX64.EFI') entry_path='\\EFI\\BOOT\\BOOTX64.EFI' ;;
        *) entry_path='\\EFI\\<bootloader_id>\\grubx64.efi' ;;
    esac
    # A machine that was installed before keeps entries with this name pointing
    # at the disk it used to have, and a firmware tries its entries in order: the
    # first one fails on the file it cannot find and the machine stops at the
    # firmware menu with a working system on the disk.  So the entries are
    # rebuilt - one, for this ESP, named this tree's name - and a firmware whose
    # variables are read-only is told which loader this disk boots through.
    if chroot \"$target\" efibootmgr >/dev/null 2>&1; then
        for stale in $(chroot \"$target\" efibootmgr \\
            | awk -v name=<bootloader_id> \\
                '$2 == name { sub(/[*]$/, \"\", $1); sub(/^Boot/, \"\", $1); print $1 }'); do
            chroot \"$target\" efibootmgr -b \"$stale\" -B >/dev/null 2>&1 \\
                || log \"could not remove the entry $stale\"
        done
        chroot \"$target\" efibootmgr -c -d \"$disk\" -p 1 -L <bootloader_id> \\
            -l \"$entry_path\" >/dev/null 2>&1 \\
            || log 'the firmware variables are read-only: this disk boots through EFI/BOOT'
        chroot \"$target\" efibootmgr -v 2>/dev/null | sed 's/^/  /' || true
    else
        log 'the firmware variables cannot be read here: this disk boots through EFI/BOOT'
    fi
else
    # The BIOS code goes into a *disk*'s first block, and the two layouts differ
    # in what they know: a whole-disk layout names the disk, and one built from
    # partitions somebody made knew only the partitions - so the disk is the one
    # the root partition sits on, which `lsblk' names as its parent.
    boot_disk=\"$disk\"
    if [ -z \"$boot_disk\" ]; then
        boot_disk=\"$(lsblk -no PKNAME \"$root_part\" 2>/dev/null | head -1)\"
        case \"$boot_disk\" in
            '') die \
                'the BIOS boot code needs the disk the root partition is on: nothing names it' ;;
            /*) : ;;
            *) boot_disk=\"/dev/$boot_disk\" ;;
        esac
    fi
    log \"the BIOS boot code goes on $boot_disk\"
    # A BIOS machine can boot from a GPT disk only through a BIOS boot partition
    # of its own, and this wizard makes one for neither layout: an msdos table is
    # what the MBR mode writes, and partitions somebody made are theirs.  Saying
    # so here is the difference between a machine that boots and a person
    # wondering why the BIOS finds nothing.
    if [ \"$(lsblk -dno PTTYPE \"$boot_disk\" 2>/dev/null | tr -d '[:space:]')\" = gpt ]; then
        log 'this disk is GPT: a BIOS boot from it needs a BIOS boot partition,'
        log 'which this wizard makes for no layout - use the firmware other mode, or an msdos table'
    fi
    step 'writing the boot sector' \\
        chroot \"$target\" grub-install --target=i386-pc \"$boot_disk\" \\
        || die 'grub-install could not write the boot sector'
    # The boot sector is one block and the rest of the loader lives in the disk's
    # own gap: a grub-install that wrote the first and not the second is a
    # machine whose firmware says nothing and whose screen stays dark.
    [ -f \"$target/boot/grub/i386-pc/core.img\" ] \\
        || die 'the boot sector is written but its core image is not: this disk would not boot'
    log 'the boot sector and its core image are written'
fi
step 'building the boot menu' chroot \"$target\" grub-mkconfig -o /boot/grub/grub.cfg \\
    || die 'grub-mkconfig could not write the boot menu'
step 'building the initramfs (the slow one)' chroot \"$target\" xbps-reconfigure -fa \\
    || die 'xbps-reconfigure could not build the initramfs'
log 'the boot loader and the initramfs are built for this disk'

phase 'the user'
if [ \"$user_name\" != '<placeholder>' ]; then
    chroot \"$target\" usermod -l \"$user_name\" '<placeholder>'
    chroot \"$target\" groupmod -n \"$user_name\" '<placeholder>'
    chroot \"$target\" usermod -d \"/home/$user_name\" -m \"$user_name\"
fi
# `-c SHA512' is not a preference, and leaving it out is a machine nobody can
# log into.  shadow's chpasswd takes the PAM route unless it is told the crypt
# method, and Void installs its `chage' PAM stack as /etc/pam.d/chpasswd, whose
# password line is `pam_permit': that route returns success without writing
# anything, so the account keeps the locked hash the image built it with and
# every prompt - greetd and the consoles both - refuses every password.  Void's
# own live scripts write their passwords the same way, with `-c SHA512', which
# is also the algorithm Void's `passwd' uses.
printf '%s:%s\\n' \"$user_name\" \"$userpass\" | chroot \"$target\" chpasswd -c SHA512
userpass=\"\"
# Root's the same way, and for the same reason - `-c SHA512' is what makes
# chpasswd write a hash instead of walking the PAM stack that writes nothing.
# The rootfs carries void-mklive's published `voidlinux'; this replaces it, so
# the machine's root account is one only the person who installed it can use.
printf '%s:%s\\n' root \"$rootpass\" | chroot \"$target\" chpasswd -c SHA512
rootpass=\"\"
# The desktop's account administers its own machine only if that is the answer
# it gave.  wheel and the sudoers rule are the two halves of one permission, and
# the rule goes in sudoers' own include directory rather than into the file sudo
# ships: that file's wording is sudo's - `# %wheel<TAB>ALL=(ALL)<TAB>ALL' in one
# release and `# %wheel ALL=(ALL:ALL) ALL' in the next - so the `sed' this used to
# run matched neither, and `sudo' went on answering \"not in the sudoers file\"
# while the install reported nothing wrong.  It is not a NOPASSWD rule: sudo asks
# for the account's own password, which is what makes this an administration
# right rather than a machine anybody at the keyboard can change.
#
# The directory is handed to root first.  `sudo' skips an include directory that
# is not root's and does not say so - toke.c: \"A missing or insecure include dir
# is not a fatal error\" - so the rule sits in a file sudo never opens, and the
# answer is the same \"not in the sudoers file\" the drop-in was written to end.
# The payload carries this directory with the ownership of the account that
# rendered it: uid 1000, which on the new machine is the person who answered yes.
# `install -d' leaves an existing directory's owner alone, so this chown is the
# line that decides it, and it runs on both answers: the account adds files it is
# given, never the directory they are read from.
install -d -m 755 \"$target/etc/sudoers.d\"
chown root:root \"$target/etc/sudoers.d\"
if [ \"$admin\" = yes ]; then
    # Replaced rather than overwritten: the payload carries this file already,
    # 0440, and a file nobody can write is not a file a `>' can open - not even
    # for its owner, which is what an install run as root is.  A new file is also
    # the only way to be sure the mode is the one sudo will accept.
    rm -f \"$target/etc/sudoers.d/10-heks-wheel\"
    printf '%s\\n' '%wheel ALL=(ALL:ALL) ALL' > \"$target/etc/sudoers.d/10-heks-wheel\"
    chmod 440 \"$target/etc/sudoers.d/10-heks-wheel\"
    chroot \"$target\" usermod -aG wheel,video,audio,input,kvm,plugdev \"$user_name\" || true
else
    # The image builds the account in wheel and ships the rule, so an answer of
    # no takes both away: the group out of the account, and the file out of the
    # payload - or the next account somebody puts in wheel becomes an
    # administrator by accident.
    rm -f \"$target/etc/sudoers.d/10-heks-wheel\"
    chroot \"$target\" gpasswd -d \"$user_name\" wheel || true
fi
# The desktop is rendered from this tree's settings, read from the account's own
# file as that account: the machine's answers go where the render looks, before
# it runs, or a machine installed in Lisbon becomes a desktop rendered in
# Amsterdam.  The file is the render's own format - the settings module's
# parameters called with the answer - and it is handed to the user with the
# directory that holds it, so the render can read and rewrite it.
#
# The ids are the target's own, read out of its own database: the account was
# renamed inside the chroot a few lines up, so this script cannot resolve the
# name it has now, and a `chown' by that name would leave the file root's while
# saying nothing about it.
user_id=\"$(chroot \"$target\" id -u \"$user_name\")\"
group_id=\"$(chroot \"$target\" id -g \"$user_name\")\"
# ~/.config goes to the account whole, and not only the one directory this
# phase writes in: the render runs *as* the account and makes a directory per
# surface under it, so a ~/.config this script created as root is a render that
# can write none of them.  That was a real bug here - `install -d' left the
# parent to root and only the leaf was handed over - and it reaches the person
# as a compositor that exits with `error creating config directory
# \"/home/heks/.config/niri\": Permission denied (os error 13)' at their first
# login.
install -d -m 755 \"$target$home/.config/heks-linux\"
cat > \"$target$home/.config/heks-linux/local-settings.scm\" <<EOF
;; heks-linux: the answers heks-install was given for this machine.
(heks-linux-timezone \"$timezone\")
(heks-linux-language \"$locale\")
(heks-linux-keyboard-layout \"$keymap\")
(heks-linux-hostname \"$hostname\")
EOF
chown -R \"$user_id:$group_id\" \"$target$home/.config\" \\
    || die 'the answers are written but cannot be handed to the account: the desktop cannot be rendered for it'
log 'the answers travel to the desktop: timezone, language, keymap, hostname'

phase 'the desktop'
# The stores are not in the image.  Guix and Nix are installed here, on the
# machine that will keep them, and the desktop is rendered with them: that is
# what makes the medium small and the build minutes rather than hours, and it is
# why this phase is the one that needs the network.  With none, it is skipped and
# said so - an install that spends ten minutes watching a download fail looks
# broken rather than offline, and the machine it leaves behind boots all the same.
desktop_ready=0
if network_ready; then
    log \"set the desktop up for $user_name: the two stores, then the render\"
    if chroot \"$target\" /usr/local/bin/heks-setup \"$user_name\"; then
        desktop_ready=1
    else
        log 'the desktop is not set up: the machine finishes it by itself at the first boot that has a network'
    fi
else
    log 'no network: the stores and the desktop are set up after the first boot, with heks-setup'
fi
# And it finishes it itself, so the person who installed it has nothing to
# remember.  A stage 1 script waits ten minutes for a network and runs the same
# command the install would have; heks-setup removes the script when it
# succeeds, and a boot that fails leaves it for the next one.
if [ \"$desktop_ready\" = 0 ]; then
    install -d \"$target/etc/runit/core-services\" \"$target/etc/heks-linux\"
    printf '%s\\n' \"$user_name\" > \"$target/etc/heks-linux/firstboot-account\"
    cat > \"$target/etc/runit/core-services/<firstboot>\" <<'HEKS_FIRSTBOOT'
#!/bin/sh
# ====== Heks-Linux: the first boot finishes the setup ======
#
# auto-generated file, DO NOT EDIT!
#
# The install could not build the desktop - it had no network, or the stores did
# not come up - and the person who installed it should not have to remember the
# command that finishes it.  Stage 1 sources every file in this directory once
# per boot, after the filesystems are mounted and before the supervisor takes
# over, which is the one place a boot can start something that is not a service;
# the work runs in the background, because a boot that waits an hour is not a
# boot.
#
# It is a core service and not a runit service on purpose: runit restarts what
# exits, and a setup that failed at three in the morning should be tried again at
# the next boot, not every second.  heks-setup deletes this file when it
# succeeds, so a machine that is done never runs it again.
(
    account=\"$(cat /etc/heks-linux/firstboot-account 2>/dev/null)\"
    if [ -z \"$account\" ]; then
        echo 'heks-firstboot: there is no account to set up'
        exit 0
    fi
    # NetworkManager is starting around now.  Ten minutes is a generous wait for
    # a connection that autoconnects, and the difference between an hour of
    # failing downloads and one that works.
<network_ready>
    tries=0
    while [ \"$tries\" -lt 60 ]; do
        if online; then
            exec /usr/local/bin/heks-setup \"$account\"
        fi
        sleep 10
        tries=$((tries + 1))
    done
    echo \"heks-firstboot: no network after ten minutes: run heks-setup $account when there is one\"
) >>/var/log/heks-firstboot.log 2>&1 &
HEKS_FIRSTBOOT
    chmod 755 \"$target/etc/runit/core-services/<firstboot>\"
    log 'the machine finishes the desktop itself at its first boot with a network'
fi

phase 'the extras'
# Every one of them runs through `maak', which lives in the store the phase above
# installs: without it there is nothing to run them with, and saying so is better
# than three commands failing on a missing program.
if [ \"$desktop_ready\" = 0 ]; then
    log 'the extras are skipped: they need the stores heks-setup installs'
else
<extras_dispatch>
fi

phase 'the guest'
# The guest tools are their own phase because they need the network and nothing
# else: not the stores the extras wait for, and not the desktop.  A machine that
# is not a virtual machine, or a guest whose tools were declined, says so and is
# the machine it was going to be either way.
if [ \"$guest\" != yes ]; then
    log 'no guest packages are installed'
elif ! network_ready; then
    guest_tools_later
    log 'no network: the guest packages are skipped'
    log 'heks-setup installs them when the machine has one'
else
    guest_packages=\"$(virtual_machine_packages \"$(detect_virtual_machine)\")\"
    if [ -z \"$guest_packages\" ]; then
        log 'this hypervisor has no guest package this tree names'
    elif step 'installing the guest packages the hypervisor wants' \\
            chroot \"$target\" xbps-install -S --yes $guest_packages; then
        log 'the guest tools are installed'
    else
        guest_tools_later
        log 'the guest packages did not install: run maak install-vm-guest'
    fi
fi

phase 'the update'
# The payload is a rootfs built the day the medium was built, and the
# repositories have moved since: the first boot should not be spent fetching the
# packages that already exist, so with a network the whole system is upgraded
# inside the target, once, before anybody is handed a login prompt.  Without one
# it is said and left to heks-setup, because an install that waits on a download
# that cannot happen reads as a broken installer rather than an offline one.
if network_ready; then
    step 'upgrading the new system to what the repositories carry' \\
        chroot \"$target\" xbps-install -Suy --yes \\
        || log 'the new system was not updated: run xbps-install -Suy after booting'
    # An upgrade that replaced the kernel replaced the files the boot menu names,
    # and a menu pointing at a kernel that is no longer there is a machine that
    # does not boot.  Rewriting it costs a second and is the difference between
    # an update and an update the machine survives.
    step 'writing the boot menu again for the kernels the update brought' \\
        chroot \"$target\" grub-mkconfig -o /boot/grub/grub.cfg \\
        || log 'the boot menu may name an older kernel: run grub-mkconfig after booting'
else
    log 'no network: the new system keeps the packages the medium carries'
fi

phase 'the proof'
# The last phase that can stop the install, and the only one that asks whether
# the machine it has just made is the machine it said it made.  Everything below
# this line is the screen that says goodbye; a failure here is a disk that would
# not have booted, said while the console still belongs to the installer.
check 'a kernel in /boot' has_kernel
check 'an initramfs in /boot' has_initramfs
check 'a boot menu naming the root it made' menu_names_the_root
check 'a boot menu naming the container it made' menu_names_the_container
check 'an fstab whose devices are on the disk' fstab_devices_exist
check \"the account $user_name, with a home and a shell\" account_has_a_home
check 'a password on that account' account_has_a_password
check 'the sudo rule the administration answer asked for' wheel_rule_is_what_was_answered
check 'the swap file fstab mounts' swap_file_is_there
check 'the host name' hostname_is_set
check 'the clock' clock_is_set
check 'the language' language_is_set
check \"the desktop answers, in the account's home\" answers_belong_to_the_account
if [ \"$proof_failures\" -gt 0 ]; then
    die \"$proof_failures thing(s) a booting machine needs are missing
The lines above name them, and the record has the rest.  The disk is not the
machine it was meant to be, so this install does not call itself finished.\"
fi
log 'the proof passes: kernel, initramfs, boot menu, fstab, account, password'

phase 'done'
# The box goes before the last screen is drawn over it, and the total is the
# last thing the record says: what an install costs on this machine is the one
# number a person compares next time.  The parts are listed with it - an hour is
# mostly the desktop's stores and the copy, and knowing which is what tells a
# slow machine from a disk that is failing.  `done' is not one of them: entering
# the phase closed the proof's clock, and a last row saying zero seconds is a row
# nobody needs.
stop_log_window
log \"the install took $(elapsed $((SECONDS - install_started)))\"
log 'what it spent it on:'
for part in ${phase_times[@]+\"${phase_times[@]}\"}; do
    log \"  ${part% *}: $(elapsed \"${part##* }\")\"
done
sync
umount -R \"$target\" || true
cryptsetup close cryptroot || true
for tree in run dev sys proc; do
    umount -R \"$target/$tree\" 2>/dev/null || true
done
# The console coming back after the last box reads as a failure; the next step is
# the power-off (and the medium out), so the last screen is a question.
if ui_yesno \"$(
    printf '%s\\n\\n' $\"Heks GNU/Linux is installed on $target_label.\"
    plan_block
    printf '%-13s %s\\n' $\"Also:\" \"${extras:-nothing else}\"
    printf '\\n%s\\n' $\"Remove the medium before starting the machine again: the passphrase is asked once, by the initramfs.\"
    printf '%s\\n' $\"If the desktop was not set up here: the machine finishes it by itself at the first boot that has a network, and heks-setup $user_name finishes it by hand.\"
    printf '%s\\n' $\"The whole install is recorded in $LOG.\"
    printf '\\n%s\\n' $\"Power the machine off now?\"
)\"; then
    poweroff || log 'the machine did not power off: shut it down from the console'
fi
}

# --- the entry point ----------------------------------------------------------
# One program, one way in: the answers are asked in the order the questions list
# names, and the work follows them.  Nothing above this line touches a disk.
main() {
# The language is the first question rather than the eleventh: every screen
# after it is drawn in the answer, and every screen before it is the English the
# catalogue falls back to.  It is also the one answer that never changes the
# disk, so asking it first costs nothing when the wizard is left behind.
ask_locale
ask_accessibility
ask_welcome
# The questions are asked again if the plan is changed at the last screen, and
# every one of them keeps the answer it gave as its default: going back to fix a
# hostname costs one screen, not the wizard.
while :; do
main_menu
ask_mode
ask_layout
# The two halves of \"where does it live\": a disk to write a table on, or the
# partitions a person already wrote one for.
if [ \"$layout\" = existing ]; then
    ask_partitions
else
    ask_disk
    # The confirmation is its own loop: a mistyped word is a screen that asks
    # again, and the only way out of it is Escape, which cancels with the
    # message that says nothing was written.  It does not exit the wizard - a
    # wizard that disappears here is a shell prompt and no answer.
    type_confirm \"$disk\"
fi
ask_network
# The passphrase opens the container, so only the layout with one asks for it.
if [ \"$layout\" = luks-btrfs ]; then
    ask_passphrase
fi
ask_swap
ask_timezone
ask_keymap
ask_identity
ask_admin
ask_rootpass
ask_extras
ask_guest
if ask_summary; then
    break
fi
done
work
}
")

(define (installer-size-label mib)
  "Return @var{mib} as the summary counts it: whole GiB where it is one."
  (if (and (positive? mib) (zero? (remainder mib 1024)))
    (format #f "~a GiB" (quotient mib 1024))
    (format #f "~a MiB" mib)))

(define (installer-layout-commands layout mode)
  "Return @var{layout}'s commands for @var{mode}, in the order the script runs them.

The existing-partitions layout only mounts; the two whole-disk layouts differ in
the container, which is why the answer is threaded into
@code{installer-mount-commands} rather than duplicating the sequence."
  (if (eq? layout 'existing)
    (installer-existing-mount-commands mode)
    (installer-mount-commands
     mode #:encrypted? (installer-layout-encrypted? layout))))

(define (installer-layout-case)
  "Return the shell @code{case} that runs the chosen layout for the chosen firmware.

Every layout is in the one script, selected by the two answers the person gave:
the layout decides what is written and whether it is written at all, and the
firmware decides the partition table and whether there is an ESP at all.  A
layout or a mode that does not exist is a failure with a name, not a script that
skips the disk phase quietly."
  (string-append
   "case \"$layout\" in\n"
   (string-join
    (map (lambda (layout)
           (format #f "~a)\n    case \"$mode\" in\n~a\n    esac\n    ;;"
                   layout
                   (string-join
                    (map (lambda (mode)
                           (format #f "    ~a)\n~a\n        ;;"
                                   mode
                                   (string-join
                                    (map (lambda (line)
                                           (string-append "        " line))
                                         (installer-layout-commands layout mode))
                                    "\n")))
                         (installer-boot-modes))
                    "\n")))
         (installer-layouts))
    "\n")
   "\n    *) die \"unknown layout $layout\" ;;\nesac"))

(define* (installer-fill template #:key (values '()))
  "Return @var{template} with every @code{<name>} in @var{values} replaced.

The wizard is written as the shell it is, with the pieces the plan computes
left as markers: a template somebody can read as a script is worth more than a
script assembled from thirty `format' calls, and the spec reads the filled
result either way."
  (fold (lambda (entry filled)
          (string-replace-substring filled
                                    (format #f "<~a>" (car entry))
                                    (cdr entry)))
        template
        values))

(define (installer-script)
  "Return @file{heks-install}: the wizard, as one shell script.

The plan and the questions are rendered into it rather than left to a second
implementation, so the disk this script lays out is the disk the spec read.  Both
halves are filled: the prelude draws the menus and the summary, so the sizes and
the layout names it prints are the plan's, not a sentence that says
@code{<esp_size>} on a screen."
  (let* ((placeholder (image-user))
         (uuids '((root . "$root_uuid") (boot . "$boot_uuid")))
         (values
          (list (cons 'mount_commands (installer-layout-case))
                (cons 'extras_checklist (installer-extras-checklist))
                (cons 'extras_dispatch (installer-extras-dispatch))
                ;; The wizard reads the hypervisor the way the task does; both
                ;; come from (heks-linux virtual-machine)'s tables.
                (cons 'vm_detection (virtual-machine-shell-detection))
                ;; The first boot's retry asks the network the way the wizard
                ;; asks it: one function, so a medium that could not finish the
                ;; desktop does not give up on a machine that is online.
                (cons 'network_ready (image-network-ready-shell))
                (cons 'clone_commands (installer-clone-commands))
                (cons 'theme (format #f "~a/~a" (image-share-dir)
                                     (image-dialog-theme-filename)))
                (cons 'theme_contrast
                      (format #f "~a/~a" (image-share-dir)
                              (image-dialog-theme-contrast-filename)))
                (cons 'esp_size (installer-size-label (installer-esp-size)))
                (cons 'boot_size (installer-size-label (installer-boot-size)))
                ;; Which layouts exist, for the case below: the module's list is
                ;; the one place a layout is added.  The menu's items are the
                ;; same list rendered as tag-and-label pairs, so a label's spaces
                ;; stay inside one argument.
                (cons 'layouts (string-join
                                (map symbol->string (installer-layouts)) " "))
                (cons 'layout_items
                      (string-join
                       (map (lambda (layout)
                              (format #f "~a $\"~a\"" layout
                                      (installer-layout-label layout)))
                            (installer-layouts))
                       " "))
                (cons 'layout (symbol->string (installer-layout)))
                (cons 'fstab (installer-fstab 'mbr uuids))
                (cons 'esp_fstab (installer-esp-fstab-line "$esp_uuid"))
                (cons 'swap_lines (installer-swap-lines))
                ;; Three kernel command lines, chosen by the layout at run time:
                ;; the container's UUID only exists when one was made, and the
                ;; subvolume only when this wizard made the subvolumes.
                (cons 'cmdline_luks
                      (installer-grub-cmdline #:luks "$luks_uuid"
                                              #:root "$root_uuid"))
                (cons 'cmdline_plain
                      (installer-grub-cmdline #:encrypted? #f #:root "$root_uuid"))
                (cons 'cmdline_existing
                      (installer-grub-cmdline #:encrypted? #f #:root "$root_uuid"
                                              #:subvol? #f))
                (cons 'dracut_encrypted (installer-dracut-conf))
                (cons 'dracut_plain (installer-dracut-conf #:encrypted? #f))
                (cons 'bootloader_id (installer-bootloader-id))
                (cons 'placeholder placeholder)
                ;; What the record says it is, and where the two blocks of shell
                ;; the phases call live: the checks before the disk, and the
                ;; proof after it.
                (cons 'version (image-version))
                (cons 'arch (xbps-arch))
                (cons 'preflight (installer-preflight-lines))
                (cons 'proof (installer-proof-lines))
                (cons 'swap (number->string (installer-swap-size)))
                ;; The boot menu's defaults, with this install's kernel command
                ;; line where they belong.  `$cmdline' is left as the shell
                ;; variable it is: the file is written by the script, and the
                ;; value is chosen there by the layout.
                (cons 'grub_defaults (grub-defaults #:cmdline "$cmdline"))
                (cons 'grub_theme_path (grub-theme-path))
                ;; The stage 1 script an unfinished install finishes itself with:
                ;; the same name heks-setup removes when it succeeds.
                (cons 'firstboot (image-firstboot-service-filename))
                ;; The clock and the language start at the ones the desktop
                ;; declares: the wizard and the render that follows it read the
                ;; answer from one place, and a machine that changed its mind
                ;; here has one file to change there.
                (cons 'timezone (heks-linux-timezone))
                (cons 'locale (heks-linux-language))
                (cons 'keymap (heks-linux-keyboard-layout)))))
    (let ((script (string-append
                   (installer-fill
                    (format #f "#!/bin/bash
# ====== Heks-Linux installer ======
#
# auto-generated file, DO NOT EDIT!
#
# One disk, encrypted, erased, and the desktop this medium carries on it.

# -E as well as -e: the phases are a function, and bash does not carry an ERR
# trap into a function without errtrace - the failure would exit silently,
# which is the one thing this script must not do.
set -eEuo pipefail

# The wizard's prose is translated by gettext, which is what `$\"...\"' is: bash
# looks the string up in the catalogue TEXTDOMAIN names, under the machine's
# locale, and answers the string itself when there is no catalogue, when this
# build of bash carries no gettext, or when that line has no translation.  All
# three fallbacks land on the English, because the English is the msgid.
export TEXTDOMAIN=heks-linux
export TEXTDOMAINDIR=/usr/share/locale

LOG=~a
install -d -m 755 \"$(dirname \"$LOG\")\"
touch \"$LOG\"

# Where the install speaks.  Two places, and which one is live depends on what
# is on the screen: the file is always written, and the console gets the same
# line unless the log window is up - two writers on one terminal fight over it.
log_window=''
console_log=1
log() {
    printf '[heks-install] %s\\n' \"$*\" >>\"$LOG\"
    if [ \"$console_log\" = 1 ]; then
        printf '[heks-install] %s\\n' \"$*\" >&2
    fi
}
# A duration as a person reads it: 41s, 2m10s, 1h02m.
elapsed() {
    local seconds=\"${1:-$SECONDS}\"
    if [ \"$seconds\" -ge 3600 ]; then
        printf '%dh%02dm' $((seconds / 3600)) $((seconds % 3600 / 60))
    elif [ \"$seconds\" -ge 60 ]; then
        printf '%dm%02ds' $((seconds / 60)) $((seconds % 60))
    else
        printf '%ss' \"$seconds\"
    fi
}
# The phases are numbered, and every banner carries how long everything before
# it took: a screen that says \"phase 3/9, 2m10s\" is what tells a slow step from
# a stuck one, and the number keeps meaning after the log window is gone.  Each
# phase's own duration is kept as it closes, so the record ends with what the
# install spent its hour on rather than leaving somebody to subtract timestamps.
steps=0
install_started=$SECONDS
phase_name=''
phase_started=$SECONDS
phase_times=()
phase_close() {
    if [ -n \"$phase_name\" ]; then
        phase_times+=(\"$phase_name $((SECONDS - phase_started))\")
    fi
}
phase() {
    phase_close
    steps=$((steps + 1))
    phase_name=\"$*\"
    phase_started=$SECONDS
    log ''
    log \"========== phase $steps/<phase_total>: $* (elapsed $(elapsed)) ==========\"
}
# The window the install speaks in.  `dialog --tailbox' draws the log in a box
# that follows it as it grows, in the background, so an install that takes
# twenty minutes is watched rather than stared at.  A machine without dialog
# keeps the console, which is the plain UI this wizard already falls back to.
start_log_window() {
    if [ \"$ui\" != dialog ]; then
        return 0
    fi
    dialog --begin 3 1 --title $\"Installing Heks GNU/Linux\" \\
        --tailboxbg \"$LOG\" 0 0 &
    log_window=$!
    console_log=0
}
# The box goes before anything else is drawn: a dialog over a tail box is two
# programs drawing on one terminal, which is what a half-drawn failure screen is
# made of.
stop_log_window() {
    if [ -z \"$log_window\" ]; then
        return 0
    fi
    kill \"$log_window\" 2>/dev/null || true
    wait \"$log_window\" 2>/dev/null || true
    log_window=''
    console_log=1
}
# step DESCRIPTION COMMAND [ARGUMENT ...]: say what is about to run, run it, and
# say how long it took.  The failure message is the caller's - wrap the call in
# `|| die ...' - because what a failed command means is written where that
# command is, not in here.
step() {
    local description=\"$1\" started status
    shift
    log \"  .. $description\"
    started=$SECONDS
    \"$@\"
    status=$?
    log \"  ok $description ($((SECONDS - started))s)\"
    return $status
}
# A question that is left before the disk is written is a way out, not a
# failure: nothing has been touched, the disk is still the machine's own, and
# the screen says so instead of showing the message a half-written disk gets.
# `work' sets `writing', and after that the same answer means what it says.
writing=0
cancel() {
    if [ \"$writing\" = 1 ]; then
        die \"cancelled while writing: ${target_label:-the target} may be half written\"
    fi
    log 'cancelled: nothing has been written'
    ui_msg $\"Nothing has been written.

The disk was not touched, and this machine is still the medium it booted from.
Run heks-install again when you are ready.\"
    exit 0
}
# A failure is said twice over.  On stderr, because stdout may be a command
# substitution holding an answer and a message written into that is swallowed;
# and on the screen, because a wizard that vanishes leaves a person with a login
# prompt and half a disk, with nothing to say what happened.  The screen waits
# for the acknowledgement, so the last thing on the console is the failure.
#
# What it also does is put the machine back the way a second attempt wants to
# find it: the target unmounted and the container closed.  A disk that is half
# written and still mounted is a retry that fails somewhere nobody can explain -
# `wipefs` on a mounted device, a `mount` whose mountpoint is busy - and the
# person reads a second failure that has nothing to do with the first.  The
# cleanup says what it managed, and a cleanup failure is not a second failure.
cleaning=0
die() {
    stop_log_window
    # The phase is part of what failed: `line 1187' is a fact about the script,
    # and `the disk' is a fact about the install.  A person reading the console
    # needs the second one to know whether the disk was touched.
    if [ \"${phase_name}\" != '' ]; then
        log \"FAILED in phase $steps/<phase_total> '$phase_name': $*\" >&2
    else
        log \"FAILED: $*\" >&2
    fi
    log \"the whole record is $LOG\" >&2
    # The same lines again, without `log''s ceremony: the log window set
    # `console_log' to 0 while it was up, and the box below is the other place a
    # person can read this.  A failure that reaches neither is a console that
    # becomes a shell prompt with no reason on it.
    if [ \"${phase_name}\" != '' ]; then
        printf 'heks-install: the install stopped in phase %s (%s): %s\\n' \\
            \"$steps\" \"$phase_name\" \"$*\" >&2
    else
        printf 'heks-install: the install stopped: %s\\n' \"$*\" >&2
    fi
    printf 'heks-install: the whole record is %s\\n' \"$LOG\" >&2
    if [ \"${disk_ready:-0}\" = 1 ] && [ \"$cleaning\" = 0 ]; then
        cleaning=1
        log 'putting the machine back the way a second attempt wants it'
        if umount -R \"$target\" >/dev/null 2>&1; then
            log 'the target is unmounted again'
        else
            log \"the target could not be unmounted: umount -R $target\"
        fi
        if cryptsetup status cryptroot >/dev/null 2>&1; then
            if cryptsetup close cryptroot 2>/dev/null; then
                log 'the container is closed again'
            else
                log 'the container could not be closed: cryptsetup close cryptroot'
            fi
        fi
    fi
    if command -v ui_msg >/dev/null 2>&1; then
        ui_msg $\"The install stopped.

$*

Nothing after this point ran, and ${target_label:-the disk} may be half written.  The
whole record is $LOG: read it, then run heks-install again.\" >/dev/null || true
    fi
    exit 1
}
trap 'die \"line $LINENO: $BASH_COMMAND\"' ERR

target=~a
placeholder_user=~a
payload=~a

if [ \"$(id -un)\" != root ]; then
    echo $\"heks-install partitions a disk and writes another system: run it as root\" >&2
    exit 1
fi

# One wizard at a time.  The medium starts this on the console and offers it
# again from its window, and two of them on one machine is a partition table
# written under the other's feet - the filesystems, the LUKS header and the
# tarball unpack all happen after the confirmation, and none of it is guarded by
# anything else.
exec 9>~a
flock -n 9 || die 'another heks-install is already running'

# Which firmware this machine booted from decides the mode it starts on.
if [ -d /sys/firmware/efi ]; then
    default_mode=uefi
    other_mode=mbr
else
    default_mode=mbr
    other_mode=uefi
fi

# How expensive the passphrase may be is a question about this machine, not about
# the layout: Argon2id locking a gibibyte of memory is right on a workstation and
# is a machine that cannot boot when its initramfs has to allocate that much on a
# laptop with two.  The answer is the most this machine can afford, up to the
# cost the plan asks for, and it is logged so the value is never a mystery.
pbkdf_limit=~a
mem_kb=$(awk '/^MemTotal:/ { print $2 }' /proc/meminfo 2>/dev/null || echo 0)
if [ \"${mem_kb:-0}\" -ge 4194304 ]; then
    pbkdf_memory=$pbkdf_limit
elif [ \"${mem_kb:-0}\" -ge 2097152 ]; then
    pbkdf_memory=524288
else
    pbkdf_memory=262144
fi

mode_label() {
    case \"$1\" in
        uefi) printf '%s\\n' $\"UEFI (recommended)\" ;;
        mbr) printf '%s\\n' $\"Legacy MBR (no EFI firmware)\" ;;
        *) printf '%s\\n' \"$1\" ;;
    esac
}

# The layouts, as the screens name them.  The menu's own items are rendered into
# ask_layout - a label is a sentence, and a menu handed one long string splits it
# at every space - and the summary and the last screen call this.
layout_label() {
    case \"$1\" in
        luks-btrfs)
            printf '%s\\n' $\"One disk, encrypted (LUKS2 + BTRFS), everything on it erased\" ;;
        btrfs)
            printf '%s\\n' $\"One disk, unencrypted (BTRFS), everything on it erased\" ;;
        existing) printf '%s\\n' $\"Partitions I have already made - nothing is erased\" ;;
        *) printf '%s\\n' \"$1\" ;;
    esac
}

# What the layout says about the disk in the summary, and what the passphrase
# screen is for: one place, so the two cannot disagree.
partition_summary() {
    if [ \"$layout\" = existing ]; then
        printf '/ on %s, /boot on %s' \"$root_part\" \"$boot_part\"
        [ -z \"$esp_part\" ] || printf ', ESP on %s' \"$esp_part\"
        return 0
    fi
    if [ \"$mode\" = uefi ]; then
        printf 'ESP <esp_size>, /boot <boot_size> ext4, rest '
    else
        printf '/boot <boot_size> ext4, rest '
    fi
    if [ \"$layout\" = luks-btrfs ]; then
        printf 'LUKS2 + BTRFS'
    else
        printf 'BTRFS'
    fi
}
"
                            (installer-log)
                            (installer-target)
                            placeholder
                            (format #f "~a/~a-~a-rootfs.~a.tar.xz"
                                    (installer-payload-dir) image-name (image-version)
                                    (xbps-arch))
                            (installer-lock)
                            (installer-pbkdf-memory))
                    #:values values)
                   (installer-fill
                    (string-append (installer-careful-lines)
                                   (installer-questions-lines)
                                   "\n"
                                   (installer-run-lines))
                    #:values values)
                   ;; The medium runs this file; the spec's fake disk sources it, and a
                   ;; sourced file that runs the questions would be answering them from the
                   ;; test's own stdin.  Entering through `main' is what makes it a program.
                   "
if [ \"${BASH_SOURCE[0]}\" = \"$0\" ]; then
    main \"$@\"
fi
")))
      ;; The count in every phase banner is the phases this script carries, not a
      ;; number written beside them: a phase added or removed is a banner that
      ;; still tells the truth.
      (string-replace-substring script "<phase_total>"
                                (number->string (installer-phase-count script))))))

(define (installer-phase-count script)
  "Return how many phases @var{script} declares.

A phase is a `phase' line in the work, and the banner counts them so a person
reading `phase 6/9' knows what is left.  Counting the text is what keeps the two
from drifting: the number is never written by hand."
  (count (lambda (line) (not (eq? #f (string-contains line "phase '"))))
         (string-split script #\newline)))

;; ===========================================
;; Writing it
;; ===========================================

(define* (install-installer-config #:key (dir (image-payload-dir)))
  "Write @file{heks-install} into @var{dir} and return the path.

It is written executable: the medium runs it as root, and the rootfs build
installs the same file into @file{/usr/local/bin}."
  (ensure-directory-tree! dir)
  (install-config-file! #:name (installer-script-filename)
                        #:dir dir
                        #:contents (installer-script)
                        #:perms 493)
  (format #f "~a/~a" dir (installer-script-filename)))
