#!/bin/bash
# heks-linux
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>

# ====== a disk that does not exist ======
#
# heks-install is one shell script that turns six answers into a disk, and the
# failures it has had were all ordering: a filesystem made before the partition
# it lives on existed, a mountpoint made before its parent was mounted, an ESP
# mounted before the boot partition it sits inside.  Each of those only happens
# on a real disk, and "a machine with a spare disk" is not something a test can
# ask for.  So the tools are stubs, the devices are directories, and the machine
# is this one.
#
#   fake-disk.sh SCRIPT MODE SCRATCH ANSWERS
#
# SCRIPT is the rendered heks-install.  It is sourced, not run: the script only
# enters through `main' when it is executed, so sourcing gives its functions and
# its top-level setup - the log, the lock, the answers' defaults - and then this
# harness sets the answers and calls `work'.  MODE is the firmware the answers
# name, SCRATCH is where the fake devices and the record of what was done live,
# and ANSWERS is a file of the keystrokes the screens ask for.
#
# Four things are modelled, because they are what the real commands fail on:
#
# - a partition does not exist until the kernel has been told about the new
#   table.  `parted` writes the table, `partprobe` is what makes /dev/vda1
#   appear, and `mkfs` on a partition that `parted` made but nothing probed is
#   the "no such device or address" it is on a real disk;
# - a device has to exist before anything is written to it, so a filesystem
#   created on a partition that was never made fails here too;
# - a mountpoint has to exist before it is mounted on, and mounting a filesystem
#   over a directory hides what was in it.  That is the trap a layout falls into
#   when it makes a mountpoint before mounting its parent: /boot/efi made while
#   only the root subvolume is mounted is gone the moment /boot is mounted over
#   it, and the mount under it then fails;
# - what runs inside the new system is recorded and not run: the programs are
#   the installed system's, and there is no installed system here.
#
# Every mount and every chroot is printed as it happens, in the order it
# happened, so a spec can say what was done in what order.  SCRIPT's exit status
# is this script's.

set -euo pipefail

script=$1
firmware=$2
scratch=$3
answers=$4

mkdir -p "$scratch/devs" "$scratch/stash" "$scratch/bin"

# A PATH of our own: the tools the script and this harness need, and nothing
# else.  `dialog' is deliberately not among them, so the wizard takes the plain
# path - one question, one line of stdin - which is what a person on a medium
# without dialog sees.
for tool in awk basename cat chmod dirname grep head install ln ls mkdir mktemp mv \
            rm sed stat sync tar tee touch tr wc; do
    found=$(command -v "$tool") \
        || { printf 'fake-disk: %s is not on PATH\n' "$tool" >&2; exit 1; }
    ln -sf "$found" "$scratch/bin/$tool"
done
PATH=$scratch/bin
export PATH

# The machine: one disk, empty, that is not the one this system runs from.
fake_disk=${FAKE_DISK:-/dev/vda}
fake_size=${FAKE_SIZE:-34359738368}

# The account the answers name, as the target's own database would report it.
# The installer asks the chroot for these rather than assuming them, and hands
# the files in the new home over with them: an install whose ~/.config stays
# root's is a render that cannot write the account's own directories.
fake_uid=1000
fake_gid=1000

name() { printf '%s' "$1" | tr '/' '-'; }
tree_of() { printf '%s/devs/%s' "$scratch" "$(name "$1")"; }
last() { local word=''; for word in "$@"; do :; done; printf '%s' "$word"; }

# Does DEVICE exist?  Only /dev is the disk's; a mount of /proc or of an
# efivarfs names no device at all.  A stub fails the way the command it stands
# for fails - a return, not an exit - so the script's own `trap' says what
# happened and the screen shows it, as on a real disk.
present() {
    case "$1" in
        /dev/*)
            [ -d "$(tree_of "$1")" ] && return 0
            printf '%s: %s: no such device or address\n' \
                   "${FUNCNAME[1]:-fake-disk}" "$1" >&2
            return 1 ;;
    esac
}

# DEVICE now exists and holds nothing: a new filesystem, or a freshly opened
# container.
fresh() {
    rm -rf "$(tree_of "$1")"
    mkdir -p "$(tree_of "$1")"
}

# Where the entries the firmware would keep are recorded, and what a machine that
# has been installed before already has: one entry for the system that used to be
# on this disk, and one named after this tree pointing at the disk before it.
firmware_entries() { printf '%s/efi-entries' "$scratch"; }
seed_firmware() {
    mkdir -p "$scratch"
    printf 'Boot0001* ubuntu\nBoot0002* heks \\EFI\\heks\\grubx64.efi\n' \
        > "$(firmware_entries)"
}

seed_firmware
mkdir -p "$(tree_of "$fake_disk")"
pending=$scratch/partitions
: > "$pending"

# The partitions the table holds but the kernel has not been told about yet.
# This is the whole point of the harness: `parted' writes them here, and only a
# probe publishes them as devices.
publish() {
    local dev index
    while read -r dev index; do
        [ -n "$dev" ] || continue
        mkdir -p "$scratch/devs/${dev}${sep}${index}"
    done < "$pending"
}

wipefs() { :; }
swapoff() { :; }
shred() {
    local word
    for word in "$@"; do
        case "$word" in
            -*) ;;
            *) rm -f "$word" ;;
        esac
    done
}

parted() {
    local dev='' command=''
    # parted -s "$disk" [unit MiB] COMMAND ...
    while [ $# -gt 0 ]; do
        case "$1" in
            -s|-m) shift ;;
            -a*) shift 2 ;;
            *) break ;;
        esac
    done
    dev=$1
    shift
    while [ $# -gt 0 ]; do
        case "$1" in
            unit) shift 2 ;;
            -*) shift ;;
            *) break ;;
        esac
    done
    present "$dev" || return 1
    command=$1
    shift
    case "$command" in
        mklabel)
            # A new table: whatever partitions the disk had are gone.
            for word in "$scratch"/devs/"$(name "$dev")"[0-9]*; do
                [ -d "$word" ] && rm -rf "$word"
            done
            : > "$pending" ;;
        mkpart)
            # The table holds the partition; the device node is the kernel's to
            # publish, and `partprobe' is what asks it to.
            count=$(grep -c "^$(name "$dev") " "$pending" || true)
            printf '%s %s\n' "$(name "$dev")" "$((count + 1))" >> "$pending" ;;
        set) : ;;
        *)
            printf 'fake-disk: parted %s: not modelled\n' "$command" >&2
            exit 1 ;;
    esac
}

partprobe() {
    present "$1" || return 1
    publish
}

# `udevadm settle' waits for the nodes udev is making, so it publishes them too.
udevadm() {
    case "${1:-}" in
        settle) publish ;;
    esac
}

mkfs.vfat() { present "$(last "$@")" || return 1; fresh "$(last "$@")"; }
mkfs.ext4() { present "$(last "$@")" || return 1; fresh "$(last "$@")"; }
mkfs.btrfs() { present "$(last "$@")" || return 1; fresh "$(last "$@")"; }

cryptsetup() {
    local what=$1
    shift
    case "$what" in
        luksFormat) present "$(last "$@")" || return 1 ;;
        luksUUID) printf '6666-luks\n' ;;
        open)
            local src='' opened=''
            while [ $# -gt 0 ]; do
                case "$1" in
                    --key-file) shift 2 ;;
                    -*) shift ;;
                    *) if [ -z "$src" ]; then src=$1; else opened=$1; fi; shift ;;
                esac
            done
            [ -n "$opened" ] || { printf 'fake-disk: cryptsetup open: no name\n' >&2; return 1; }
            present "$src" || return 1
            fresh "/dev/mapper/$opened" ;;
        close) : ;;
        *)
            printf 'fake-disk: cryptsetup %s: not modelled\n' "$what" >&2
            exit 1 ;;
    esac
}

btrfs() {
    [ "$1" = subvolume ] \
        || { printf 'fake-disk: btrfs %s: not modelled\n' "$1" >&2; return 1; }
    shift
    [ "$1" = create ] \
        || { printf 'fake-disk: btrfs subvolume %s: not modelled\n' "$1" >&2; return 1; }
    shift
    # btrfs refuses to create a subvolume whose parent is not there, and so does
    # mkdir: the layout's own mountpoints are what this checks.
    mkdir "$(last "$@")"
}

# The identifiers a filesystem would report, one per device the layout makes.
blkid() {
    local what=UUID device
    # `blkid -U UUID' is the question the installer's proof asks: does the UUID
    # this fstab mounts name a device that is here.  The three identifiers the
    # fake disk reports are the three it answers with.
    case "$*" in
        *" -U "*)
            case "$*" in
                *5555-root*|*1111-boot*|*2222-esp*) printf '/dev/fake\n' ;;
                *) return 2 ;;
            esac
            return 0 ;;
    esac
    case " $* " in *" TYPE "*) what=TYPE ;; esac
    device="$(last "$@")"
    if [ "$what" = TYPE ]; then
        case "$device" in
            "${boot_part:-}") printf 'ext4\n' ;;
            "${esp_part:-}") printf 'vfat\n' ;;
            *) printf 'btrfs\n' ;;
        esac
        return 0
    fi
    case "$device" in
        /dev/mapper/cryptroot) printf '5555-root\n' ;;
        "${boot_part:-}") printf '1111-boot\n' ;;
        "${esp_part:-}") printf '2222-esp\n' ;;
        *) printf '9999-unknown\n' ;;
    esac
}

# --- the swap file ----------------------------------------------------------
# A real fallocate asks for four gibibytes of scratch space and a real mkswap
# writes a header the next boot would try to use.  The file's existence and the
# fstab row that names it are what the install is judged by here.
chattr() { [ -n "${1:-}" ] && shift; [ -n "${1:-}" ] || return 1; }
fallocate() { local target; target="$(last "$@")"; : > "$target"; }
mkswap() { local target; target="$(last "$@")"; printf 'SWAPSPACE2\n' > "$target"; }
swapon() { :; }

# --- the machine ------------------------------------------------------------

id() {
    case "${1:-}" in
        -un|-nu) printf 'root\n' ;;
        *) printf 'uid=0(root) gid=0(root)\n' ;;
    esac
}

flock() { :; }
sync() { :; }
# A machine with no network is a supported install: FAKE_OFFLINE makes the
# wizard's own question - is this machine on one - answer no, which is what skips
# the stores, the extras and the update and leaves the first boot to finish it.
ping() { [ "${FAKE_OFFLINE:-0}" = 1 ] && return 1; return 0; }
findmnt() { printf '/dev/medium1\n'; }

# What the new system's files are handed over with.  The installer computes the
# ids inside the chroot - the account there was renamed, so its name does not
# resolve out here - and this is where that answer comes from.  The line is
# printed rather than performed: nothing here is root, and the question a spec
# asks is which tree was handed over, not who the filesystem says owns it.
chown() {
    printf 'chown %s\n' "$*"
}

# The disks on the machine, and how big the one under test is.  The mountpoints
# are empty: this disk is not the one the live system runs from.
lsblk() {
    case "$*" in
        "-dpno NAME") printf '%s\n' "$fake_disk" ;;
        # A partition's parent: the disk the BIOS boot code has to go on, which
        # is the one question a layout built from somebody else's partitions
        # cannot answer from its answers.
        *PKNAME*) printf '%s\n' "$(basename "$fake_disk")" ;;
        *SIZE*) printf '%s\n' "$fake_size" ;;
        # What is mounted from a device - the question the preflight asks before
        # it lets the disk be written.  Empty is the normal answer, and the one
        # case that sets FAKE_MOUNTED is a disk somebody is using.
        *MOUNTPOINT*) if [ -n "${FAKE_MOUNTED:-}" ]; then printf '%s\n' "$FAKE_MOUNTED"; fi ;;
        *) : ;;
    esac
}

chroot() {
    local root=$1
    shift
    [ -n "$root" ] || { printf 'fake-disk: chroot: no target\n' >&2; return 1; }
    # `id' is the one question a chroot answers with a value rather than a
    # record: the installer reads the account's ids out of the target's own
    # database, because the account was renamed in there and cannot be resolved
    # out here.
    case "${1:-}" in
        id)
            case "${2:-}" in
                -u) printf '%s\n' "$fake_uid"; return 0 ;;
                -g) printf '%s\n' "$fake_gid"; return 0 ;;
            esac ;;
        # `chpasswd' reads `account:password' on stdin and writes the hash into
        # the target's shadow.  The stub models that write, and models it
        # *only* as far as a spec can see it: the image ships a locked hash, the
        # installer's `-c SHA512' is what replaces it, and an install that
        # walked Void's `pam_permit' stack instead would leave the `!' there.
        # That was a real bug of this installer's - every prompt refused every
        # password - and this is where a test can say so.
        chpasswd)
            # FAKE_NO_PASSWORD is the install that walked Void's `pam_permit'
            # stack: it exits 0 having written nothing, and the account keeps the
            # locked hash.  That is the failure the proof has to catch.
            if [ "${FAKE_NO_PASSWORD:-0}" = 1 ]; then
                cat > /dev/null
                printf 'chroot chpasswd (wrote nothing)\n'
                return 0
            fi
            local line name hash
            while IFS=: read -r name _; do
                [ -n "$name" ] || continue
                hash='$6$fake$hash'
                if [ -f "$root/etc/shadow" ]; then
                    awk -F: -v name="$name" -v hash="$hash" 'BEGIN { OFS = ":" }
                        $1 == name { $2 = hash }
                        { print }' "$root/etc/shadow" > "$root/etc/shadow.new"
                    mv "$root/etc/shadow.new" "$root/etc/shadow"
                else
                    printf '%s:%s:19000::::::\n' "$name" "$hash" >> "$root/etc/shadow"
                fi
            done
            printf 'chroot chpasswd\n' ;;
        # `grub-install' is the one command here whose *effect* the boot tests
        # are about: the loader it writes is the file the firmware looks for, so
        # the stub writes it into the tree the installer mounted - a loader
        # written before the ESP was mounted lands in the stash the mount model
        # keeps, which is the bug that model exists for.  The firmware's own
        # entries are recorded beside the disk, with a stale one seeded, because
        # that is what a machine that has been installed before has.
        # The account's own database is the thing the installer's proof reads, so
        # the commands that rewrite it are modelled on the files rather than
        # stubbed into nothing: `usermod -l' renames the account in passwd,
        # shadow and group, `usermod -d' points it at its home, `groupmod -n'
        # renames the group, and `gpasswd -d' takes the name out of one.  An
        # install that never renamed the account would leave a shadow entry the
        # new name does not have - which is the "no password" the proof exists to
        # catch.
        usermod)
            local original="$*" mode='' new_name='' new_home='' name='' groups='' word
            while [ $# -gt 0 ]; do
                case "$1" in
                    -l) mode=login; new_name=$2; shift 2 ;;
                    -d) mode=home; new_home=$2; shift 2 ;;
                    -aG) mode=groups; groups=$2; shift 2 ;;
                    -m) shift ;;
                    -*) shift ;;
                    *) name=$1; shift ;;
                esac
            done
            case "$mode" in
                login)
                    for file in passwd shadow group; do
                        [ -f "$root/etc/$file" ] || continue
                        sed -i "s/^$name:/$new_name:/" "$root/etc/$file"
                    done ;;
                home)
                    if [ -n "$name" ] && [ -d "$root/home/$name" ]; then
                        mv "$root/home/$name" "$root$new_home"
                    fi
                    awk -F: -v name="$name" -v home="$new_home" 'BEGIN { OFS = ":" }
                        $1 == name { $6 = home }
                        { print }' "$root/etc/passwd" > "$root/etc/passwd.new"
                    mv "$root/etc/passwd.new" "$root/etc/passwd" ;;
                groups)
                    # FAKE_NO_WHEEL is the `usermod' the installer forgives: it
                    # fails, the `|| true' beside it carries on, and the account
                    # never joins the group the sudoers rule names.  It is the
                    # install that used to report itself finished with a rule
                    # nobody could use.
                    if [ "${FAKE_NO_WHEEL:-0}" = 1 ]; then
                        return 1
                    fi
                    for group in $(printf '%s' "$groups" | tr ',' ' '); do
                        # An `&&' here would be a function that returns 1 when the
                        # account is not already in the group - which, under the
                        # harness's `set -e', is the install stopping in a phase
                        # that had already succeeded.
                        if grep -q "^$group:.*[[:space:],:]$name\\b" "$root/etc/group"; then
                            continue
                        fi
                        awk -F: -v group="$group" -v name="$name" 'BEGIN { OFS = ":" }
                            $1 == group { $4 = ($4 == "" ? name : $4 "," name) }
                            { print }' "$root/etc/group" > "$root/etc/group.new"
                        mv "$root/etc/group.new" "$root/etc/group"
                    done ;;
            esac
            printf 'chroot %s\n' "$original" ;;
        groupmod)
            local original="$*" new_name='' old_name=''
            while [ $# -gt 0 ]; do
                case "$1" in
                    -n) new_name=$2; shift 2 ;;
                    -*) shift ;;
                    *) old_name=$1; shift ;;
                esac
            done
            sed -i "s/^$old_name:/$new_name:/" "$root/etc/group"
            printf 'chroot %s\n' "$original" ;;
        gpasswd)
            local original="$*" who='' group=''
            case "${1:-}" in
                -d) who=$2; group=$3 ;;
                *) group=$2; who=$3 ;;
            esac
            awk -F: -v group="$group" -v who="$who" 'BEGIN { OFS = ":" }
                $1 == group {
                    members = ""
                    count = split($4, list, ",")
                    for (i = 1; i <= count; i++) {
                        if (list[i] == who) continue
                        members = (members == "" ? list[i] : members "," list[i])
                    }
                    $4 = members
                }
                { print }' "$root/etc/group" > "$root/etc/group.new"
            mv "$root/etc/group.new" "$root/etc/group"
            printf 'chroot %s\n' "$original" ;;
        # `grub-mkconfig -o FILE' writes the menu from /etc/default/grub and the
        # kernels in /boot - the two things it reads on a real machine.  The
        # installer's proof asks whether the menu names the root UUID it made, so
        # the stub has to write what a real one would write, from the file the
        # installer wrote a phase earlier.
        grub-mkconfig)
            local original="$*" out='' word cmdline kernel
            for word in "$@"; do
                case "$word" in
                    -o) ;;
                    /*) out=$word ;;
                esac
            done
            [ -n "$out" ] || out=/boot/grub/grub.cfg
            # The installer writes the command line into GRUB_CMDLINE_LINUX_DEFAULT,
            # which is the one a real grub-mkconfig puts on the default entry;
            # GRUB_CMDLINE_LINUX reaches every entry and is read second.
            cmdline="$(sed -n \
                -e 's/^GRUB_CMDLINE_LINUX_DEFAULT="\(.*\)"/\1/p' \
                -e 's/^GRUB_CMDLINE_LINUX="\(.*\)"/\1/p' \
                "$root/etc/default/grub" 2>/dev/null | head -1)"
            kernel="$(ls "$root"/boot/vmlinuz* 2>/dev/null | head -1)"
            kernel=${kernel#"$root"}
            mkdir -p "$(dirname "$root$out")"
            {
                printf 'menuentry %s {\n' "Heks GNU/Linux"
                [ -z "$kernel" ] || printf '  linux %s %s\n' "$kernel" "$cmdline"
            } > "$root$out"
            printf 'chroot %s\n' "$original" ;;
        grub-install)
            local efi_dir='' entry_id=heks removable=0 word
            for word in "$@"; do
                case "$word" in
                    --efi-directory=*) efi_dir=${word#--efi-directory=} ;;
                    --bootloader-id=*) entry_id=${word#--bootloader-id=} ;;
                    --removable) removable=1 ;;
                esac
            done
            if printf '%s\n' "$*" | grep -q -- '--target=i386-pc'; then
                mkdir -p "$root/boot/grub/i386-pc"
                printf 'core image\n' > "$root/boot/grub/i386-pc/core.img"
                printf 'GRUB\n' > "$(tree_of "$disk")/boot-sector"
            elif [ "$removable" = 1 ]; then
                mkdir -p "$root${efi_dir:-/boot/efi}/EFI/BOOT"
                : > "$root${efi_dir:-/boot/efi}/EFI/BOOT/BOOTX64.EFI"
            else
                mkdir -p "$root${efi_dir:-/boot/efi}/EFI/$entry_id"
                : > "$root${efi_dir:-/boot/efi}/EFI/$entry_id/grubx64.efi"
            fi
            printf 'chroot %s\n' "$*"
            return 0 ;;
        # The firmware's variables: `-c' adds an entry, `-b ID -B' removes one,
        # and anything else prints the list - which is all the installer asks of
        # it, and enough for a spec to say what the machine would boot.
        efibootmgr)
            # `$1' is the program itself here: the option is the word after it,
            # and a case over `$1' would answer the list for every question.
            local command=$*
            shift
            case "${1:-}" in
                -c) printf 'Boot0003* heks \\EFI\\heks\\grubx64.efi\n' \
                        >> "$(firmware_entries)" ;;
                -b) grep -v "^Boot${2:-none}" "$(firmware_entries)" \
                        > "$(firmware_entries).new" 2>/dev/null || true
                    mv "$(firmware_entries).new" "$(firmware_entries)" 2>/dev/null || true ;;
                *) cat "$(firmware_entries)" 2>/dev/null || true ;;
            esac
            printf 'chroot %s\n' "$command"
            return 0 ;;
    esac
    printf 'chroot %s\n' "$*"
}

# --- the mounts -------------------------------------------------------------

# What a mount hid, per mountpoint: a mounted filesystem has a root of its own,
# and the directory underneath is not in it.
hidden_for() { printf '%s/stash/%s' "$scratch" "$(name "$1")"; }

mount() {
    local src='' dst='' hidden
    while [ $# -gt 0 ]; do
        case "$1" in
            -o|-t) shift 2 ;;
            -*) shift ;;
            *) if [ -z "$src" ]; then src=$1; else dst=$1; fi; shift ;;
        esac
    done
    [ -n "$dst" ] || { printf 'fake-disk: mount: no mountpoint\n' >&2; return 1; }
    present "$src" || return 1
    if [ ! -d "$dst" ]; then
        printf 'mount: %s: mount point does not exist\n' "$dst" >&2
        return 1
    fi
    printf 'mount %s %s\n' "$src" "$dst"
    hidden=$(hidden_for "$dst")
    mkdir -p "$hidden"
    if [ -n "$(ls -A "$dst")" ]; then
        shopt -s dotglob nullglob
        mv "$dst"/* "$hidden"/
        shopt -u dotglob nullglob
    fi
}

umount() {
    local dst='' hidden word
    for word in "$@"; do
        case "$word" in
            -*) ;;
            *) dst=$word ;;
        esac
    done
    [ -n "$dst" ] || { printf 'fake-disk: umount: no mountpoint\n' >&2; return 1; }
    printf 'umount %s\n' "$dst"
    hidden=$(hidden_for "$dst")
    [ -d "$hidden" ] || return 0
    if [ -n "$(ls -A "$hidden")" ]; then
        shopt -s dotglob nullglob
        mv "$hidden"/* "$dst"/
        shopt -u dotglob nullglob
    fi
    rm -rf "$hidden"
}

# --- the medium -------------------------------------------------------------

# The system the medium carries, as a tarball: the directories a rootfs has, and
# the files the installer edits - sudo's own `sudoers' with its wheel line
# commented out, the drop-in this tree adds beside it, and the setup command it
# runs in the target.
rootfs=$scratch/rootfs
medium() {
    local tree
    for tree in boot dev etc/default home proc root run sys usr/local/bin \
                var/log; do
        mkdir -p "$rootfs/$tree"
    done
    # The boot files the installer's proof looks for: a kernel and an initramfs
    # are what a boot menu can name, and a payload without them is a disk that
    # would not boot.  The names are Void's.  FAKE_NO_KERNEL leaves the kernel
    # out, which is the payload the proof has to refuse.
    printf 'fake kernel\n' > "$rootfs/boot/vmlinuz-6.6.0-heks"
    if [ "${FAKE_NO_KERNEL:-0}" = 1 ]; then
        rm -f "$rootfs/boot/vmlinuz-6.6.0-heks"
    fi
    printf 'fake initramfs\n' > "$rootfs/boot/initramfs-6.6.0-heks.img"
    # The account the medium builds, as the target's own database holds it: the
    # id the `id' stub reports, a home and a shell, and - in shadow - a locked
    # hash, which is what the image ships and what `chpasswd -c SHA512' is there
    # to replace.  A spec can therefore say whether the password was written.
    printf 'root:x:0:0:root:/root:/bin/bash\nheks:x:1000:1000:Heks:/home/heks:/bin/bash\n' \
        > "$rootfs/etc/passwd"
    printf 'root:!:19000::::::\nheks:!:19000::::::\n' > "$rootfs/etc/shadow"
    printf 'root:x:0:\nwheel:x:10:heks\nheks:x:1000:\n' > "$rootfs/etc/group"
    mkdir -p "$rootfs/home/heks"
    # What Void's sudo ships, as sudo spells it: the wheel line commented out,
    # and `(ALL:ALL)' - the installer may not depend on this wording, which is
    # why it writes a drop-in instead of editing this file.
    printf '%s\n' '# %wheel ALL=(ALL:ALL) ALL' > "$rootfs/etc/sudoers"
    # And the drop-in the image's payload carries, which is how the account the
    # image builds can administer the machine before the installer touches it.
    mkdir -p "$rootfs/etc/sudoers.d"
    printf '%s\n' '%wheel ALL=(ALL:ALL) ALL' > "$rootfs/etc/sudoers.d/10-heks-wheel"
    chmod 440 "$rootfs/etc/sudoers.d/10-heks-wheel"
    : > "$rootfs/usr/local/bin/heks-setup"
    # The payload carries NetworkManager's service, which is what the installer
    # enables at boot when it copies the connections over.
    mkdir -p "$rootfs/etc/sv/NetworkManager"
    printf '#!/bin/sh\nexec NetworkManager\n' > "$rootfs/etc/sv/NetworkManager/run"
    chmod 755 "$rootfs/etc/sv/NetworkManager/run"
    # And the boot menu's theme and entries, which the installer only has to
    # keep and chmod: the wizard writes /etc/default/grub and nothing else here.
    mkdir -p "$rootfs/boot/grub/themes/heks" "$rootfs/etc/grub.d"
    printf 'desktop-image: "matrix.png"\n' > "$rootfs/boot/grub/themes/heks/theme.txt"
    printf '#!/bin/sh\necho "menuentry 40_custom"\n' > "$rootfs/etc/grub.d/40_custom"
    chmod 600 "$rootfs/etc/grub.d/40_custom"
    # Named as the installer names it; the content is an uncompressed tar, which
    # tar reads back either way.
    install -d -m 755 "$(dirname "$payload")"
    tar -cf "$payload" -C "$rootfs" .
    # Three ways a medium disappoints a person, each of which the installer has
    # to refuse *before* it erases anything: a payload that cannot be read as a
    # tarball, one with no kernel in it (so the machine would not boot), and - in
    # the `chpasswd' stub below - a password that was never written.
    if [ "${FAKE_PAYLOAD_BROKEN:-0}" = 1 ]; then
        printf 'this is not a tarball\n' > "$payload"
    fi
}

# --- the install ------------------------------------------------------------

exec 0< "$answers"

# shellcheck source=/dev/null
. "$script"

# The answers a person would have typed.  The questions are the script's and are
# checked as text; what is run here is the work they carry out.
layout=${FAKE_LAYOUT:-luks-btrfs}
mode=$firmware
disk=$fake_disk
hostname=box
timezone=Europe/Madrid
locale=en_US
keymap=es
user_name=joe
home=/home/joe
userpass=hunter2hunter2
rootpass=hunter2hunter2
# The account administers the machine unless the run says otherwise: the two
# arms of that answer are different commands, and the spec runs both.
admin=${FAKE_ADMIN:-yes}
# The swap file's size, in GiB, and the partitions of the layout that mounts
# ones a person made: the spec runs one of each.
swap=${FAKE_SWAP:-4}
if [ "$layout" = existing ]; then
    root_part=${FAKE_ROOT:-/dev/vda3}
    boot_part=${FAKE_BOOT:-/dev/vda2}
    esp_part=${FAKE_ESP:-/dev/vda1}
fi
# The connections the medium saved: one it was told to keep, one it invented for
# a device - and that second one has a space in its file name, which is why the
# installer's copy quotes what it copies.
nm_profile_dirs="$scratch/nm-etc $scratch/nm-run"
mkdir -p "$scratch/nm-etc" "$scratch/nm-run"
printf '[connection]\nid=heks-test\npsk=secret\n' \
       > "$scratch/nm-etc/heks-test.nmconnection"
printf '[connection]\nid=Wired connection 1\n' \
       > "$scratch/nm-run/Wired connection 1.nmconnection"
extras=checkouts
keyfile=$scratch/key
: > "$keyfile"

# /mnt exists on the medium; the script only makes its own target after the
# first mount, because that mount is what proves the container opened.
mkdir -p "$target"
medium

# The existing-partitions layout is handed devices instead of making them: the
# person partitioned the disk before this wizard started, so the nodes are here
# already and nothing probes a table.
if [ "$layout" = existing ]; then
    for device in "$root_part" "$boot_part" "${esp_part:-}"; do
        [ -n "$device" ] || continue
        mkdir -p "$(tree_of "$device")"
    done
fi

work
