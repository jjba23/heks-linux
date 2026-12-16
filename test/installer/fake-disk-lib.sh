#!/bin/bash
# heks-linux
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>

# ====== the machine the installer runs against ======
#
# The commands a real install calls, modelled as shell functions: `parted'
# writes a table the kernel has not read, `partprobe' is what publishes it, a
# mountpoint has to exist before a filesystem is mounted on it, and what runs
# inside the target is recorded and not run.
#
# This file is sourced by two things: `fake-disk.sh', which does the one-time
# setup and runs the program, and the dispatcher every modelled command is
# routed through, which is one process per call.
#
# Everything here reads its state from the environment, because each call is a
# new process: FAKE_DISK, FAKE_MODE, FAKE_SIZE, FAKE_UID, FAKE_GID,
# HEKS_SCRATCH, HEKS_PAYLOAD, HEKS_ROOT.

scratch=${HEKS_SCRATCH:?}
firmware=${FAKE_MODE:?}
fake_disk=${FAKE_DISK:-/dev/vda}
fake_size=${FAKE_SIZE:-34359738368}
fake_uid=${FAKE_UID:-1000}
fake_gid=${FAKE_GID:-1000}
payload=${HEKS_PAYLOAD:?}
rootfs=${HEKS_ROOT:?}
pending=$scratch/partitions

name() { printf '%s' "$1" | tr '/' '-'; }
tree_of() { printf '%s/devs/%s' "$scratch" "$(name "$1")"; }
last() { local word=''; for word in "$@"; do :; done; printf '%s' "$word"; }

# Does DEVICE exist?  Only /dev is the disk's; a mount of /proc or of an
# efivarfs names no device at all.
present() {
    case "$1" in
        /dev/*)
            [ -d "$(tree_of "$1")" ] && return 0
            printf '%s: %s: no such device or address\n' \
                   "${FUNCNAME[1]:-fake-disk}" "$1" >&2
            return 1 ;;
    esac
}

fresh() {
    rm -rf "$(tree_of "$1")"
    mkdir -p "$(tree_of "$1")"
}

firmware_entries() { printf '%s/efi-entries' "$scratch"; }

seed_firmware() {
    mkdir -p "$scratch"
    printf 'Boot0001* ubuntu\nBoot0002* heks \\EFI\\heks\\grubx64.efi\n' \
        > "$(firmware_entries)"
}

publish() {
    local dev index
    while read -r dev index; do
        [ -n "$dev" ] || continue
        mkdir -p "$scratch/devs/${dev}${sep:-}${index}"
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
            for word in "$scratch"/devs/"$(name "$dev")"[0-9]*; do
                [ -d "$word" ] && rm -rf "$word"
            done
            : > "$pending" ;;
        mkpart)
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
        status) return 1 ;;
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
        close) printf 'cryptsetup close %s\n' "$*" ;;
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
    mkdir "$(last "$@")"
}

# The identifiers a filesystem would report.  The device names are the answers
# a whole-disk layout makes, and the mode is what says which is which.
blkid() {
    local what=UUID device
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
            "${fake_disk}1") [ "$firmware" = uefi ] && printf 'vfat\n' || printf 'ext4\n' ;;
            "${fake_disk}2") [ "$firmware" = uefi ] && printf 'ext4\n' || printf 'btrfs\n' ;;
            "${fake_disk}3") printf 'btrfs\n' ;;
            *) printf 'btrfs\n' ;;
        esac
        return 0
    fi
    case "$device" in
        /dev/mapper/cryptroot) printf '5555-root\n' ;;
        "${fake_disk}1") [ "$firmware" = uefi ] && printf '2222-esp\n' || printf '1111-boot\n' ;;
        "${fake_disk}2") [ "$firmware" = uefi ] && printf '1111-boot\n' || printf '5555-root\n' ;;
        "${fake_disk}3") printf '5555-root\n' ;;
        *) printf '9999-unknown\n' ;;
    esac
}

chattr() { [ -n "${1:-}" ] && shift; [ -n "${1:-}" ] || return 1; }
fallocate() { local target; target="$(last "$@")"; : > "$target"; }
mkswap() { local target; target="$(last "$@")"; printf 'SWAPSPACE2\n' > "$target"; }
swapon() { :; }

id() {
    case "${1:-}" in
        -un|-nu) printf 'root\n' ;;
        *) printf 'uid=0(root) gid=0(root)\n' ;;
    esac
}

flock() { :; }
sync() { :; }
ping() {
    [ "${FAKE_OFFLINE:-0}" = 1 ] && return 1
    return 0
}
findmnt() { printf '/dev/medium1\n'; }

chown() {
    printf 'chown %s\n' "$*"
}

lsblk() {
    local dev
    case "$*" in
        "-dpno NAME") printf '%s\n' "$fake_disk" ;;
        # The same question about one disk: a machine that has the node says so,
        # and a program that cannot see /dev asks this instead.  A partition of
        # the disk is a block device too.
        *"-dpno NAME"*) dev="$(last "$@")"
                         case "$dev" in
                             "$fake_disk"|"$fake_disk"[0-9]*) printf '%s\n' "$dev" ;;
                         esac ;;
        # The partitions a person made, when the wizard asks which are which.
        *"-rpno NAME,FSTYPE,TYPE"*)
            case "$firmware" in
                uefi) printf '/dev/vda1 vfat part\n/dev/vda2 ext4 part\n/dev/vda3 btrfs part\n' ;;
                *) printf '/dev/vda1 ext4 part\n/dev/vda2 btrfs part\n' ;;
            esac ;;
        *PKNAME*) printf '%s\n' "$(basename "$fake_disk")" ;;
        *SIZE*) printf '%s\n' "$fake_size" ;;
        *MOUNTPOINT*) if [ -n "${FAKE_MOUNTED:-}" ]; then printf '%s\n' "$FAKE_MOUNTED"; fi ;;
        *) : ;;
    esac
}

chroot() {
    local root=$1
    shift
    [ -n "$root" ] || { printf 'fake-disk: chroot: no target\n' >&2; return 1; }
    case "${1:-}" in
        id)
            case "${2:-}" in
                -u) printf '%s\n' "$fake_uid"; return 0 ;;
                -g) printf '%s\n' "$fake_gid"; return 0 ;;
            esac ;;
        chpasswd)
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
                    if [ "${FAKE_NO_WHEEL:-0}" = 1 ]; then
                        return 1
                    fi
                    for group in $(printf '%s' "$groups" | tr ',' ' '); do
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
        xbps-install)
            # A mirror that refuses: the installer is asked to ask again, and
            # `xbps-fail' is how many of the next transactions do not finish.
            local left
            left=$(cat "$scratch/xbps-fail" 2>/dev/null || printf 0)
            if [ "$left" -gt 0 ]; then
                printf '%s\n' "$((left - 1))" > "$scratch/xbps-fail"
                printf 'ERROR: [trans] failed to download a signature\n'
                printf 'chroot %s\n' "$*"
                return 1
            fi
            printf 'chroot %s\n' "$*" ;;
        grub-mkconfig)
            local original="$*" out='' word cmdline kernel
            for word in "$@"; do
                case "$word" in
                    -o) ;;
                    /*) out=$word ;;
                esac
            done
            [ -n "$out" ] || out=/boot/grub/grub.cfg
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
                printf 'GRUB\n' > "$(tree_of "$fake_disk")/boot-sector"
            elif [ "$removable" = 1 ]; then
                mkdir -p "$root${efi_dir:-/boot/efi}/EFI/BOOT"
                : > "$root${efi_dir:-/boot/efi}/EFI/BOOT/BOOTX64.EFI"
            else
                mkdir -p "$root${efi_dir:-/boot/efi}/EFI/$entry_id"
                : > "$root${efi_dir:-/boot/efi}/EFI/$entry_id/grubx64.efi"
            fi
            printf 'chroot %s\n' "$*"
            return 0 ;;
        efibootmgr)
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

medium() {
    local tree
    for tree in boot dev etc/default home proc root run sys usr/local/bin \
                var/log; do
        mkdir -p "$rootfs/$tree"
    done
    printf 'fake kernel\n' > "$rootfs/boot/vmlinuz-6.6.0-heks"
    if [ "${FAKE_NO_KERNEL:-0}" = 1 ]; then
        rm -f "$rootfs/boot/vmlinuz-6.6.0-heks"
    fi
    printf 'fake initramfs\n' > "$rootfs/boot/initramfs-6.6.0-heks.img"
    printf 'root:x:0:0:root:/root:/bin/bash\nheks:x:1000:1000:Heks:/home/heks:/bin/bash\n' \
        > "$rootfs/etc/passwd"
    printf 'root:!:19000::::::\nheks:!:19000::::::\n' > "$rootfs/etc/shadow"
    printf 'root:x:0:\nwheel:x:10:heks\nheks:x:1000:\n' > "$rootfs/etc/group"
    mkdir -p "$rootfs/home/heks"
    printf '%s\n' '# %wheel ALL=(ALL:ALL) ALL' > "$rootfs/etc/sudoers"
    mkdir -p "$rootfs/etc/sudoers.d"
    printf '%s\n' '%wheel ALL=(ALL:ALL) ALL' > "$rootfs/etc/sudoers.d/10-heks-wheel"
    chmod 440 "$rootfs/etc/sudoers.d/10-heks-wheel"
    : > "$rootfs/usr/local/bin/heks-setup"
    mkdir -p "$rootfs/etc/sv/NetworkManager"
    printf '#!/bin/sh\nexec NetworkManager\n' > "$rootfs/etc/sv/NetworkManager/run"
    chmod 755 "$rootfs/etc/sv/NetworkManager/run"
    mkdir -p "$rootfs/boot/grub/themes/heks" "$rootfs/etc/grub.d"
    printf 'desktop-image: "matrix.png"\n' > "$rootfs/boot/grub/themes/heks/theme.txt"
    printf '#!/bin/sh\necho "menuentry 40_custom"\n' > "$rootfs/etc/grub.d/40_custom"
    chmod 600 "$rootfs/etc/grub.d/40_custom"
    install -d -m 755 "$(dirname "$payload")"
    tar -cf "$payload" -C "$rootfs" .
    if [ "${FAKE_PAYLOAD_BROKEN:-0}" = 1 ]; then
        printf 'this is not a tarball\n' > "$payload"
    fi
}
