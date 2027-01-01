#!/bin/bash
# heks-linux
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>

# ====== a disk that does not exist ======
#
# heks-install is a Scheme program that turns six answers into a disk, and the
# failures it has had were all ordering: a filesystem made before the partition
# it lives on existed, a mountpoint made before its parent was mounted, an ESP
# mounted before the boot partition it sits inside.  Each of those only happens
# on a real disk, and "a machine with a spare disk" is not something a test can
# ask for.  So the tools are shell functions behind a dispatcher, the devices are
# directories, and the machine is this one.
#
#   fake-disk.sh DRIVER MODE SCRATCH
#
# DRIVER is a Scheme file the spec wrote: it imports (heks-linux installer),
# hands the program the dispatcher as its command runner, sets the answers, and
# calls `installer-work'.  MODE is the firmware the answers name, and SCRATCH is
# where the fake devices and the record of what was done live.
#
# This file does the one-time setup and runs the driver.  Every command the
# program calls goes through $SCRATCH/bin/heks-fake, which sources lib.sh and
# calls the modelled command - one process per call, so the model is the files
# on disk and not a shell's variables.

set -euo pipefail

driver=$1
mode=$2
scratch=$3
answers=${4:-}

mkdir -p "$scratch/devs" "$scratch/stash" "$scratch/bin" "$scratch/rootfs"
mkdir -p "$scratch/payload" "$scratch/nm-etc" "$scratch/nm-run"

export HEKS_SCRATCH=$scratch
export FAKE_MODE=$mode
export FAKE_DISK=${FAKE_DISK:-/dev/vda}
export FAKE_SIZE=${FAKE_SIZE:-34359738368}
export FAKE_OFFLINE=${FAKE_OFFLINE:-0}
export FAKE_MOUNTED=${FAKE_MOUNTED:-}
export FAKE_XBPS_FAIL=${FAKE_XBPS_FAIL:-0}
export FAKE_NO_KERNEL=${FAKE_NO_KERNEL:-0}
export FAKE_NO_PASSWORD=${FAKE_NO_PASSWORD:-0}
export FAKE_NO_WHEEL=${FAKE_NO_WHEEL:-0}
export FAKE_PAYLOAD_BROKEN=${FAKE_PAYLOAD_BROKEN:-0}
export HEKS_PAYLOAD=$scratch/payload/heks-linux-test-rootfs.x86_64.tar.xz
export HEKS_ROOT=$scratch/rootfs
export HEKS_TARGET=$scratch/target
export HEKS_KEYFILE=$scratch/key
export HEKS_LOG=$scratch/heks-install.log
export HEKS_NM_ETC=$scratch/nm-etc
export HEKS_NM_RUN=$scratch/nm-run
export HEKS_DISPATCH=$scratch/bin/heks-fake

# The lib is sourced by the dispatcher on every call, so it reads its state from
# the environment above.
cat "$(dirname "$0")/fake-disk-lib.sh" > "$scratch/lib.sh"

# guile is found before the PATH becomes the model's: the program has to start,
# and it must not find a real curl or nmcli that would answer the network
# question for it.
guile_bin=$(command -v guile) \
    || { printf 'fake-disk: guile is not on PATH\n' >&2; exit 1; }

# A PATH of our own: the tools the dispatcher and its model need, and nothing
# else.  `dialog', `curl' and `nmcli' are deliberately not among them, so the
# wizard takes the plain path and the network question is the model's - unless a
# case put a mock `dialog' here, which `env' reaches with the palette in its
# environment.
for tool in awk basename cat chmod cp dirname env grep head install ln ls mkdir \
            mktemp mv rm sed sh stat sync tar tee touch tr wc; do
    found=$(command -v "$tool") \
        || { printf 'fake-disk: %s is not on PATH\n' "$tool" >&2; exit 1; }
    ln -sf "$found" "$scratch/bin/$tool"
done

# Every modelled command the program calls is routed through this one program.
cat > "$scratch/bin/heks-fake" <<DISPATCH
#!$BASH
set -uo pipefail
. "\$HEKS_SCRATCH/lib.sh"
"\$@"
DISPATCH
chmod +x "$scratch/bin/heks-fake"

# `command-on-path?' asks whether ping is there; the answer is the model's.
cat > "$scratch/bin/ping" <<PING
#!$BASH
exec "\$HEKS_SCRATCH/bin/heks-fake" ping "\$@"
PING
chmod +x "$scratch/bin/ping"
PATH=$scratch/bin
export PATH

. "$scratch/lib.sh"

seed_firmware
mkdir -p "$(tree_of "$fake_disk")"
: > "$pending"
printf '%s\n' "$FAKE_XBPS_FAIL" > "$scratch/xbps-fail"

# The connections the medium saved: one it was told to keep, one it invented for
# a device - and that second one has a space in its file name, which is why the
# installer copies it as one argument.
printf '[connection]\nid=heks-test\npsk=secret\n' \
       > "$scratch/nm-etc/heks-test.nmconnection"
printf '[connection]\nid=Wired connection 1\n' \
       > "$scratch/nm-run/Wired connection 1.nmconnection"

medium

# /mnt exists on the medium; the program only makes its own target after the
# first mount, because that mount is what proves the container opened.
mkdir -p "$HEKS_TARGET"
: > "$HEKS_KEYFILE"

# The existing-partitions layout is handed devices instead of making them: the
# person partitioned the disk before this wizard started, so the nodes are here
# already and nothing probes a table.
if [ "${FAKE_LAYOUT:-luks-btrfs}" = existing ]; then
    for device in "${FAKE_ROOT:-/dev/vda3}" "${FAKE_BOOT:-/dev/vda2}" "${FAKE_ESP:-/dev/vda1}"; do
        [ -n "$device" ] || continue
        mkdir -p "$(tree_of "$device")"
    done
fi

if [ -n "$answers" ]; then
    exec "$guile_bin" -L "${HEKS_SRC:-./src}" "$driver" < "$answers"
fi
"$guile_bin" -L "${HEKS_SRC:-./src}" "$driver"
