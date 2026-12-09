#!/bin/sh
# heks-linux
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>
#
# The build dependencies the collection's Debian packaging names, one per line.
#
# This is the shell of the question `debian-build-dependencies' asks in Guile, and
# it exists because a Debian container has no Guile libraries to ask it with: the
# module needs scriba and guile-json, which trixie does not carry, so a CI job
# that wants to know "does trixie carry every name the control files ask for"
# would have to install the whole toolchain to find out.
#
# Two readers of one question is a drift waiting to happen, so the tree keeps them
# honest: `test/veritas/unit/packages-spec.scm' runs this script and compares its
# answer with the module's, and a control file that is read one way and not the
# other fails the suite rather than the pipeline.
#
# The reading: every `Build-Depends' field (they wrap over several lines), the
# first alternative of each entry, the version constraint and the architecture
# restriction dropped, and the packages this tree builds itself left out - the
# batch answers those, not a mirror.
set -eu

root=$(dirname "$0")/..

own=$(ls "$root/packaging/debian")

awk '
  /^[A-Za-z][A-Za-z0-9-]*:/ { in_build_depends = ($1 == "Build-Depends:") }
  in_build_depends { print }
' "$root"/packaging/debian/*/debian/control \
  | sed 's/^Build-Depends://' \
  | tr ',' '\n' \
  | sed 's/|.*//; s/([^)]*)//g; s/\[[^]]*\]//g; s/[[:space:]]//g' \
  | grep -v '^$' \
  | sort -u \
  | while read -r name; do
      printf '%s\n' "$own" | grep -qx -- "$name" || printf '%s\n' "$name"
    done
