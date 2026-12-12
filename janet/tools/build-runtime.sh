#!/bin/sh
# build-runtime.sh -- build and install the Janet runtime this port embeds:
# a pinned commit with the patches in ../patches applied.
#
#   tools/build-runtime.sh [PREFIX]      (default /usr/local)
#
# Environment: JANET_REPO (default https://github.com/janet-lang/janet.git),
# JANET_COMMIT (default below), WORK (a scratch directory), MAKE.
# Afterwards build the port with that prefix's jpm: `jpm build`.
#
# SPDX-License-Identifier: MIT
set -eu
here=$(cd "$(dirname "$0")/.." && pwd)
prefix=${1:-/usr/local}
repo=${JANET_REPO:-https://github.com/janet-lang/janet.git}
commit=${JANET_COMMIT:-a2c176ef875f9b6cc405ac357b5a3c88b645c3ae}   # 1.43.1, 2026-12-08
work=${WORK:-$(mktemp -d)}
make=${MAKE:-make}

if [ ! -d "$work/janet/.git" ]; then
  git init -q "$work/janet"
  git -C "$work/janet" remote add origin "$repo"
fi
git -C "$work/janet" fetch -q --depth 1 origin "$commit"
git -C "$work/janet" checkout -q --force FETCH_HEAD
for p in "$here"/patches/janet-*.patch; do
  git -C "$work/janet" apply --check "$p" 2>/dev/null && git -C "$work/janet" apply "$p" \
    || git -C "$work/janet" apply --reverse --check "$p"   # already applied
done
"$make" -C "$work/janet" -j"$(getconf _NPROCESSORS_ONLN 2>/dev/null || echo 2)" PREFIX="$prefix"
"$make" -C "$work/janet" install PREFIX="$prefix"
"$prefix/bin/janet" -e '(print "janet " janet/version "-" janet/build " installed")'
