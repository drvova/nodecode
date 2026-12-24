#!/usr/bin/env bash
# Pack a commit as a release, into a folder that install.sh can install from:
#
#   release/pack.sh [--channel NAME] [--into DIR] [COMMIT]
#
#   DIR/nodecode-odin-LABEL-PLATFORM.tar.gz         the program, its compiler, install.sh
#   DIR/nodecode-odin-LABEL-PLATFORM.tar.gz.sha256
#   DIR/nodecode-odin-CHANNEL-PLATFORM              which one is the channel's: LABEL and
#                                                   when its commit was made
#
# To publish, copy them to a web server, the last one last. DIR is
# odin/build/releases, CHANNEL is stable and COMMIT is HEAD.
#
# Odin is not in most systems' packages and still changes, so a release brings
# the compiler it was built with. That has to be one of Odin's own downloads,
# which is a single file that runs anywhere: NODECODE_ODIN, or odin on PATH.
set -euo pipefail

die() { echo "pack: $*" >&2; exit 1; }
here=$(cd "$(dirname "$0")/.." && pwd)
channel=stable into="$here/build/releases" commit=HEAD
while [ $# -gt 0 ]; do
    case "$1" in
        --channel) channel=${2:?} ; shift 2 ;;
        --into) into=${2:?} ; shift 2 ;;
        -*) sed -n '2,17s/^# \{0,1\}//p' "$0"; exit 2 ;;
        *) commit=$1; shift ;;
    esac
done
case "$(uname -sm)" in
    "Linux x86_64") platform=x86_64-linux ;;
    "Darwin arm64") platform=arm64-macos ;;
    *) die "a release is packed on Linux on x86_64 or on a Mac with Apple Silicon, for the same" ;;
esac
# The oldest system a release is to run on: Debian 12 and Ubuntu 22.04 have this
# C library.
glibc=2.34
sha256() { if command -v sha256sum >/dev/null; then sha256sum "$@"; else shasum -a 256 "$@"; fi; }

commit=$(git -C "$here" rev-parse --verify "$commit^{commit}")
label=$(git -C "$here" rev-parse --short=9 "$commit")
made=$(git -C "$here" show -s --format=%ct "$commit")
name=nodecode-odin-$label-$platform

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
git -C "$(git -C "$here" rev-parse --show-toplevel)" archive "$commit" | tar -x -C "$work"

tree="$work/$name"
compiler=$("${NODECODE_ODIN:-odin}" root)
mkdir -p "$tree/odin"
cp -r "$compiler"/{odin,base,core,LICENSE} "$tree/odin/"
own=1
if [ "$platform" = arm64-macos ]; then
    # Its libraries lie beside it. The system's own are the only others it may need.
    [ ! -d "$compiler/libs" ] || cp -r "$compiler/libs" "$tree/odin/"
    if otool -L "$tree/odin/odin" "$tree/odin/libs/"*.dylib | grep '^[[:space:]]' | grep -qvE '^[[:space:]]+(/usr/lib/|/System/|@)'; then own=''; fi
elif readelf -l "$tree/odin/odin" | grep -q INTERP; then
    own=''
fi
if [ -z "$own" ]; then
    die "$compiler/odin needs libraries of this system. Pack with one of Odin's own downloads (https://odin-lang.org/docs/install/)"
fi

# Built where nobody's folders are in the paths that the program keeps.
NODECODE_ODIN="$tree/odin/odin" VERSION=$label "$work/odin/build.sh"
cp "$work/odin/build/nodecode-odin" "$work/odin/release/install.sh" "$work/LICENSE" "$tree/"
printf '%s %s\n' "$label" "$made" > "$tree/release"

if [ "$platform" = x86_64-linux ]; then
    newest=$(objdump -T "$tree/nodecode-odin" | grep -o 'GLIBC_[0-9.]*' | sort -Vu | tail -n 1)
    [ "$(printf '%s\n' "GLIBC_$glibc" "$newest" | sort -V | tail -n 1)" = "GLIBC_$glibc" ] || die "the program needs $newest, and a release may need GLIBC_$glibc at most"
elif otool -L "$tree/nodecode-odin" | grep '^[[:space:]]' | grep -qvE '^[[:space:]]+(/usr/lib/|/System/)'; then
    die "the program needs a library that a Mac does not come with"
fi
if grep -rqF "$HOME/" "$tree"; then
    die "the release has a path under $HOME in it"
fi

mkdir -p "$into"
if [ "$platform" = x86_64-linux ]; then
    tar --sort=name --owner=0 --group=0 --numeric-owner --mtime="@$made" -C "$work" -c "$name"
else
    # A Mac's tar sorts nothing and dates nothing, so both are done before it.
    find "$work/$name" -exec touch -h -t "$(date -r "$made" +%Y%m%d%H%M.%S)" {} +
    (cd "$work" && find "$name" ! -type d | LC_ALL=C sort | COPYFILE_DISABLE=1 tar --uid 0 --gid 0 --numeric-owner --no-xattrs -c -T -)
fi | gzip -9n > "$work/$name.tar.gz"
(cd "$work" && sha256 "$name.tar.gz" > "$name.tar.gz.sha256")
mv "$work/$name.tar.gz" "$work/$name.tar.gz.sha256" "$into/"
cp "$tree/release" "$into/.pointer"
mv "$into/.pointer" "$into/nodecode-odin-$channel-$platform"
echo "$into/$name.tar.gz"
