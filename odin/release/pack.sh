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
# publish.sh puts them on GitHub. Any web server will do, the last one last. DIR is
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
# A release is packed on the system it is for: on Windows in Git Bash.
exe= platform=x86_64-linux
case "$(uname -sm)" in
    "Linux x86_64") ;;
    MINGW*x86_64|MSYS*x86_64) exe=.exe platform=x86_64-windows ;;
    *) die "only Linux and Windows on x86_64 can be packed" ;;
esac
# The oldest C library a release is to run on: Debian 12, Ubuntu 22.04.
glibc=2.34

commit=$(git -C "$here" rev-parse --verify "$commit^{commit}")
label=$(git -C "$here" rev-parse --short=9 "$commit")
made=$(git -C "$here" show -s --format=%ct "$commit")
name=nodecode-odin-$label-$platform

# The program keeps the paths it was built from. The temporary folder of Windows
# is under the person's own, whose name is nobody's to know.
[ -z "$exe" ] || export TMPDIR="$(cygpath -F 35)"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
git -C "$(git -C "$here" rev-parse --show-toplevel)" archive "$commit" | tar -x -C "$work"

tree="$work/$name"
compiler=$("${NODECODE_ODIN:-odin}" root)
mkdir -p "$tree/odin"
cp -r "$compiler"/{odin$exe,base,core,LICENSE} "$tree/odin/"
if [ -n "$exe" ]; then
    cp "$compiler"/*.dll "$tree/odin/"
    # The one of its linkers that it uses unasked, and its assembler.
    mkdir "$tree/odin/bin"
    cp -r "$compiler"/bin/{radlink.exe,RAD-LICENSE,nasm} "$tree/odin/bin/"
    # What it links with, so that nobody needs the build tools of Visual Studio.
    sdk=$(printf '%s\n' "$(cygpath -F 42)/Windows Kits/10/Lib"/*/um/x64/kernel32.lib | sort -V | tail -n 1)
    [ -f "$sdk" ] || die "a release for Windows is packed with a Windows SDK"
    mkdir "$tree/odin/lib"
    "$compiler/odin.exe" run "$work/odin/release/windows" -out:"$work/libraries.exe" -- "${sdk%/um/x64/kernel32.lib}" "$compiler" "$tree/odin/lib"
elif readelf -l "$tree/odin/odin" | grep -q INTERP; then
    die "$compiler/odin needs libraries of this system. Pack with one of Odin's own downloads (https://odin-lang.org/docs/install/)"
fi

# Built where nobody's folders are in the paths that the program keeps.
NODECODE_ODIN="$tree/odin/odin$exe" VERSION=$label "$work/odin/build.sh"
cp "$work/odin/build/nodecode-odin$exe" "$work/odin/release/install.sh" "$work/LICENSE" "$tree/"
printf '%s %s\n' "$label" "$made" > "$tree/release"

if [ -z "$exe" ]; then
    newest=$(objdump -T "$tree/nodecode-odin" | grep -o 'GLIBC_[0-9.]*' | sort -Vu | tail -n 1)
    [ "$(printf '%s\n' "GLIBC_$glibc" "$newest" | sort -V | tail -n 1)" = "GLIBC_$glibc" ] || die "the program needs $newest, and a release may need GLIBC_$glibc at most"
fi
folders=("$HOME/")
[ -z "$exe" ] || folders=("$(cygpath -m "$HOME")/" "$(cygpath -w "$HOME")\\")
if found=$(printf '%s\n' "${folders[@]}" | grep -rilF -f - "$tree"); then
    die "the release has a path under $HOME in it, in ${found//$work\//}"
fi

mkdir -p "$into"
tar --sort=name --owner=0 --group=0 --numeric-owner --mtime="@$made" -C "$work" -c "$name" | gzip -9n > "$work/$name.tar.gz"
(cd "$work" && sha256sum --text "$name.tar.gz" > "$name.tar.gz.sha256")
mv "$work/$name.tar.gz" "$work/$name.tar.gz.sha256" "$into/"
cp "$tree/release" "$into/.pointer"
mv "$into/.pointer" "$into/nodecode-odin-$channel-$platform"
echo "$into/$name.tar.gz"
