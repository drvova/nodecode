#!/bin/sh
# Install a release of nodecode-odin for this account, or move an install to one.
#
#   sh install.sh --from HOST [--version LABEL] [--channel NAME] [--into DIR]
#
# HOST is where releases lie: https://… or a folder as file:///…, laid out as
# pack.sh does it. An install remembers its host, so --from is for the first.
#
#   DIR/LABEL/                 a release, whole: the program and its compiler
#   DIR/current                a link to the one that runs from now on
#   DIR/host                   where the next one comes from
#   ~/.local/bin/nodecode-odin a link to the program in DIR/current
#
# DIR is ~/.local/share/nodecode-odin. A release that does not run here is never
# made current. The Lisp build's install has other names, and is left alone.
#
# `nodecode-odin update` runs this with --update, which leaves DIR/host and
# ~/.local/bin as they are. Its last line is then the reason it gives.
set -eu

say() { printf 'nodecode-odin: %s\n' "$1"; }
die() { printf 'nodecode-odin: %s\n' "$1" >&2; exit 1; }
usage() { sed -n '2,19s/^# \{0,1\}//p' "$0"; }

host='' label='' channel=stable into="${HOME:?}/.local/share/nodecode-odin" update=''
while [ $# -gt 0 ]; do
  case "$1" in
    --help|-h) usage; exit 0 ;;
    --update) update=1; shift; continue ;;
    --from|--version|--channel|--into) [ $# -ge 2 ] || die "$1 takes a value" ;;
    *) die "$1 is not an option; --help lists them" ;;
  esac
  case "$1" in
    --from) host=$2 ;;
    --version) label=$2 ;;
    --channel) channel=$2 ;;
    --into) into=$2 ;;
  esac
  shift 2
done

# A label becomes a folder that may be replaced whole: never one that is hidden,
# or leads elsewhere. release.odin has the same rule.
is_label() {
  case "$1" in ''|.*|*[!A-Za-z0-9._+-]*) return 1 ;; esac
  [ "${#1}" -le 63 ]
}
[ -z "$label" ] || is_label "$label" || die "$label is not a release's label"
is_label "$channel" || die "$channel is not a channel's name"
case "$into" in /*) ;; *) die "--into takes a whole path, from /" ;; esac

case "$(uname -s) $(uname -m)" in
  'Linux x86_64') platform=x86_64-linux ;;
  'Darwin arm64') platform=arm64-macos ;;
  *) die "there are releases for Linux on x86_64 and Macs with Apple Silicon only, and this is $(uname -s) on $(uname -m)" ;;
esac
# What the two systems do each in their own way: replace a link, lock, and sum.
if [ "$platform" = arm64-macos ]; then
  # Without these a Mac has a clang and a git that only ask to install them.
  xcode-select -p >/dev/null 2>&1 || die "Apple's command line tools are needed first: xcode-select --install"
  tools='tar gzip shasum shlock git clang'
  over() { mv -fh "$1" "$2"; }
  sha256() { shasum -a 256; }
  lock() { shlock -f "$1" -p $$; }
else
  tools='tar gzip sha256sum flock git clang'
  over() { mv -T "$1" "$2"; }
  sha256() { sha256sum; }
  # The system lets go of it with this process.
  lock() { exec 9>"$1"; flock -n 9; }
fi
for tool in $tools; do
  command -v "$tool" >/dev/null 2>&1 || missing="${missing:-} $tool"
done
[ -z "${missing:-}" ] || die "these are needed first:$missing"

[ -n "$host" ] || host=$(cat "$into/host" 2>/dev/null) || die "--from HOST says where releases lie"
host=${host%/}
# Over plain http anyone on the way could hand over a program and the sum that fits it.
case "$host" in https://?*|file:///*) ;; *) die "a release host is https://… or a folder as file:///…, not $host" ;; esac

fetch() { # URL FILE
  case "$1" in
    file://*) cp -- "${1#file://}" "$2" 2>/dev/null ;;
    *) if command -v curl >/dev/null 2>&1; then
         curl -fsSL --proto '=https' --retry 3 --connect-timeout 20 -o "$2" "$1" 2>/dev/null
       elif command -v wget >/dev/null 2>&1; then
         wget -q --https-only --tries=3 --timeout=20 -O "$2" "$1"
       else
         die "curl or wget is needed"
       fi ;;
  esac
}

mkdir -p "$into"
into=$(cd "$into" && pwd -P)
# One install at a time.
if ! lock "$into/.lock"; then
  say "waiting for another install into $into"
  until lock "$into/.lock"; do sleep 1; done
fi
# Whatever is here, its install died.
rm -rf "$into"/.work-*
work="$into/.work-$$"
mkdir "$work"
# A lock of shlock's is its file, which nobody takes away for one that died: the
# next finds that process gone.
trap 'rm -rf "$work"; [ "$platform" != arm64-macos ] || rm -f "$into/.lock"' EXIT
trap 'exit 1' HUP INT TERM

if [ -z "$label" ]; then
  pointer="nodecode-odin-$channel-$platform"
  case "$host" in https://*) asked="$pointer?at=$(date +%s)" ;; *) asked=$pointer ;; esac
  fetch "$host/$asked" "$work/pointer" || die "$host names no release for $channel on $platform"
  read -r label _ < "$work/pointer" || true
  is_label "$label" || die "$host/$pointer names no release"
fi
target="$into/$label"

# Whether a program is LABEL's, and loads on this system.
answers() { [ "$("$1" --version 2>&1)" = "nodecode-odin $label" ]; }

if answers "$target/nodecode-odin" 2>/dev/null; then
  say "$label is here already"
else
  name="nodecode-odin-$label-$platform"
  say "fetching $label from $host"
  fetch "$host/$name.tar.gz.sha256" "$work/sum" || die "$host has no $label for $platform"
  fetch "$host/$name.tar.gz" "$work/$name.tar.gz" || die "$name.tar.gz could not be fetched from $host"
  read -r sum _ < "$work/sum" || true
  [ "$(sha256 < "$work/$name.tar.gz")" = "$sum  -" ] || die "$name.tar.gz is not what its sha256 says, so it was thrown away"
  tar -xzf "$work/$name.tar.gz" --no-same-owner -C "$work" || die "$name.tar.gz cannot be unpacked"
  if ! answers "$work/$name/nodecode-odin"; then
    why=$("$work/$name/nodecode-odin" --version 2>&1 | head -n 1) || true
    die "$label does not run here: ${why:-it said nothing}"
  fi
  rm -rf "$target"
  mv "$work/$name" "$target"
fi

# What it evaluates, it compiles and links here: that needs more than its own files.
mkdir "$work/probe"
cat > "$work/probe/probe.odin" <<'ODIN'
package probe
import "core:fmt"
@(export) probe :: proc() -> int { return len(fmt.tprint("probe")) }
ODIN
if ! "$target/odin/odin" build "$work/probe" -build-mode:shared -out:"$work/probe.so" > "$work/said" 2>&1; then
  cat "$work/said" >&2
  die "$label cannot compile here, so it was not made current. It needs clang and the C library's development files (Debian: clang, libc6-dev; a Mac: xcode-select --install)"
fi

previous=$(readlink "$into/current" 2>/dev/null) || previous=''
ln -s "$label" "$work/current"
over "$work/current" "$into/current"
[ -n "$update" ] || printf '%s\n' "$host" > "$into/host"

# Older ones go, but for the one before, what something runs from, and what was
# laid out within the hour, which may be about to run.
touch "$target"
if [ "$platform" = arm64-macos ]; then
  in_use=$(lsof -Fn -d txt -c nodecode-odin 2>/dev/null) || true
else
  in_use=$(readlink /proc/[0-9]*/exe 2>/dev/null) || true
fi
for folder in "$into"/*/; do
  folder=${folder%/}
  other=${folder##*/}
  [ ! -L "$folder" ] && [ -f "$folder/release" ] || continue
  [ "$other" != "$label" ] && [ "$other" != "$previous" ] || continue
  case "$in_use" in *"$folder/"*) continue ;; esac
  [ -z "$(find "$folder" -maxdepth 0 -mmin -60)" ] || continue
  rm -rf "$folder"
  say "removed $other, which nothing used"
done

if [ -z "$update" ]; then
  bin="$HOME/.local/bin"
  link="$bin/nodecode-odin"
  mkdir -p "$bin"
  leads=$(readlink "$link") || leads=''
  case "$leads" in
    '') [ ! -e "$link" ] && ours=1 || ours='' ;;
    */current/nodecode-odin) ours=1 ;;
    *) ours='' ;;
  esac
  if [ -n "$ours" ]; then
    ln -s "$into/current/nodecode-odin" "$work/link"
    over "$work/link" "$link"
  else
    say "$link is not an install's, and stays; the program is $into/current/nodecode-odin"
  fi
  found=$(command -v nodecode-odin) || found=''
  case "$found" in
    "$link") ;;
    '') say "$bin is not on your PATH. Add it to run nodecode-odin by its name" ;;
    *) say "nodecode-odin on your PATH is another one, $found" ;;
  esac
fi
say "$label is installed at $into"
