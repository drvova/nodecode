#!/bin/sh
# Install a release of nodecode-odin for this account, or move an install to one.
#
#   sh install.sh [--from HOST] [--version LABEL] [--channel NAME] [--into DIR]
#
# HOST is where releases lie: https://… or a folder as file:///…, laid out as
# pack.sh does it. An install remembers its host. Without one it is where the
# project's own releases are.
#
#   DIR/LABEL/                 a release, whole: the program and its compiler
#   DIR/current                a link to the one that runs from now on
#   DIR/host                   where the next one comes from
#   ~/.local/bin/nodecode-odin a link to the program in DIR/current
#
# DIR is ~/.local/share/nodecode-odin. A release that does not run here is never
# made current. The Lisp build's install has other names, and is left alone.
#
# On Windows install.ps1 runs this in the shell of Git for Windows, and DIR is
# %LOCALAPPDATA%\Programs\nodecode-odin. DIR/current is there a file with the
# label, and DIR/bin/nodecode-odin.exe, a copy of the program, starts the one
# that DIR/current names.
#
# `nodecode-odin update` runs this with --update, which leaves DIR/host and
# what starts the program as they are. Its last line is then the reason it gives.

# Read whole before any of it runs: it may come through a pipe that breaks.
{
set -eu

HOST=https://github.com/drvova/nodecode/releases/download/odin

say() { printf 'nodecode-odin: %s\n' "$1"; }
die() { printf 'nodecode-odin: %s\n' "$1" >&2; exit 1; }
usage() { sed -n '2,25s/^# \{0,1\}//p' "$0" 2>/dev/null || die "--help needs the script as a file"; }

windows='' exe='' library=so
case "$(uname -s)" in
  MINGW*|MSYS*) windows=1 exe=.exe library=dll ;;
esac
# A path as the programs of this system read it too: C:/… on Windows.
native() { if [ -n "$windows" ]; then cygpath -am -- "$1"; else printf '%s\n' "$1"; fi; }

host='' label='' channel=stable into='' update=''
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
if [ -z "$into" ]; then
  if [ -n "$windows" ]; then into="${LOCALAPPDATA:?}\\Programs\\nodecode-odin"; else into="${HOME:?}/.local/share/nodecode-odin"; fi
fi
case "$windows$into" in /*|1[A-Za-z]:[/\\]*|1/*) ;; *) die "--into takes a whole path" ;; esac
into=$(native "$into")

case "$(uname -s) $(uname -m)" in
  'Linux x86_64') platform=x86_64-linux tools='flock clang' ;;
  MINGW*' x86_64'|MSYS*' x86_64') platform=x86_64-windows tools=cygpath ;;
  *) die "there are releases for Linux and Windows on x86_64 only, and this is $(uname -s) on $(uname -m)" ;;
esac
for tool in tar gzip sha256sum git $tools; do
  command -v "$tool" >/dev/null 2>&1 || missing="${missing:-} $tool"
done
# What a system has to bring, as its own packages.
packages() {
  if [ -n "$windows" ]; then echo "Git for Windows: https://gitforwindows.org"
  elif command -v apt-get >/dev/null 2>&1; then echo "sudo apt-get install clang libc6-dev git libsqlite3-0"
  elif command -v dnf >/dev/null 2>&1; then echo "sudo dnf install clang glibc-devel git sqlite-libs"
  elif command -v pacman >/dev/null 2>&1; then echo "sudo pacman -S --needed clang git sqlite"
  else echo "clang, the C library's development files, git and SQLite's library"
  fi
}
[ -z "${missing:-}" ] || die "these are needed first:$missing. To install all it needs: $(packages)"

[ -n "$host" ] || host=$(cat "$into/host" 2>/dev/null) || host=$HOST
host=${host%/}
# Over plain http anyone on the way could hand over a program and the sum that fits it.
case "$host" in https://?*|file:///*) ;; *) die "a release host is https://… or a folder as file:///…, not $host" ;; esac

fetch() { # URL FILE
  case "$1" in
    # On Windows file:///C:/…, where the path has no / before the drive.
    file://*) cp -- "${1#"file://${windows:+/}"}" "$2" 2>/dev/null ;;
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
into=$(native "$(cd "$into" && pwd -P)")
# One install at a time.
if [ -z "$windows" ]; then
  # The system lets go of it with this process.
  exec 9>"$into/.lock"
  flock -n 9 || { say "waiting for another install into $into"; flock 9; }
else
  # Git for Windows has no flock. The folder tells its holder, which may have
  # died; whoever renames it away then has the right to remove it.
  waited=''
  until mkdir "$into/.lock" 2>/dev/null; do
    holder=$(cat "$into/.lock/holder" 2>/dev/null) || holder=''
    if [ -n "$holder" ] && ! grep -aq install.sh "/proc/$holder/cmdline" 2>/dev/null; then
      mv -T "$into/.lock" "$into/.work-lock-$$" 2>/dev/null || true
      continue
    fi
    [ -n "$waited" ] || say "waiting for another install into $into"
    waited=1
    sleep 1
  done
  trap 'rm -rf "$into/.lock"' EXIT
  echo $$ > "$into/.lock/holder"
fi
# Whatever is here, its install died.
rm -rf "$into"/.work-*
work="$into/.work-$$"
mkdir "$work"
trap 'rm -rf "$work" ${windows:+"$into/.lock"}' EXIT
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
# move FROM TO: on Windows a virus scanner may hold what was just written.
move() {
  for _ in 1 2 3 4 5 6 7 8 9; do
    mv -T "$1" "$2" 2>/dev/null && return
    [ -n "$windows" ] || break
    sleep 1
  done
  mv -T "$1" "$2"
}

if answers "$target/nodecode-odin$exe" 2>/dev/null; then
  say "$label is here already"
else
  name="nodecode-odin-$label-$platform"
  say "fetching $label from $host"
  fetch "$host/$name.tar.gz.sha256" "$work/sum" || die "$host has no $label for $platform"
  fetch "$host/$name.tar.gz" "$work/$name.tar.gz" || die "$name.tar.gz could not be fetched from $host"
  read -r sum _ < "$work/sum" || true
  got=$(sha256sum < "$work/$name.tar.gz")
  [ "${got%% *}" = "$sum" ] || die "$name.tar.gz is not what its sha256 says, so it was thrown away"
  tar -xz --no-same-owner -C "$work" < "$work/$name.tar.gz" || die "$name.tar.gz cannot be unpacked"
  if ! answers "$work/$name/nodecode-odin$exe"; then
    why=$("$work/$name/nodecode-odin$exe" --version 2>&1 | head -n 1) || true
    case "$why" in *libsqlite3*) why="$why. To install all it needs: $(packages)" ;; esac
    die "$label does not run here: ${why:-it said nothing}"
  fi
  rm -rf "$target"
  move "$work/$name" "$target"
fi

# What it evaluates, it compiles and links here: on Linux that needs more than its own files.
mkdir "$work/probe"
cat > "$work/probe/probe.odin" <<'ODIN'
package probe
import "core:fmt"
@(export) probe :: proc() -> int { return len(fmt.tprint("probe")) }
ODIN
if ! "$target/odin/odin$exe" build "$work/probe" -build-mode:shared -out:"$work/probe.$library" > "$work/said" 2>&1; then
  cat "$work/said" >&2
  die "$label cannot compile here, so it was not made current. To install all it needs: $(packages)"
fi

if [ -n "$windows" ]; then
  # A link would take a right few accounts have, and cannot be replaced in one step.
  previous=$(cat "$into/current" 2>/dev/null) || previous=''
  printf '%s\n' "$label" > "$work/current"
else
  previous=$(readlink "$into/current" 2>/dev/null) || previous=''
  ln -s "$label" "$work/current"
fi
move "$work/current" "$into/current"
[ -n "$update" ] || printf '%s\n' "$host" > "$into/host"

# Older ones go, but for the one before, what something runs from, and what was
# laid out within the hour, which may be about to run.
touch "$target"
# Windows lets nobody write to a program that runs.
runs() {
  if [ -n "$windows" ]; then ! (: >> "$1/nodecode-odin.exe") 2>/dev/null; else
    case "$in_use" in *"$1/"*) ;; *) return 1 ;; esac
  fi
}
in_use=$(readlink /proc/[0-9]*/exe 2>/dev/null) || true
for folder in "$into"/*/; do
  folder=${folder%/}
  other=${folder##*/}
  [ ! -L "$folder" ] && [ -f "$folder/release" ] || continue
  [ "$other" != "$label" ] && [ "$other" != "$previous" ] || continue
  ! runs "$folder" || continue
  [ -z "$(find "$folder" -maxdepth 0 -mmin -60)" ] || continue
  rm -rf "$folder"
  say "removed $other, which nothing used"
done

if [ -z "$update" ] && [ -n "$windows" ]; then
  bin="$into/bin"
  mkdir -p "$bin"
  # One that runs can be renamed, though not replaced; it goes at a later install.
  rm -f "$bin"/.old-* 2>/dev/null || true
  [ ! -e "$bin/nodecode-odin.exe" ] || move "$bin/nodecode-odin.exe" "$bin/.old-$$"
  cp "$target/nodecode-odin.exe" "$bin/nodecode-odin.exe"
  rm -f "$bin"/.old-* 2>/dev/null || true
  case ":$PATH:" in
    *":$(cygpath -u "$bin"):"*) ;;
    *) say "$(cygpath -w "$bin") is not on your PATH. Add it to run nodecode-odin by its name" ;;
  esac
elif [ -z "$update" ]; then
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
    mv -T "$work/link" "$link"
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
[ -n "$update$windows" ] || say 'completions: nodecode-odin completions bash > ~/.local/share/bash-completion/completions/nodecode-odin'
exit
}
