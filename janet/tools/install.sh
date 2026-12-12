#!/bin/sh
# install.sh -- install the Janet build of Nodecode on Linux or macOS.
#
#   curl -fsSL https://github.com/drvova/nodecode/releases/latest/download/install.sh | sh
#
# Lays the release out the way the build's own update expects it
# (update.janet): <root>/<label>/nodecode beside a `current' link, the
# host it came from in <root>/base-url, and ~/.local/bin/nodecode linked to
# <root>/current/nodecode. Re-running installs the newer release beside the
# old one and moves `current'; a running organism keeps its own files.
#
#   find    the channel pointer <base>/<channel>-<platform> names a label
#   fetch   nodecode-<label>-<platform>.tar.gz and its .sha256 sidecar; no
#           sidecar or a mismatch, no install
#   lay     unpacked beside the others, probed with --version where it lies
#   link    `current' moves to it, the launcher link is made
#
# Environment:
#   NODECODE_BASE_URL     the release host (https:// or file://); default
#                         GitHub's latest release of NODECODE_REPO
#   NODECODE_REPO         owner/name on GitHub (default drvova/nodecode)
#   NODECODE_CHANNEL      the pointer to read (default stable)
#   NODECODE_VERSION      a label to install instead of the pointer's
#   NODECODE_INSTALL_DIR  where releases lie (default ~/.local/share/nodecode)
#   NODECODE_BIN_DIR      where the launcher link goes (default ~/.local/bin)
#
# SPDX-License-Identifier: MIT
set -eu

repo=${NODECODE_REPO:-drvova/nodecode}
base=${NODECODE_BASE_URL:-https://github.com/$repo/releases/latest/download}
base=${base%/}
channel=${NODECODE_CHANNEL:-stable}
root=${NODECODE_INSTALL_DIR:-$HOME/.local/share/nodecode}
bindir=${NODECODE_BIN_DIR:-$HOME/.local/bin}

say() { printf '%s\n' "nodecode: $*"; }
die() { printf '%s\n' "nodecode: $*" >&2; exit 1; }

# The release host is https:// or a folder (file://), as the build's own
# update check holds it: over plain http anyone on the path could hand over
# another pointer, another archive and the sidecar that matches it.
case $base in
  https://*|file://*) ;;
  *) die "the release host must be https:// or file:// (got $base)" ;;
esac

case $(uname -s) in
  Linux) os=linux ;;
  Darwin) os=darwin ;;
  *) die "this installer is for Linux and macOS; on Windows run install.ps1 in PowerShell" ;;
esac
case $(uname -m) in
  x86_64|amd64) arch=x86_64 ;;
  arm64|aarch64) arch=arm64 ;;
  *) die "no release is built for $(uname -m)" ;;
esac
platform="$arch-$os-janet"

command -v curl >/dev/null 2>&1 || die "curl is needed"
command -v tar >/dev/null 2>&1 || die "tar is needed"
if command -v sha256sum >/dev/null 2>&1; then sha() { sha256sum "$1" | cut -d' ' -f1; }
elif command -v shasum >/dev/null 2>&1; then sha() { shasum -a 256 "$1" | cut -d' ' -f1; }
else die "sha256sum or shasum is needed"; fi

fetch() { curl -fsSL --retry 3 --proto '=https,file' -o "$2" "$1"; }

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT INT TERM

if [ -n "${NODECODE_VERSION:-}" ]; then
  label=$NODECODE_VERSION
else
  fetch "$base/$channel-$platform" "$work/pointer" \
    || die "no $channel release is published for $platform at $base"
  label=$(tr -d ' \r\n' < "$work/pointer")
fi
# A label becomes a folder: 7 to 40 hex digits, as the update's prune reads it.
case $label in
  ''|*[!0-9a-f]*) die "the pointer names no release label: '$label'" ;;
esac
[ ${#label} -ge 7 ] && [ ${#label} -le 40 ] || die "the pointer names no release label: '$label'"

name="nodecode-$label-$platform"
target="$root/$label"
mkdir -p "$root"

if [ -x "$target/nodecode" ] && "$target/nodecode" --version >/dev/null 2>&1; then
  say "$label is already laid out"
else
  say "downloading $name"
  fetch "$base/$name.tar.gz" "$work/release.tar.gz" || die "download failed: $base/$name.tar.gz"
  fetch "$base/$name.tar.gz.sha256" "$work/release.sha256" \
    || die "no sha256 is published for $name.tar.gz: a release nothing vouches for is not installed"
  want=$(cut -d' ' -f1 < "$work/release.sha256" | tr 'A-F' 'a-f')
  got=$(sha "$work/release.tar.gz")
  [ "$want" = "$got" ] || die "sha256 mismatch: expected $want, got $got"
  tar -xzf "$work/release.tar.gz" -C "$work"
  [ -f "$work/$name/nodecode" ] || die "the archive did not carry an executable"
  chmod 755 "$work/$name/nodecode"
  # Beside the old, never over it.
  rm -rf "$target.new"
  mv "$work/$name" "$target.new"
  rm -rf "$target"
  mv "$target.new" "$target"
fi

said=$("$target/nodecode" --version 2>/dev/null) || { rm -rf "$target"; die "the installed executable did not answer"; }
printf '%s\n' "$said" > "$target/version"
printf '%s\n' "$base" > "$root/base-url"

# `current' moves in one rename where mv can replace a link to a folder.
ln -s "$label" "$root/current.new.$$"
if mv -T "$root/current.new.$$" "$root/current" 2>/dev/null; then :
elif mv -h "$root/current.new.$$" "$root/current" 2>/dev/null; then :
else rm -f "$root/current"; mv "$root/current.new.$$" "$root/current"; fi

mkdir -p "$bindir"
ln -sf "$root/current/nodecode" "$bindir/nodecode"

say "installed $said"
case ":$PATH:" in
  *":$bindir:"*) say "run: nodecode" ;;
  *) say "add $bindir to your PATH, e.g.: echo 'export PATH=\"$bindir:\$PATH\"' >> ~/.profile"
     say "then run: nodecode" ;;
esac
