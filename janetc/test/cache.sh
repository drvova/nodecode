#!/usr/bin/env bash
# Checks that programs never link stale or mixed runtime objects: two builds at once into an
# empty cache both work, and a library source edited with an older modification time (as git
# checkout can leave it) gets new objects, installing a set removes only stale janetc directories,
# the CLI and petite.boot variants follow content, and an unwritable cache still builds. Works on a copy of janetc. Usage: janetc/test/cache.sh
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/j"
cp -R "$root/janetc.ss" "$root/lib" "$root/cli" "$work/j/"
export JANETC_CACHE="$work/cache"
printf '(print "hello")\n' > "$work/hello.janet"
# Object sets later builds use: directories named by a bare 20-digit fingerprint.
nsets() { find "$JANETC_CACHE" -mindepth 2 -maxdepth 2 -type d -regextype posix-extended -regex '.*/[0-9A-F]{20}' | wc -l; }
fail() { echo "FAIL cache: $*"; exit 1; }
build() { scheme --script "$work/j/janetc.ss" build "$work/hello.janet" -o "$work/$1" --exe >/dev/null; }
# Two builds at once into an empty cache: one set of objects wins and both programs run.
build a & pa=$!
build b & pb=$!
wait "$pa" || fail "concurrent build a"
wait "$pb" || fail "concurrent build b"
for d in a b; do [ "$("$work/$d/hello")" = hello ] || fail "program from concurrent build $d"; done
sets=$(nsets)
[ "$sets" -eq 1 ] || fail "expected one object set, found $sets"
ls -d "$JANETC_CACHE"/*/tmp-* >/dev/null 2>&1 && fail "temporary directory left behind"
# Edit the runtime but give it an old modification time: the next build must not reuse the set.
printf '\n;; edited\n' >> "$work/j/lib/janet/runtime.sls"
touch -d '2001-01-01' "$work/j/lib/janet/runtime.sls"
build c
[ "$("$work/c/hello")" = hello ] || fail "program after edit"
sets=$(nsets)
[ "$sets" -eq 2 ] || fail "edited source with old mtime reused the cached objects"
# An unchanged rebuild reuses the set.
build d
[ "$(nsets)" -eq 2 ] || fail "unchanged rebuild made a new set"
# Garbage collection. Stale janetc directories, all an hour old or more: four sets, a set kept by a
# lost rename race and a tmp directory; plus a fresh tmp directory, a set-named symbolic link to a
# directory outside the cache, and a directory janetc did not name. A new set removes the old
# janetc-named directories beyond the two most recently used sets (here the two real earlier
# ones), and nothing else.
base=$(dirname "$(find "$JANETC_CACHE" -mindepth 2 -maxdepth 2 -type d -name '[0-9A-F]*' | head -1)")
[ -n "$base" ] && [ -d "$base" ] || fail "no cache base"
mkdir "$work/outside"; : > "$work/outside/keep"
for i in 1 2 3 4; do mkdir "$base/0000000000000000000$i"; : > "$base/0000000000000000000$i/x"; touch -d "200$i-01-01" "$base/0000000000000000000$i"; done
mkdir "$base/00000000000000000001-5-6" "$base/tmp-1-2" "$base/tmp-$(date +%s)-1" "$base/notjanetc"
touch -d 2001-01-01 "$base/00000000000000000001-5-6" "$base/tmp-1-2" "$base/notjanetc"
ln -s "$work/outside" "$base/0000000000000000000F"
printf '\n;; edited again\n' >> "$work/j/lib/janet/runtime.sls"
build e
[ "$("$work/e/hello")" = hello ] || fail "program after gc"
for g in 00000000000000000001 00000000000000000002 00000000000000000003 00000000000000000004 00000000000000000001-5-6 tmp-1-2; do
  [ -e "$base/$g" ] && fail "stale $g kept"; done
for k in "tmp-$(date +%s | cut -c1-6)"* notjanetc 0000000000000000000F; do
  ls -d "$base"/$k >/dev/null 2>&1 || fail "gc removed $k"; done
[ -L "$base/0000000000000000000F" ] && [ -e "$work/outside/keep" ] || fail "gc followed a symbolic link"
[ "$(nsets)" -eq 3 ] || fail "expected the current set and two earlier ones after gc, found $(nsets)"
# The CLI and stripped petite.boot are keyed by content: an edit with an old modification time
# rebuilds them, and an unchanged build does not.
cli="$base/cli/janet"
[ -x "$cli" ] || fail "no CLI"
fp1=$(cat "$cli.fp")
printf '\n# edited\n' >> "$work/j/cli/janet.janet"; touch -d 2001-01-01 "$work/j/cli/janet.janet"
build f
[ "$(cat "$cli.fp")" != "$fp1" ] || fail "CLI not rebuilt after an edit with an old mtime"
fp2=$(cat "$cli.fp"); build g; [ "$(cat "$cli.fp")" = "$fp2" ] || fail "CLI rebuilt without a change"
# Chez 9.5 strips petite.boot beside the sets; Chez 10's base boot holds libraries, so it is in their set.
[ -e "$base/petite-stripped.boot.fp" ] || ls "$base"/*/vfasl*.boot.fp >/dev/null 2>&1 || fail "no petite.boot variant stamp"
# An unwritable cache (its root is a regular file): the build compiles the libraries under its obj
# directory, the compiler loads those same objects, and programs (eval included) run.
: > "$work/notadir"
printf '(print (eval-string "(string \\"ev\\" \\"al\\")"))\n' > "$work/ev.janet"
JANETC_CACHE="$work/notadir/cache" scheme --script "$work/j/janetc.ss" build "$work/ev.janet" -o "$work/nc" --exe >/dev/null \
  || fail "build with an unwritable cache"
[ "$("$work/nc/ev")" = eval ] || fail "program built without a cache"
ls -d "$work"/nc/obj/libs/[0-9A-F]*/janetc/lower.so >/dev/null 2>&1 || fail "no fallback objects"
echo "ok cache"
