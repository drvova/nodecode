#!/usr/bin/env bash
# Checks that programs never link stale or mixed runtime objects: two builds at once into an
# empty cache both work, and a library source edited with an older modification time (as git
# checkout can leave it) gets new objects. Works on a copy of janetc. Usage: janetc/test/cache.sh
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
echo "ok cache"
