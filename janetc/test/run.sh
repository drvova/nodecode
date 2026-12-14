#!/usr/bin/env bash
# Compiles every test/*.janet to a native .so and a standalone executable, and checks
# both against the matching .expected file. Usage: janetc/test/run.sh
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
status=0
export JANETC_TEST_TMP="$work"
for src in "$root"/test/*.janet; do
  name=$(basename "$src" .janet)
  # posix.janet drives a POSIX shell through os/shell and os/execute.
  if [ "$name" = posix ] && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # spawnwin.janet drives cmd.exe.
  if [ "$name" = spawnwin ] && [ "${OS:-}" != Windows_NT ]; then echo "skip $name (not Windows)"; continue; fi
  ${SCHEME:-scheme} --script "$root/janetc.ss" build "$src" -o "$work/$name" --exe >/dev/null
  for mode in so exe; do
    if [ "$mode" = so ]; then out=$(${SCHEME:-scheme} --program "$work/$name/$name.so"); else out=$("$work/$name/$name"); fi
    if diff <(printf '%s\n' "$out") "$root/test/$name.expected" >/dev/null; then
      echo "ok   $name ($mode)"
    else
      echo "FAIL $name ($mode)"; diff <(printf '%s\n' "$out") "$root/test/$name.expected" || true; status=1
    fi
  done
done
if ${SCHEME:-scheme} --script "$root/test/address-check.ss" >"$work/addr.out"; then
  echo "ok   addresses ($(head -1 "$work/addr.out"))"
else
  echo "FAIL addresses"; cat "$work/addr.out"; status=1
fi
exit $status
