#!/usr/bin/env bash
# Compiles every test/*.janet to a native .so and a standalone executable, and checks
# both against the matching .expected file. Usage: janetc/test/run.sh
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
status=0
export JANETC_TEST_TMP="$work"
limit=${JANETC_TEST_TIMEOUT:-120}
# Runs "$@" with stdout to $work/out, killing it after $limit seconds; returns 124 on expiry.
# Plain background jobs and kill, since GNU timeout is missing on macOS. The watchdog's output
# goes to /dev/null so a leftover sleep cannot hold the CI step's output open.
run_limited() {
  rm -f "$work/expired"
  "$@" >"$work/out" & local pid=$!
  ( sleep "$limit"; if kill -0 "$pid" 2>/dev/null; then : >"$work/expired"; kill -9 "$pid"; fi ) >/dev/null 2>&1 &
  local dog=$!
  wait "$pid" 2>/dev/null || true
  kill "$dog" 2>/dev/null || true
  wait "$dog" 2>/dev/null || true
  if [ -e "$work/expired" ]; then return 124; fi
  return 0
}
for src in "$root"/test/*.janet; do
  name=$(basename "$src" .janet)
  # posix.janet drives a POSIX shell through os/shell and os/execute.
  if [ "$name" = posix ] && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # Janet has no Unix domain sockets on Windows.
  if [ "$name" = netunix ] && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # cliflags.janet uses POSIX paths (JANET_PATH with :, /elsewhere, octal modes) and os/spawn :e.
  if [ "$name" = cliflags ] && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # filewatch.janet expects inotify's flags and event types. filewatch-portable.janet holds
  # across backends, but the kqueue and Windows backends have not yet been run anywhere:
  # enable it there once CI has shown it passing.
  case "$name" in filewatch|filewatch-portable)
    if [ "$(uname -s)" != Linux ]; then echo "skip $name (not Linux)"; continue; fi;; esac
  # spawnwin.janet drives cmd.exe.
  if [ "$name" = spawnwin ] && [ "${OS:-}" != Windows_NT ]; then echo "skip $name (not Windows)"; continue; fi
  ${SCHEME:-scheme} --script "$root/janetc.ss" build "$src" -o "$work/$name" --exe >/dev/null
  # A NAME.expected.darwin holds macOS's output where its libc prints differently (NaN signs).
  exp="$root/test/$name.expected"
  if [ "$(uname -s)" = Darwin ] && [ -f "$exp.darwin" ]; then exp="$exp.darwin"; fi
  for mode in so exe; do
    if [ "$mode" = so ]; then set -- ${SCHEME:-scheme} --program "$work/$name/$name.so"; else set -- "$work/$name/$name"; fi
    if ! run_limited "$@"; then echo "FAIL $name ($mode) timed out"; status=1; continue; fi
    out=$(cat "$work/out")
    if diff <(printf '%s\n' "$out") "$exp" >/dev/null; then
      echo "ok   $name ($mode)"
    else
      echo "FAIL $name ($mode)"; diff <(printf '%s\n' "$out") "$exp" || true; status=1
    fi
  done
done
# A task left waiting on a channel keeps the program running, as in ev.c.
printf '(ev/spawn (ev/take (ev/chan)))\n(print "waiting")\n' >"$work/keepalive.janet"
${SCHEME:-scheme} --script "$root/janetc.ss" build "$work/keepalive.janet" -o "$work/keepalive" --exe >/dev/null
"$work/keepalive/keepalive" >"$work/keepalive.out" & pid=$!
sleep 1
if kill -0 "$pid" 2>/dev/null; then
  echo "ok   keepalive"; kill "$pid"; wait "$pid" 2>/dev/null || true
else
  echo "FAIL keepalive (program exited)"; status=1
fi
# Closures marshalled as Janet bytecode by one program load and run in another, separately
# built program (test/xproc: writer.janet makes the image, reader.janet calls its closures).
for p in writer reader; do
  ${SCHEME:-scheme} --script "$root/janetc.ss" build "$root/test/xproc/$p.janet" -o "$work/xproc-$p" --exe >/dev/null
done
if "$work/xproc-writer/writer" >/dev/null && "$work/xproc-reader/reader" >"$work/xproc.out" \
   && diff "$work/xproc.out" "$root/test/xproc/reader.expected" >/dev/null; then
  echo "ok   marshal-xproc"
else
  echo "FAIL marshal-xproc"; diff "$work/xproc.out" "$root/test/xproc/reader.expected" || true; status=1
fi
if ${SCHEME:-scheme} --script "$root/test/address-check.ss" >"$work/addr.out"; then
  echo "ok   addresses ($(head -1 "$work/addr.out"))"
else
  echo "FAIL addresses"; cat "$work/addr.out"; status=1
fi
exit $status
