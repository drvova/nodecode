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
# native_exp FILE prints the expected-output file to compare with. The files name native modules
# as .so; Windows, in Janet too, looks for .dll.
native_exp() {
  if [ "${OS:-}" = Windows_NT ] && grep -q '\.so' "$1"; then
    sed 's/\.so/.dll/g' "$1" >"$work/native.exp"; echo "$work/native.exp"
  else
    echo "$1"
  fi
}
for src in "$root"/test/*.janet; do
  name=$(basename "$src" .janet)
  # posix.janet drives a POSIX shell through os/shell and os/execute.
  if [ "$name" = posix ] && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # Janet has no Unix domain sockets on Windows.
  if [ "$name" = netunix ] && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # Janet's os/symlink and os/sigaction are not supported on Windows.
  if { [ "$name" = links ] || [ "$name" = posixonly ] || [ "$name" = sigaction ]; } && [ "${OS:-}" = Windows_NT ]; then echo "skip $name (Windows)"; continue; fi
  # filewatch.janet expects inotify's flags and event types. filewatch-portable.janet holds
  # across backends, but the kqueue and Windows backends have not yet been run anywhere:
  # enable it there once CI has shown it passing.
  case "$name" in filewatch|filewatch-portable)
    if [ "$(uname -s)" != Linux ]; then echo "skip $name (not Linux)"; continue; fi;; esac
  # spawnwin.janet drives cmd.exe.
  if [ "$name" = spawnwin ] && [ "${OS:-}" != Windows_NT ]; then echo "skip $name (not Windows)"; continue; fi
  # Built from test/ with the path as given, as `janet NAME.janet` there would record it.
  (cd "$root/test" && ${SCHEME:-scheme} --script "$root/janetc.ss" build "$name.janet" -o "$work/$name" --exe >/dev/null)
  # A NAME.expected.darwin holds macOS's output where its libc prints differently (NaN signs).
  exp="$root/test/$name.expected"
  if [ "$(uname -s)" = Darwin ] && [ -f "$exp.darwin" ]; then exp="$exp.darwin"; fi
  exp=$(native_exp "$exp")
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
# Interpreted fibers (test/ifiber): writer.janet, under :janetc-interpret-fibers, suspends a
# fiber sharing a var with native closures and marshals it; reader.janet resumes it.
for p in writer reader; do
  ${SCHEME:-scheme} --script "$root/janetc.ss" build "$root/test/ifiber/$p.janet" -o "$work/ifiber-$p" --exe >/dev/null
done
if "$work/ifiber-writer/writer" >"$work/ifiber-w.out" && "$work/ifiber-reader/reader" >"$work/ifiber-r.out" \
   && diff "$work/ifiber-w.out" "$root/test/ifiber/writer.expected" >/dev/null \
   && diff "$work/ifiber-r.out" "$root/test/ifiber/reader.expected" >/dev/null; then
  echo "ok   interpreted-fibers"
else
  echo "FAIL interpreted-fibers"; status=1
fi
# A native C module (test/cmod/mymod.c, built against lib/cmod/janet.h) imported by
# test/cmod/main.janet; needs a C compiler for the module and janetc's C shim.
cc_cmd=${CC:-cc}
if [ "${OS:-}" = Windows_NT ] || ! command -v "$cc_cmd" >/dev/null 2>&1; then
  echo "skip cmod (no C compiler, or Windows)"
else
  mkdir -p "$work/cmod"
  cp "$root/test/cmod/main.janet" "$work/cmod/"
  extra=""; [ "$(uname -s)" = Darwin ] && extra="-undefined dynamic_lookup"
  "$cc_cmd" -shared -fPIC $extra -I"$root/lib/cmod" -o "$work/cmod/mymod.so" "$root/test/cmod/mymod.c"
  ${SCHEME:-scheme} --script "$root/janetc.ss" build "$work/cmod/main.janet" -o "$work/cmod/out" --exe >/dev/null
  for mode in so exe; do
    if [ "$mode" = so ]; then set -- ${SCHEME:-scheme} --program "$work/cmod/out/main.so"; else set -- "$work/cmod/out/main"; fi
    if ! run_limited "$@"; then echo "FAIL cmod ($mode) timed out"; status=1; continue; fi
    if diff "$work/out" "$root/test/cmod/main.expected" >/dev/null; then
      echo "ok   cmod ($mode)"
    else
      echo "FAIL cmod ($mode)"; diff "$work/out" "$root/test/cmod/main.expected" || true; status=1
    fi
  done
fi
# Uncaught errors (test/stacktrace): stderr holds Janet's stack trace. Each NAME.expected is
# real Janet's stderr with its boot.janet frame lines removed, since janetc cannot match those.
for src in "$root"/test/stacktrace/*.janet; do
  name=$(basename "$src" .janet)
  (cd "$root/test/stacktrace" && ${SCHEME:-scheme} --script "$root/janetc.ss" build "$name.janet" -o "$work/st-$name" --exe >/dev/null)
  if "$work/st-$name/$name" >/dev/null 2>"$work/st.err"; then
    echo "FAIL stacktrace $name (exited 0)"; status=1
  elif diff "$work/st.err" "$root/test/stacktrace/$name.expected" >/dev/null; then
    echo "ok   stacktrace $name"
  else
    echo "FAIL stacktrace $name"; diff "$work/st.err" "$root/test/stacktrace/$name.expected" || true; status=1
  fi
  # Frames must really appear (a silent fallback to the bare message must fail here).
  if ! grep -q '^  in ' "$work/st.err"; then echo "FAIL stacktrace $name (no frame lines)"; status=1; fi
  # Fallback: when rebuilding frames fails, the message prints alone, exit status unchanged.
  if JANETC_TRACE_FORCE_FAIL=1 "$work/st-$name/$name" >/dev/null 2>"$work/st.err"; then
    echo "FAIL stacktrace $name fallback (exited 0)"; status=1
  elif diff "$work/st.err" <(grep -v '^  in ' "$root/test/stacktrace/$name.expected") >/dev/null; then
    echo "ok   stacktrace $name fallback"
  else
    echo "FAIL stacktrace $name fallback"; diff "$work/st.err" <(grep -v '^  in ' "$root/test/stacktrace/$name.expected") || true; status=1
  fi
  if JANETC_TRACE_FORCE_FAIL=1 JANETC_TRACE_DEBUG=1 "$work/st-$name/$name" >/dev/null 2>"$work/st.err" ||
     ! grep -q '^janetc: stack trace unavailable: .*JANETC_TRACE_FORCE_FAIL' "$work/st.err"; then
    echo "FAIL stacktrace $name fallback diagnostic"; cat "$work/st.err"; status=1
  fi
done
# Programs with errors or warnings (test/progerr), run with arguments: NAME.expected is real
# Janet's stdout, its stderr without boot.janet's frames, and its exit status. A build of a
# program that does not compile reports the same error and exits with status 1.
for src in "$root"/test/progerr/*.janet; do
  name=$(basename "$src" .janet)
  rc=0
  (cd "$root/test/progerr" && ${SCHEME:-scheme} --script "$root/janetc.ss" run -o "$work/pe-$name" "$name.janet" a b >"$work/pe.out" 2>"$work/pe.err") || rc=$?
  { cat "$work/pe.out" "$work/pe.err"; echo "exit $rc"; } >"$work/pe.all"
  exp=$(native_exp "$root/test/progerr/$name.expected")
  if diff "$work/pe.all" "$exp" >/dev/null; then
    echo "ok   progerr $name"
  else
    echo "FAIL progerr $name"; diff "$work/pe.all" "$exp" || true; status=1
  fi
  case "$name" in impnever|evalcall|evalmacro) late=1;; *) late=0;; esac
  if [ "$late" = 1 ]; then
    # Whether its last form compiles depends on what ran before it: the program reports it.
    rc=0
    (cd "$root/test/progerr" && ${SCHEME:-scheme} --script "$root/janetc.ss" build "$name.janet" -o "$work/pb-$name" --exe >/dev/null && "$work/pb-$name/$name" a b >"$work/pe.out" 2>"$work/pe.err") || rc=$?
    { cat "$work/pe.out" "$work/pe.err"; echo "exit $rc"; } >"$work/pe.all"
    if ! diff "$work/pe.all" "$exp"; then echo "FAIL progerr $name (build)"; status=1; fi
  elif grep -q '^[^ ]*: \(compile\|parse\) error: ' "$exp"; then
    # Its reports: the errors and warnings, with the frames of a macro that failed.
    awk '/^  in / { if (on) print; next } { on = /^[^ ]*: (compile|parse) (error|warning)/ } on' "$exp" >"$work/pe.exp"
    rc=0
    (cd "$root/test/progerr" && ${SCHEME:-scheme} --script "$root/janetc.ss" build "$name.janet" -o "$work/pb-$name" >/dev/null 2>"$work/pe.err") || rc=$?
    if [ "$rc" != 1 ] || ! diff "$work/pe.err" "$work/pe.exp" >/dev/null; then
      echo "FAIL progerr $name (build)"; cat "$work/pe.err"; status=1
    fi
  fi
done
# Only a program that may evaluate code is linked with the compiler and the prelude's text, and
# one that can start the debugger does not hold its commands.
printf '%s\n' "(pp (some odd? [1 2]))" "(pp (peg/match '(some 1) \"ab\"))" >"$work/plain.janet"
printf '%s\n' '(pp (require (string "./no" "ne")))' >"$work/loads.janet"
for name in plain loads; do ${SCHEME:-scheme} --script "$root/janetc.ss" build "$work/$name.janet" -o "$work/l-$name" >/dev/null; done
if grep -q 'janetc lower' "$work/l-plain/plain.ss" || ! grep -q 'janetc lower' "$work/l-loads/loads.ss" ||
   grep -q '\[\$:core.x20;debugger-env' "$work/l-loads/loads.ss"; then
  echo "FAIL linked parts"; status=1
else
  echo "ok   linked parts"
fi
if ${SCHEME:-scheme} --script "$root/test/address-check.ss" >"$work/addr.out"; then
  echo "ok   addresses ($(head -1 "$work/addr.out"))"
else
  echo "FAIL addresses"; cat "$work/addr.out"; status=1
fi
exit $status
