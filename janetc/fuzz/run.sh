#!/usr/bin/env bash
# Differential fuzzing of janetc against a reference Janet 1.43 binary.
# Usage: JANET=/path/to/janet janetc/fuzz/run.sh [FIRST_SEED] [BATCHES] [CASES_PER_BATCH]
# Each batch is one program of CASES_PER_BATCH random cases (fuzz/gen.janet, run through
# janetc), so one janetc build covers many cases. Outputs that differ are kept in
# $FUZZ_OUT (default ./fuzz-out) as seed-S.janet, seed-S.janet.out and seed-S.janetc.out,
# and the differing case numbers are printed.
# Then $FUZZ_TRACES (default 100, 0 for none) small programs that end in an uncaught error
# (fuzz/gen-trace.janet, seeded with FIRST_SEED) are compared by stdout, exit status and stack
# trace. Those that differ are kept as t-S-I.janet with t-S-I.janet.out and t-S-I.janetc.out.
# Exit status is 1 when anything differs.
set -uo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
janet=${JANET:?set JANET to a reference janet binary}
first=${1:-1}; batches=${2:-10}; per=${3:-200}
out=${FUZZ_OUT:-$PWD/fuzz-out}
mkdir -p "$out"
jc() { ${SCHEME:-scheme} --script "$root/janetc.ss" "$@"; }
# Build the generator once.
jc build "$root/fuzz/gen.janet" -o "$out/gen" >/dev/null 2>"$out/gen.err" || { cat "$out/gen.err"; exit 2; }
# janetc warns about a missing requirement on every build, which would make each trace differ.
if [ -s "$out/gen.err" ]; then cat "$out/gen.err"; echo "janetc is not fully installed (see README.md)"; exit 2; fi
rm -f "$out/gen.err"
gen() { ${SCHEME:-scheme} --program "$out/gen/gen.so" "$@"; }
status=0; total=0
for ((s = first; s < first + batches; s++)); do
  p="$out/seed-$s.janet"
  gen "$s" "$per" "${GEN_SET:-1}" >"$p" || { echo "generator failed for seed $s"; exit 2; }
  "$janet" "$p" >"$p.janet.out" 2>"$p.janet.err"
  (cd "$out" && jc run "$p") >"$p.janetc.out" 2>"$p.janetc.err"
  total=$((total + per))
  # Addresses (<tuple 0x...>) differ between any two runs, so they are masked.
  sed -i -E 's/0x[0-9A-Fa-f]{6,16}/0xADDR/g' "$p.janet.out" "$p.janetc.out"
  if cmp -s "$p.janet.out" "$p.janetc.out"; then
    rm -rf "$p" "$p".* "${p%.janet}.build"
  else
    status=1
    # Case headers ("## i") preceding a differing line name the cases to look at.
    cases=$(diff <(awk '/^## /{c=$2} {print c": "$0}' "$p.janet.out") \
                 <(awk '/^## /{c=$2} {print c": "$0}' "$p.janetc.out") |
            sed -n 's/^[<>] \([0-9]*\):.*/\1/p' | sort -un | tr '\n' ' ')
    echo "seed $s: differs in cases: $cases"
  fi
done
echo "ran $total cases in $batches programs"
traces=${FUZZ_TRACES:-100}
if [ "$traces" -gt 0 ]; then
  jc build "$root/fuzz/gen-trace.janet" -o "$out/gen-trace" >/dev/null || exit 2
  ${SCHEME:-scheme} --program "$out/gen-trace/gen-trace.so" "$first" "$traces" "$out" || { echo "trace generator failed"; exit 2; }
  limit=""; if command -v timeout >/dev/null 2>&1; then limit="timeout 60"; fi
  # Frames of boot.janet and of C functions are Janet's only (see test/run.sh).
  finish() {
    echo "exit status $1" >>"$2"
    sed -E -e '/^  in .* \[(boot\.janet|src\/core\/[a-z0-9_]+\.[ch])\]( |$)/d' "$3" >>"$2"
    sed -i -E -e 's/0x[0-9A-Fa-f]+/0xADDR/g' "$2"
    rm -f "$3"
  }
  bad=0
  for ((i = 0; i < traces; i++)); do
    t="t-$first-$i"
    (cd "$out" && $limit "$janet" "$t.janet") >"$out/$t.janet.out" 2>"$out/$t.err"
    finish $? "$out/$t.janet.out" "$out/$t.err"
    (cd "$out" && $limit ${SCHEME:-scheme} --script "$root/janetc.ss" run "$t.janet") >"$out/$t.janetc.out" 2>"$out/$t.err"
    finish $? "$out/$t.janetc.out" "$out/$t.err"
    # Evaluated code runs on Chez's compiler there, and on its interpreter in an executable.
    if grep -q -e eval -e compile -e dofile -e require "$out/$t.janet" && [ "$(tail -n +2 "$out/$t.janetc.out" | grep -c 'compile error')" = 0 ]; then
      (cd "$out" && jc build "$t.janet" -o "$t.build" --exe >/dev/null && $limit "./$t.build/$t") >"$out/$t.exe.out" 2>"$out/$t.err"
      finish $? "$out/$t.exe.out" "$out/$t.err"
      cmp -s "$out/$t.janet.out" "$out/$t.exe.out" || cp "$out/$t.exe.out" "$out/$t.janetc.out"
      rm -f "$out/$t.exe.out"
    fi
    rm -rf "$out/$t.build"
    if cmp -s "$out/$t.janet.out" "$out/$t.janetc.out"; then
      rm -f "$out/$t.janet" "$out/$t.janet.out" "$out/$t.janetc.out" "$out/m-$first-$i.janet" "$out/n-$first-$i.janet"
    else
      status=1; bad=$((bad + 1)); echo "trace $t: differs"
    fi
  done
  echo "ran $traces stack trace programs, $bad differ"
fi
exit $status
