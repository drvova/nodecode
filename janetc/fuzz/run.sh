#!/usr/bin/env bash
# Differential fuzzing of janetc against a reference Janet 1.43 binary.
# Usage: JANET=/path/to/janet janetc/fuzz/run.sh [FIRST_SEED] [BATCHES] [CASES_PER_BATCH]
# Each batch is one program of CASES_PER_BATCH random cases (fuzz/gen.janet, run through
# janetc), so one janetc build covers many cases. Outputs that differ are kept in
# $FUZZ_OUT (default ./fuzz-out) as seed-S.janet, seed-S.janet.out and seed-S.janetc.out,
# and the differing case numbers are printed. Exit status is 1 when any batch differs.
set -uo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
janet=${JANET:?set JANET to a reference janet binary}
first=${1:-1}; batches=${2:-10}; per=${3:-200}
out=${FUZZ_OUT:-$PWD/fuzz-out}
mkdir -p "$out"
jc() { ${SCHEME:-scheme} --script "$root/janetc.ss" "$@"; }
# Build the generator once.
jc build "$root/fuzz/gen.janet" -o "$out/gen" >/dev/null || exit 2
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
  # Janet compiles (op x k), k a constant integer in [-128, 127], to an immediate instruction
  # whose error names only x's method; janetc reports both operands. Known, masked.
  sed -i -E 's/(could not find method :[^ ]+ for .*) or :r[^ ]+ for (-?[0-9]{1,3})"$/\1"/' "$p.janet.out" "$p.janetc.out"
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
exit $status
