#!/usr/bin/env bash
# Opt-in benchmark regression check; not part of test/run.sh or CI, since CPU times on shared
# runners vary too much. Builds each bench/*.janet as a standalone executable, takes the best of
# N runs of user+sys CPU time, and compares it with bench/baseline.txt.
# Usage: bench/check.sh [--update] [N]   (N defaults to 5)
# A benchmark fails when it is more than $BENCH_TOLERANCE (default 0.30) slower than its
# baseline AND more than $BENCH_FLOOR seconds (default 0.02) slower, so 50 ms programs do not flake.
# --update rewrites baseline.txt from this run. Baselines are machine-specific: update them on
# the machine you compare on, and commit the file only with numbers from the reference machine
# (Chez 9.5). Other Chez versions differ (10.3 is ~2x slower on collections): point
# $BENCH_BASELINE at a separate file for them.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
baseline=${BENCH_BASELINE:-$root/bench/baseline.txt}
update=0
if [ "${1:-}" = --update ]; then update=1; shift; fi
n=${1:-5}
tol=${BENCH_TOLERANCE:-0.30}
floor=${BENCH_FLOOR:-0.02}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
TIMEFORMAT='%3U %3S'
status=0
out=""
for src in "$root"/bench/*.janet; do
  name=$(basename "$src" .janet)
  (cd "$root/bench" && ${SCHEME:-scheme} --script "$root/janetc.ss" build "$name.janet" -o "$work/$name" --exe >/dev/null)
  best=""
  for _ in $(seq "$n"); do
    t=$( { time "$work/$name/$name" >/dev/null; } 2>&1 | tail -n 1 | awk '{printf "%.3f", $1 + $2}')
    best=$(awk -v a="$t" -v b="$best" 'BEGIN { print (b == "" || a < b) ? a : b }')
  done
  out+="$name $best"$'\n'
  if [ "$update" = 1 ]; then echo "$name $best"; continue; fi
  base=$(awk -v k="$name" '$1 == k { print $2 }' "$baseline" 2>/dev/null || true)
  if [ -z "$base" ]; then echo "new  $name ${best}s (no baseline)"; continue; fi
  if awk -v t="$best" -v b="$base" -v tol="$tol" -v f="$floor" 'BEGIN { exit !(t > b * (1 + tol) && t - b > f) }'; then
    echo "SLOW $name ${best}s, baseline ${base}s"; status=1
  else
    echo "ok   $name ${best}s, baseline ${base}s"
  fi
done
if [ "$update" = 1 ]; then printf '%s' "$out" >"$baseline"; echo "wrote $baseline"; fi
exit $status
