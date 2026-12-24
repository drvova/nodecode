#!/usr/bin/env bash
# Every package's tests, then the built binary end to end.
#   odin/test.sh            needs `odin` on PATH, or NODECODE_ODIN
set -euo pipefail
cd "$(dirname "$0")"
odin="${NODECODE_ODIN:-odin}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
export XDG_CACHE_HOME="$work/cache"

./build.sh
status=0
declare -A jobs
for package in wire home proc_run http web link store snapshot knowledge hub release profiles service adopt engine organism port history client tui; do
    (
        "$odin" build "src/$package" -build-mode:test -vet -out:"$work/$package"
        "$work/$package"
    ) >"$work/$package.log" 2>&1 &
    jobs[$package]=$!
done
python3 test/e2e.py build/nodecode-odin >"$work/e2e.log" 2>&1 &
e2e=$!
for package in "${!jobs[@]}"; do
    if wait "${jobs[$package]}"; then
        echo "ok   $package: $(grep '^Finished' "$work/$package.log")"
    else
        status=1
        echo "FAIL $package"
        cat "$work/$package.log"
    fi
done
wait "$e2e" || status=1
cat "$work/e2e.log"
exit $status
