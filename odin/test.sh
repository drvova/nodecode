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
# NAME:PID each. A Mac's own bash has no associative arrays.
jobs=()
for package in wire home proc_run http web link store snapshot knowledge hub channel release profiles service adopt engine organism port history client tui; do
    (
        "$odin" build "src/$package" -build-mode:test -vet -out:"$work/$package"
        "$work/$package"
    ) >"$work/$package.log" 2>&1 &
    jobs+=("$package:$!")
done
# The cells' own library, which finds nodecode:wire where a cell does.
mkdir -p "$work/sdk"
cp -r sdk/nc src/wire "$work/sdk/"
"$odin" test "$work/sdk/nc" -vet -collection:nodecode="$work/sdk" -out:"$work/nc" >"$work/nc.log" 2>&1 &
jobs+=("nc:$!")
python3 test/e2e.py build/nodecode-odin >"$work/e2e.log" 2>&1 &
e2e=$!
for job in "${jobs[@]}"; do
    package=${job%%:*}
    if wait "${job##*:}"; then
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
