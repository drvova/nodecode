#!/usr/bin/env bash
# Every package's tests, then the built binary end to end.
#   odin/test.sh            needs `odin` on PATH, or NODECODE_ODIN
set -euo pipefail
cd "$(dirname "$0")"
odin="${NODECODE_ODIN:-odin}"
work=$(mktemp -d)
suffix=
if [ "${OS:-}" = Windows_NT ]; then
    # Programs that are none of the shell's own take a path only so.
    work=$(cygpath -m "$work")
    HOME=$(cygpath -m "$HOME")
    suffix=.exe
fi
trap 'rm -rf "$work"' EXIT
export XDG_CACHE_HOME="$work/cache"

./build.sh
status=0
declare -A jobs
packages="wire home proc_run http web link store snapshot knowledge hub channel release profiles adopt engine organism port history client tui"
# systemd runs the service, so on Windows there is none to test.
[ -n "$suffix" ] || packages="$packages service"
for package in $packages; do
    (
        "$odin" build "src/$package" -build-mode:test -vet -out:"$work/$package$suffix"
        "$work/$package"
    ) >"$work/$package.log" 2>&1 &
    jobs[$package]=$!
done
# The cells' own library, which finds nodecode:wire where a cell does.
mkdir -p "$work/sdk"
cp -r sdk/nc src/wire "$work/sdk/"
"$odin" test "$work/sdk/nc" -vet -collection:nodecode="$work/sdk" -out:"$work/nc$suffix" >"$work/nc.log" 2>&1 &
jobs[nc]=$!
if [ -z "$suffix" ]; then
    python3 test/e2e.py build/nodecode-odin >"$work/e2e.log" 2>&1 &
else
    # It drives the program by Unix sockets and a pseudo-terminal, which Python has not there.
    echo "e2e: not run on Windows" >"$work/e2e.log" &
fi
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
