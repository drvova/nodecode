#!/usr/bin/env bash
# Every package's tests, and the built binary end to end.
#   odin/test.sh [packages | e2e]     needs `odin` on PATH, or NODECODE_ODIN
set -euo pipefail
cd "$(dirname "$0")"
what=${1:-all}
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

status=0
declare -A jobs
packages="app commands protobuf wire sys files home programs http web link store git snapshot messages knowledge hub channel release profiles adopt engine organism port history gateway client tui"
# systemd runs the service, so on Windows there is none to test.
[ -n "$suffix" ] || packages="$packages service"
[ "$what" != e2e ] || packages=
# room waits until a core is free. With every package at once the machine is so
# busy that the limits inside the tests are missed.
cores=$(nproc)
room() { while [ "$(jobs -rp | wc -l)" -ge "$cores" ]; do sleep 0.2; done; }
for package in $packages; do
    room
    (
        "$odin" build "src/$package" -build-mode:test -vet -out:"$work/$package$suffix"
        "$work/$package"
    ) >"$work/$package.log" 2>&1 &
    jobs[$package]=$!
done
if [ "$what" != e2e ]; then
    # The cells' own library, which finds nodecode:wire where a cell does.
    mkdir -p "$work/sdk"
    cp -r sdk/nc sdk/cell sdk/chat src/files src/git src/programs src/sys src/wire "$work/sdk/"
    room
    "$odin" test "$work/sdk/nc" -vet -collection:nodecode="$work/sdk" -out:"$work/nc$suffix" >"$work/nc.log" 2>&1 &
    jobs[nc]=$!
    room
    "$odin" test "$work/sdk/cell" -vet -collection:nodecode="$work/sdk" -out:"$work/cell$suffix" >"$work/cell.log" 2>&1 &
    jobs[cell]=$!
fi
if [ "$what" != packages ]; then
    ./build.sh
    python3 -X utf8 test/e2e.py "build/nodecode-odin$suffix" >"$work/e2e.log" 2>&1 || status=1
fi
for package in "${!jobs[@]}"; do
    if wait "${jobs[$package]}"; then
        echo "ok   $package: $(grep '^Finished' "$work/$package.log")"
    else
        status=1
        echo "FAIL $package"
        cat "$work/$package.log"
    fi
done
[ "$what" = packages ] || cat "$work/e2e.log"
exit $status
