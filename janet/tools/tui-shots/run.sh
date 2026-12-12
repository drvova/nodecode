#!/bin/sh
# run.sh [STEPS] [COLS] [ROWS] -- screenshot the real TUI.
#
# SPDX-License-Identifier: MIT
#
# Starts the scripted mock provider (test/mock.janet) on script.jdn, a fresh
# NODECODE_HOME and a small demo project, then drives build/nodecode through
# STEPS (steps.json): keys typed, waits, and a PNG per "shot" in $SHOTS_OUT
# (default tools/tui-shots/out).  Needs node, npm, and Playwright's Chromium.
# steps-dialogs.json drives /tree and the /board answer dialog: run it with
# SHOTS_SETUP='$BIN add nc://board' ./run.sh steps-dialogs.json
set -e
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
steps=${1:-$here/steps.json}
tmp=$(mktemp -d)
home=$tmp/home; proj=$tmp/proj
mkdir -p "$home" "$proj/src"
[ -d "$here/node_modules" ] || (cd "$here" && npm install --no-audit --no-fund >/dev/null)
(cd "$proj" && printf '# demo\n' > README.md && printf '(defn main [&] (print "hi"))\n' > src/main.janet \
  && git init -q && git add . && git -c user.email=demo@example.invalid -c user.name=demo -c commit.gpgsign=false commit -qm init)
(cd "$root" && exec janet -e "(import /test/mock) (mock/serve-forever \"$here/script.jdn\" \"$tmp/port\")") >"$tmp/mock.log" 2>&1 &
mock=$!
trap 'kill $mock 2>/dev/null; rm -rf "$tmp"' EXIT
while [ ! -s "$tmp/port" ]; do sleep 0.2; done
cat > "$home/config.jsonc" <<C
{"general":{"default_model":{"provider":"mock","model":"m1","effort":"off"}},
 "providers":{"mock":{"sdk":"anthropic","base_url":"http://127.0.0.1:$(cat "$tmp/port")","api_key":"k"}},
 "update":{"mode":"off"},"cache_warming":{"mode":"off"}}
C
# SHOTS_SETUP runs first with NODECODE_HOME set, e.g. "$BIN add nc://board".
[ -n "$SHOTS_SETUP" ] && (cd "$proj" && NODECODE_HOME=$home NODECODE_UPDATE=off BIN="$root/build/nodecode" sh -c "$SHOTS_SETUP")
mkdir -p "${SHOTS_OUT:=$here/out}"; export SHOTS_OUT
WORKDIR=$proj node "$here/drive.js" "$root/build/nodecode" "$home" "$steps" "${2:-132}" "${3:-40}"
