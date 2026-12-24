#!/usr/bin/env bash
# Put what pack.sh packed on GitHub, where install.sh and `update` look for it:
#
#   release/publish.sh DIR
#
# All releases are files of one GitHub release, `odin`, so that their address
# stays the same. It keeps the newest of them. Needs gh, signed in.
set -euo pipefail
KEPT=10
from=${1:?the folder that pack.sh packed into}

gh release view odin >/dev/null 2>&1 || gh release create odin --latest=false --title "Nodecode in Odin" --notes "What the installer of the Odin port fetches. How to install it is in [odin/README.md](https://github.com/$(gh repo view --json nameWithOwner --jq .nameWithOwner)/blob/main/odin/README.md)."
shopt -s nullglob
archives=("$from"/*.tar.gz "$from"/*.tar.gz.sha256) pointers=("$from"/nodecode-odin-*-x86_64-linux "$from"/nodecode-odin-*-x86_64-windows)
[ ${#archives[@]} -gt 0 ] && [ ${#pointers[@]} -gt 0 ] || { echo "publish: $from has no release" >&2; exit 1; }
gh release upload odin --clobber "${archives[@]}"
# Last, as they send everybody to the others.
gh release upload odin --clobber "${pointers[@]}"

for platform in x86_64-linux x86_64-windows; do
    gh release view odin --json assets --jq "[.assets[] | select(.name | endswith(\"-$platform.tar.gz\"))] | sort_by(.createdAt) | reverse | .[$KEPT:][].name" | while read -r old; do
        gh release delete-asset odin "$old" --yes
        gh release delete-asset odin "$old.sha256" --yes
    done
done
