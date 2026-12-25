#!/usr/bin/env bash
# Build odin/build/nodecode-odin, stamped with VERSION: the commit it is built from.
set -euo pipefail
cd "$(dirname "$0")"
mkdir -p build
version=${VERSION:-$(git rev-parse --short HEAD 2>/dev/null || echo unknown)}
suffix=
if [ "${OS:-}" = Windows_NT ]; then suffix=.exe; fi
"${NODECODE_ODIN:-odin}" build src/app -vet -vet-nil-deref -vet-uninitialized -vet-cast -o:speed -out:"build/nodecode-odin$suffix" "-define:VERSION=$version"
