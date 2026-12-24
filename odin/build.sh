#!/usr/bin/env bash
# Build odin/build/nodecode-odin, stamped with VERSION: the commit it is built from.
set -euo pipefail
cd "$(dirname "$0")"
mkdir -p build
version=${VERSION:-$(git rev-parse --short HEAD 2>/dev/null || echo unknown)}
"${NODECODE_ODIN:-odin}" build src/app -vet -o:speed -out:build/nodecode-odin "-define:VERSION=$version"
