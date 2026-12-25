#!/bin/sh
# ./log K KIND TEXT... adds a line to LOG, or to DISCONFIRMED for a failure and to
# ADOPTED for an adoption, in one write under a lock, so that no two lines mix.
cd "$(dirname "$0")" || exit 2
[ $# -ge 3 ] && [ -n "$1" ] || { echo 'usage: ./log K KIND TEXT...' >&2; exit 2; }
k=$1; kind=$2; shift 2
case "$kind" in
  fail|failed|failure|disconfirmed) file=DISCONFIRMED ;;
  adopt|adopted|adoption) file=ADOPTED ;;
  *) file=LOG ;;
esac
line="[node $k $(date -u +%Y-%m-%dT%H:%M:%SZ)] $kind: $(printf '%s' "$*" | tr '\n' ' ')"
( flock 9; printf '%s\n' "$line" >&9 ) 9>>"$file"
printf '%s\n' "$line"
