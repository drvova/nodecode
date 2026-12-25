#!/bin/sh
# ./verify K CANDIDATE scores CANDIDATE with ./score and notes it in SCORES, which
# nothing else writes. It exits with 0 only when ./score says that the task is met.
cd "$(dirname "$0")" || exit 2
[ $# -eq 2 ] || { echo 'usage: ./verify K CANDIDATE' >&2; exit 2; }
out=$(./score "$2"); met=$?
n=$(printf '%s\n' "$out" | tail -n 1)
case "$n" in
  ''|*[!0-9.-]*) echo "./score did not print a number: $n" >&2; exit 2 ;;
esac
[ "$met" -eq 0 ] && m=1 || m=0
( flock 9; printf '[slot %s %s] score=%s met=%s ref=%s\n' "$1" "$(date -u +%H:%M:%SZ)" "$n" "$m" "$2" >&9 ) 9>>SCORES
echo "score=$n met=$m"
[ "$m" -eq 1 ]
