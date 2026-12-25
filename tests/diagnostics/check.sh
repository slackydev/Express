#!/bin/bash
# Compiler diagnostics regression: every case.xpr is compiled and run by xprc,
# and its output, stderr included, must match case.txt: the program's output or
# the error, then the hints and warnings, which go to stderr. The two are kept
# apart so the order in which a terminal would interleave them does not matter.
#
# usage: tests/diagnostics/check.sh <xprc> [--update]
export HOST=$(realpath "$1") UPDATE=${2:-}
DIR=$(cd "$(dirname "$0")" && pwd)
cd "$DIR/../.." || exit 1

one() {
  b=tests/diagnostics/$1; err=$(mktemp)
  # from here, so positions read tests/diagnostics/... on any machine
  out=$(timeout 20 "$HOST" "$b.xpr" 2>"$err")
  got=$(printf '%s\n--- stderr\n%s\n' "$out" "$(cat "$err")" | tr -d '\r' | sed '/^[^ ]*:[0-9]*:[0-9]*: /s#\\#/#g'); rm -f "$err"
  if [ "$UPDATE" = "--update" ]; then printf '%s\n' "$got" > "$b.txt"; echo "ok $1"; return; fi
  if [ "$got" = "$(tr -d '\r' < "$b.txt")" ]; then echo "ok $1"
  else echo "FAIL $1"; diff <(echo "$got") <(tr -d '\r' < "$b.txt") | head -20 | sed 's/^/  /'; fi
}
export -f one

log=$(mktemp)
for f in "$DIR"/*.xpr; do basename "$f" .xpr; done | xargs -P 8 -I{} bash -c 'one {}' > "$log"
grep -v '^ok ' "$log"
pass=$(grep -c '^ok ' "$log"); fail=$(grep -c '^FAIL ' "$log"); rm -f "$log"
echo "diagnostics: $pass/$((pass+fail)) pass"
[ "$fail" = 0 ]
