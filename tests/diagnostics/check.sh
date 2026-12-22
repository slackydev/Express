#!/bin/bash
# Compiler diagnostics regression: every case.xpr is compiled and run by a host
# (tests/pascal/probe.lpr works), and its output, stderr included, must match
# case.txt: the program's output (errors come as "EXC: ..."), then the hints
# and warnings, which go to stderr. The two are kept apart so the order in
# which a terminal would interleave them does not matter.
#
# usage: tests/diagnostics/check.sh <host-binary> [--update]
HOST=$(realpath "$1")
DIR=$(cd "$(dirname "$0")" && pwd)
ROOT=$(cd "$DIR/../.." && pwd)
fail=0; n=0
for f in "$DIR"/*.xpr; do
  b=${f%.xpr}; n=$((n+1))
  # run from the folder so positions read tests/diagnostics/... on any machine
  err=$(mktemp)
  out=$(cd "$ROOT" && timeout 10 "$HOST" "tests/diagnostics/$(basename "$f")" 2>"$err")
  got="$out"$'\n''--- stderr'$'\n'"$(cat "$err")"; rm -f "$err"
  # a runtime error: bytecode positions change with every change to the
  # system units, and so does the state of the VM after it
  got=$(echo "$got" | sed -e 's/ \[pc=[0-9]*\]$//' -e '/^=== Stacktrace/,/^$/d')
  got=$(echo "$got")  # no trailing newlines, as $(cat case.txt) has none
  if [ "$2" = "--update" ]; then echo "$got" > "$b.txt"; continue; fi
  if [ "$got" != "$(cat "$b.txt")" ]; then
    echo "FAIL $(basename "$b")"; diff <(echo "$got") "$b.txt" | head -20; fail=$((fail+1))
  fi
done
echo "diagnostics: $((n-fail))/$n pass"
[ $fail = 0 ]
