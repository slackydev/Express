#!/bin/bash
# tests/runtests/all.sh <runtests>: its parts side by side. What fails is shown whole
EXE=$(realpath "${1:?usage: all.sh <runtests binary>}")
cd "$(dirname "$0")" || exit 1
log=$(mktemp -d); fail=0
parts="scripts host ffi lape self unit cache"
for p in $parts; do ( "$EXE" $p > "$log/$p" 2>&1; echo $? > "$log/$p.code" ) & done; wait
for p in $parts; do
  if [ "$(cat "$log/$p.code")" = 0 ]; then echo "ok   $p"
  else echo "FAIL $p"; grep -v -i "^pass" "$log/$p" | tail -40; fail=1; fi
done
rm -rf "$log" unit-cache
exit $fail
