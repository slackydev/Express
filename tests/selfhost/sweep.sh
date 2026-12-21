#!/bin/bash
# Compile Express's own units with Express (the Pascal frontend), one by one.
#   tests/selfhost/sweep.sh <cprobe binary> [unit.pas ...]
# Each unit is used from a small wrapper program (`uses <unit>`), as a
# program would use it. Prints OK/FAIL per unit and the count that compiled.
cd "$(dirname "$0")/../.." || exit 1
PROBE=${1:?usage: sweep.sh <cprobe binary> [unit.pas ...]}; shift
WRAP=$(mktemp -d)
ok=0; n=0
for f in ${@:-$(find compiler -name "*.pas" | sort)}; do
  u=$(grep -m1 -ioE "^unit +[A-Za-z0-9_.]+" "$f" | awk '{print $2}')
  [ -z "$u" ] && continue
  n=$((n+1))
  w=$WRAP/w_$(basename "$f" .pas).pas
  printf 'program w;\n{$zerobasedstrings off}\nuses %s;\nbegin\nend.\n' "$u" > "$w"
  r=$(timeout 120 "$PROBE" "$w" 2>&1 | grep -E "^COMPILE" | head -1)
  case "$r" in
    COMPILE-OK*) ok=$((ok+1)); echo "OK   $f";;
    *) echo "FAIL $f :: ${r#*:: }" | cut -c1-240;;
  esac
done
rm -rf "$WRAP"
echo "compiled: $ok/$n"
