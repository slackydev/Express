#!/bin/bash
# Compile Express's own units with Express (the Pascal frontend), each by itself.
#   tests/selfhost/sweep.sh <xprc> [unit.pas ...]
# Each unit is used from a small wrapper program (`uses <unit>`), as a
# program would use it. Prints OK/FAIL per unit and the count that compiled.
cd "$(dirname "$0")/../.." || exit 1
export XPRC=$(realpath "${1:?usage: sweep.sh <xprc> [unit.pas ...]}"); shift
export WRAP=$(mktemp -d)

one() {
  u=$(grep -m1 -ioE "^unit +[A-Za-z0-9_.]+" "$1" | awk '{print $2}')
  [ -z "$u" ] && exit
  w=$WRAP/w_$(basename "$1" .pas)
  printf 'program w;\n{$zerobasedstrings off}\nuses %s;\nbegin\nend.\n' "$u" > "$w.pas"
  if r=$(timeout 300 "$XPRC" emit -u "compiler;compiler/imports;compiler/extra;tests/selfhost/rtl" \
         "$w.pas" -o "$w.ll" 2>/dev/null); then echo "OK   $1"
  else echo "FAIL $1 :: $(echo "$r" | head -1 | cut -c1-240)"; fi
}
export -f one

# (xpr.lape is for hosts that FPC compiles)
for f in ${@:-$(find compiler -name "*.pas" ! -name xpr.lape.pas | sort)}; do echo "$f"; done |
  xargs -P 8 -I{} bash -c 'one {}' | sort -k2 | tee "$WRAP/log"
echo "compiled: $(grep -c '^OK' "$WRAP/log")/$(grep -c . "$WRAP/log")"
rm -rf "$WRAP"
