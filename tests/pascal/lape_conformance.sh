#!/bin/bash
# Lape conformance run for the Express Pascal frontend.
#
# Runs Lape's own test suite (https://github.com/nielsAD/lape, MPL-2.0, fetched
# at a pinned commit, not vendored) through an Express host and sorts every
# test into PASS / WRONGOUT / EXC / RUNERR / CRASH / TIMEOUT / SKIP.
#
# usage: tests/pascal/lape_conformance.sh <xprc> [outdir]
#   Run from anywhere; xprc is started in the repository root.
#
# Tests in tests/pascal/regress/ run too, named X_<file>.
# Tests listed in tests/pascal/lape_scope.txt are SKIP (out of scope by design).
set -u
HOST=$(realpath "$1")
OUT=${2:-/tmp/lape-conformance}
LAPE_COMMIT=afe03ad2c67fee8841577c5cbfd6125f4b3e0084
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
SCOPE="$ROOT/tests/pascal/lape_scope.txt"

mkdir -p "$OUT"
if [ ! -d "$OUT/lape/.git" ]; then
  git clone -q https://github.com/nielsAD/lape.git "$OUT/lape"
fi
git -C "$OUT/lape" checkout -q "$LAPE_COMMIT"

CORPUS="$OUT/corpus"; rm -rf "$CORPUS"; mkdir -p "$CORPUS"
cd "$OUT/lape/tests"
for f in *.lap Bugs/*.lap Algorithms/*.lap; do
  n=$(echo "${f%.lap}" | tr / _)
  cp "$f" "$CORPUS/$n.pas"
  [ -f "${f%.lap}.txt" ] && cp "${f%.lap}.txt" "$CORPUS/$n.txt"
done
cp *.inc "$CORPUS/"
# Lape's own output conventions that Express does not copy, rewritten in the
# expectations (see lape_rewrite.py)
$(command -v python3 || command -v python) "$ROOT/tests/pascal/lape_rewrite.py" "$CORPUS"/*.txt "$CORPUS"/*.pas
# Our own Pascal regression tests run alongside, prefixed with X_; the units
# they use (regress/units/) sit next to them under their own names
cp "$ROOT"/tests/pascal/regress/units/* "$CORPUS/"
for f in "$ROOT"/tests/pascal/regress/*.pas; do
  b=$(basename "$f" .pas)
  cp "$f" "$CORPUS/X_$b.pas"
  [ -f "${f%.pas}.txt" ] && cp "${f%.pas}.txt" "$CORPUS/X_$b.txt"
done

RESULTS="$OUT/results.txt"
export HOST CORPUS SCOPE
cd "$ROOT"

one() {
  b=$(basename "$1" .pas)
  if [ -f "$SCOPE" ] && grep -qx "$b" <(grep -v '^#' "$SCOPE" | tr -d '\r' | awk '{print $1}'); then
    echo "SKIP $b"; return
  fi
  out=$(timeout 20 "$HOST" "$1" 2>/dev/null | tr -d '\r'; exit ${PIPESTATUS[0]}); rc=$?
  echo "$out" > "$CORPUS/$b.out"
  if   [ $rc = 124 ]; then s=TIMEOUT
  elif echo "$out" | grep -q "^Access violation\|^Runtime error\|^Stack overflow"; then s=CRASH
  elif echo "$out" | grep -q "^=== Fatal RuntimeError"; then s=RUNERR
  elif echo "$out" | grep -qE ":[0-9]+:[0-9]+: error: "; then s=EXC
  elif [ $rc != 0 ]; then s=RC$rc
  elif [ -f "$CORPUS/$b.txt" ]; then
    # compare ignoring trailing whitespace, as Lape's own runner (Trim) does
    exp=$(tr -d '\r' < "$CORPUS/$b.txt"); got=$out
    exp=${exp%"${exp##*[![:space:]]}"}; got=${got%"${got##*[![:space:]]}"}
    if [ "$exp" = "$got" ]
    then s=PASS; else s=WRONGOUT; fi
  else s=PASS; fi
  echo "$s $b $(echo "$out" | grep -m1 -A1 ': error: \|^=== Fatal RuntimeError' | tr '\n' ' ' | cut -c1-160)"
}
export -f one
printf '%s\0' "$CORPUS"/*.pas | xargs -0 -P 8 -I{} bash -c 'one "{}"' | sort -k2 > "$RESULTS"

echo "Lape conformance ($(grep -c . "$RESULTS") tests):"
cut -d' ' -f1 "$RESULTS" | sort | uniq -c | sort -rn
echo "Details: $RESULTS"
