#!/usr/bin/env bash
# good/code/X.lc: kod 0 i stdout zgodny z good/out/X.out; bad/*.lc: kod 1.
cd "$(dirname "$0")/.." || exit 1
pass=0; fail=0

for f in good/code/*.lc; do
  [ -e "$f" ] || continue
  out=$(./interpreter "$f" 2>/dev/null); code=$?
  if [ $code -eq 0 ] && [ "$out" == "$(cat "good/out/$(basename "$f" .lc).out")" ]; then
    pass=$((pass + 1))
  else
    echo "FAIL $f (kod $code)"; fail=$((fail + 1))
  fi
done

for f in bad/*.lc; do
  [ -e "$f" ] || continue
  ./interpreter "$f" >/dev/null 2>&1; code=$?
  if [ $code -eq 1 ]; then
    pass=$((pass + 1))
  else
    echo "FAIL $f (kod $code, oczekiwano 1)"; fail=$((fail + 1))
  fi
done

echo "$pass/$((pass + fail)) testów przeszło"
[ $fail -eq 0 ]
