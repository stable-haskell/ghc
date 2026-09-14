#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# Goal 0022 corpus freeze inspection. Exports every corpus program with the
# installed frontend at -O0 and -O1, then:
#   inspect.py     - the bindings reachable from `entry`, and whether each is
#                    inside the Goal 0022 subset (a prototype of admission);
#   categories.py  - whether each positive program exercises its category.
# Run inside `nix develop`, after `make frontend`:
#   bash oracle/0022/evidence/2026-09-14-corpus-freeze/freeze.sh
set -u
ROOT=$(git rev-parse --show-toplevel)
HERE="$ROOT/oracle/0022/evidence/2026-09-14-corpus-freeze"
FE="$ROOT/.build/frontend/bin/ghc-jvm-frontend"
W=$(mktemp -d)
trap 'rm -rf "$W"' EXIT

for d in "$ROOT"/oracle/0022/corpus/[SN]*/; do
  id=$(basename "$d")
  mods=$(cd "$d" && ls | grep -E '^[SN][0-9].*\.hs$' | tr '\n' ' ')
  for L in -O0 -O1; do
    w="$W/$id/$L"
    mkdir -p "$w/src"
    for m in $mods; do cp "$d/$m" "$w/src/"; done
    # shellcheck disable=SC2086
    (cd "$w/src" && "$FE" --jstg-out "$w/jstg" "$L" -no-link -outputdir "$w/out" $mods) > "$w/frontend.log" 2>&1 \
      || { echo "$id $L: frontend failed"; cat "$w/frontend.log"; exit 1; }
  done
done

echo "== inspection"
python3 "$HERE/inspect.py" "$W"
echo "== categories"
python3 "$HERE/categories.py" "$W"
