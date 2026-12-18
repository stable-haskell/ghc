#!/usr/bin/env bash
# Fail-fast gate for the Stage 1 base overlay.
#
# Every MicroHs base-library module imported by bootstrap/mhs/shims or
# bootstrap/mhs/tool-shims must either be shadowed by a shim source file
# or be listed in exposed-modules of the overlaid lib/base.cabal.
# Otherwise the stage build dies hours later with
# "error: Module not found: <Mod>" (only exported base modules get a
# <Mod>.txt index, so other-modules are invisible outside base).
#
# Usage: check-shim-visibility.sh OVERLAID_LIB [MHS_SRC]
#   OVERLAID_LIB is the lib tree with pkg-overlay/base applied (in CI this
#   is the rebuild scratch dir; see rebuild-mhs-packages.sh).
#   MHS_SRC defaults to $ROOT/_build/mhs-src (the Phase 1 checkout, with
#   Phase 2a MicroHs patches applied) and is only used to tell
#   MicroHs-provided modules apart from tree- and package-provided ones.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
OVERLAID_LIB="${1:?usage: check-shim-visibility.sh OVERLAID_LIB [MHS_SRC]}"
MHS_SRC="${2:-$ROOT/_build/mhs-src}"

if [ ! -f "$OVERLAID_LIB/base.cabal" ]; then
  echo "ERROR: no base.cabal under OVERLAID_LIB=$OVERLAID_LIB" >&2
  exit 1
fi
if [ ! -f "$MHS_SRC/lib/base.cabal" ]; then
  echo "ERROR: no lib/base.cabal under MHS_SRC=$MHS_SRC" >&2
  exit 1
fi

work="$(mktemp -d "${TMPDIR:-/tmp}/shim-visibility.XXXXXXXX")"
trap 'rm -rf "$work"' EXIT

exposed="$work/exposed.txt"
awk '/^    exposed-modules:/{on=1; next} /^    other-modules:/{on=0} on && /^[[:space:]]+[A-Z][A-Za-z0-9_.]*$/ {gsub(/ /, ""); print}' \
  "$OVERLAID_LIB/base.cabal" | sort -u > "$exposed"

imports="$work/imports.txt"
grep -rhoE '^[[:space:]]*import[[:space:]]+(qualified[[:space:]]+)?[A-Z][A-Za-z0-9_.]*' \
  "$ROOT/bootstrap/mhs/shims" "$ROOT/bootstrap/mhs/tool-shims" \
  | sed -E 's/^ *import +//; s/^qualified +//' | sort -u > "$imports"
if [ ! -s "$imports" ]; then
  echo "ERROR: no shim imports found; refusing to pass vacuously" >&2
  exit 1
fi

fail=0
while IFS= read -r mod; do
  [ -n "$mod" ] || continue
  rel="$(printf '%s' "$mod" | tr . /).hs"
  if [ -f "$ROOT/bootstrap/mhs/shims/$rel" ] \
      || [ -f "$ROOT/bootstrap/mhs/tool-shims/$rel" ]; then
    continue
  fi
  if [ ! -f "$MHS_SRC/lib/$rel" ]; then
    continue
  fi
  if ! grep -qx "$mod" "$exposed"; then
    echo "ERROR: shim imports hidden MicroHs base module: $mod" >&2
    echo "  (expose it in pkg-overlay/base, or shadow it with a shim)" >&2
    fail=1
  fi
done < "$imports"

if [ "$fail" -ne 0 ]; then
  exit 1
fi
echo "shim visibility OK ($(wc -l < "$imports" | tr -d ' ') shim imports checked)"
