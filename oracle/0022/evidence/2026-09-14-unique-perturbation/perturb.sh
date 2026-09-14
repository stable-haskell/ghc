#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
#
# Goal 0022 AC3 measurement: how JSTG v2 documents move when GHC's unique
# allocation changes (ADR 0010 section 4 bound). Not a pass/fail test.
#
# Exports the frozen Goal 0002 corpus (C1-C6) at -O0 and -O1, once with
# default unique allocation and once with -dinitial-unique and
# -dunique-increment changed, at the same fixed paths, and reports per module
# whether the documents are byte-identical and which identities differ.
#
# Run inside `nix develop`, after `make frontend`:
#   bash oracle/0022/evidence/2026-09-14-unique-perturbation/perturb.sh
set -u
ROOT=$(git rev-parse --show-toplevel)
FE="$ROOT/.build/frontend/bin/ghc-jvm-frontend"
W=$(mktemp -d)
trap 'rm -rf "$W"' EXIT
MODS="C1Prim C2Data C3Clos C4Rec C5Unar C6Xmod"
PERTURB="-dinitial-unique=987654 -dunique-increment=13"

mkdir -p "$W/src"
for m in $MODS; do cp "$ROOT/oracle/0002/corpus/$m.hs" "$W/src/"; done

export_to() { # level outdir extra-flags...
  local level=$1 out=$2; shift 2
  rm -rf "$W/jstg" "$W/obj"
  (cd "$W/src" && "$FE" --jstg-out "$W/jstg" "$level" "$@" -no-link -outputdir "$W/obj" $(for m in $MODS; do printf '%s.hs ' "$m"; done)) > "$W/log" 2>&1 \
    || { echo "frontend failed: $level $*"; cat "$W/log"; exit 1; }
  rm -rf "$out" && cp -R "$W/jstg" "$out"
}

for L in -O0 -O1; do
  export_to "$L" "$W/default$L"
  # shellcheck disable=SC2086
  export_to "$L" "$W/perturbed$L" $PERTURB
done

# Control: the flags must change GHC's uniques, or byte-identical documents
# would say nothing. Raw STG dumps (no -dsuppress-uniques) must differ.
dump() { # outdir extra-flags...
  local out=$1; shift
  rm -rf "$out" && mkdir -p "$out"
  (cd "$W/src" && "$FE" --jstg-no-hook -O1 "$@" -no-link -ddump-stg-final -ddump-to-file -outputdir "$out" C4Rec.hs) > /dev/null 2>&1
  grep -v -E '^[0-9]{4}-[0-9]{2}-[0-9]{2} ' "$out/C4Rec.dump-stg-final"
}
if [ "$(dump "$W/dump-default")" = "$(dump "$W/dump-perturbed" $PERTURB)" ]; then
  echo "CONTROL FAILED: the perturbation flags did not change C4Rec's raw STG uniques"
else
  echo "control: raw STG dumps of C4Rec differ under the perturbation flags (uniques changed)"
fi

python3 - "$W" <<'EOF'
import json, os, sys
w = sys.argv[1]

def identities(x, out):
    if isinstance(x, dict):
        if "entity" in x:
            kind = "local" if "module" not in x else ("internal" if "ord" in x else "global")
            out.add((kind, json.dumps(x, sort_keys=True, separators=(",", ":"))))
        for v in x.values():
            identities(v, out)
    elif isinstance(x, list):
        for v in x:
            identities(v, out)

for level in ("-O0", "-O1"):
    for f in sorted(os.listdir(os.path.join(w, "default" + level))):
        a = open(os.path.join(w, "default" + level, f), "rb").read()
        b = open(os.path.join(w, "perturbed" + level, f), "rb").read()
        if a == b:
            print(f"{level} {f}: byte-identical")
            continue
        ia, ib = set(), set()
        identities(json.loads(a), ia)
        identities(json.loads(b), ib)
        only_a = sorted(ia - ib)
        only_b = sorted(ib - ia)
        kinds = {}
        for kind, _ in only_a + only_b:
            kinds[kind] = kinds.get(kind, 0) + 1
        print(f"{level} {f}: DIFFERENT; identities only in default={len(only_a)}, only in perturbed={len(only_b)}, by kind={kinds}")
        for kind, ident in (only_a + only_b)[:6]:
            print(f"    {kind} {ident}")
EOF
echo "perturbation flags: $PERTURB"
