#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# ADR 0010 feasibility probe. Run inside `nix develop` (needs coreutils timeout).
set -u
P=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14
GHC=$P/bin/ghc
LIB=$("$GHC" --print-libdir)
D=$(cd "$(dirname "$0")" && pwd)
REPO=/Users/angerman/Projects/zw3rk/jvm-ghc
MODS="C1Prim.hs C2Data.hs C3Clos.hs C4Rec.hs C5Unar.hs C6Xmod.hs"
cd "$D" || exit 2

echo "== build driver"
mkdir -p build
s=$(date +%s)
timeout 900 "$GHC" -package ghc -O0 -outputdir build Probe.hs -o probe > build.log 2>&1
echo "build rc=$? $(( $(date +%s) - s ))s"
[ -x ./probe ] || { tail -40 build.log; exit 1; }

rm -rf src out && mkdir -p src out
for m in $MODS; do cp "$REPO/oracle/0002/corpus/$m" src/; done

run() { # name hookflag outdir opt
  ( cd src && PROBE_HOOK=$2 timeout 600 ../probe "$LIB" "$4" -no-link -outputdir "$3" $MODS ) > "run-$1.log" 2>&1
  echo "$1 rc=$?"
}
for O in -O0 -O1; do
  run "hook$O" 1 "$D/out/hook$O" "$O"
  run "nohook$O" 0 "$D/out/nohook$O" "$O"
  run "hook2$O" 1 "$D/out/hook2$O" "$O"
  ( cd src && timeout 600 "$GHC" --make "$O" -no-link -outputdir "$D/out/ghc$O" $MODS ) > "run-ghc$O.log" 2>&1
  echo "ghc$O rc=$?"
  for m in $MODS; do
    b=${m%.hs}
    c() { cmp -s "out/$1/$b.$3" "out/$2/$b.$3" && echo same || echo DIFF; }
    echo "$O $b hi hook/nohook=$(c hook$O nohook$O hi) hi hook/ghc=$(c hook$O ghc$O hi) hi hook/hook2=$(c hook$O hook2$O hi) o hook/nohook=$(c hook$O nohook$O o)"
  done
  echo "summary determinism $O: $(diff <(grep -E '^(MODULE|  )' run-hook$O.log) <(grep -E '^(MODULE|  )' run-hook2$O.log) > /dev/null && echo same || echo DIFF)"
done
echo "== summaries -O1"
grep -E '^(MODULE|  )' run-hook-O1.log
echo "== summaries -O0 (MODULE lines)"
grep -E '^MODULE' run-hook-O0.log
