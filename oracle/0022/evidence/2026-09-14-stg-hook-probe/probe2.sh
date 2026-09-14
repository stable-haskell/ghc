# SPDX-License-Identifier: Apache-2.0
# Body run inline, from the probe scratch directory, after probe.sh:
#   nix develop <repo> -c timeout 1500 bash -c '<this body>' 2>&1 | tee probe2.out
set -u
P=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14; GHC=$P/bin/ghc; LIB=$($GHC --print-libdir); D=$PWD
MODS="C1Prim.hs C2Data.hs C3Clos.hs C4Rec.hs C5Unar.hs C6Xmod.hs"
for O in -O0 -O1; do
  (cd src && PROBE_HOOK=1 ../probe "$LIB" $O -no-link -ddump-stg-final -ddump-to-file -dsuppress-uniques -outputdir "$D/out/hookd$O" $MODS) > run-hookd$O.log 2>&1; echo "hookd$O rc=$?"
  (cd src && $GHC --make $O -no-link -ddump-stg-final -ddump-to-file -dsuppress-uniques -outputdir "$D/out/ghcd$O" $MODS) > run-ghcd$O.log 2>&1; echo "ghcd$O rc=$?"
  for m in $MODS; do b=${m%.hs}
    si() { $GHC --show-iface "out/$1/$b.hi" 2>&1; }
    f1=$(ls out/hookd$O/$b*stg-final* 2>/dev/null | head -1); f2=$(ls out/ghcd$O/$b*stg-final* 2>/dev/null | head -1)
    dc=$( [ -n "$f1" ] && [ -n "$f2" ] && cmp -s "$f1" "$f2" && echo same || echo "DIFF($f1|$f2)")
    echo "$O $b stg-final driver/ghc=$dc iface-text-lines hook/nohook=$(diff <(si hook$O) <(si nohook$O) | grep -c "^[<>]") hook/hook2=$(diff <(si hook$O) <(si hook2$O) | grep -c "^[<>]") hook/ghc=$(diff <(si hook$O) <(si ghc$O) | grep -c "^[<>]")"
  done
done
rm -rf out/same first; mkdir -p first
(cd src && PROBE_HOOK=1 ../probe "$LIB" -O1 -no-link -outputdir "$D/out/same" $MODS) > /dev/null 2>&1; cp out/same/*.hi first/
rm -rf out/same
(cd src && PROBE_HOOK=1 ../probe "$LIB" -O1 -no-link -outputdir "$D/out/same" $MODS) > /dev/null 2>&1
for m in $MODS; do b=${m%.hs}; echo "same-outputdir rerun $b hi-bytes=$(cmp -s first/$b.hi out/same/$b.hi && echo same || echo DIFF)"; done
echo "--- iface text diff sample hook-O1 vs hook2-O1 C1Prim"
diff <($GHC --show-iface out/hook-O1/C1Prim.hi) <($GHC --show-iface out/hook2-O1/C1Prim.hi) | head -12
