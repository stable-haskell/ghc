# SPDX-License-Identifier: Apache-2.0
# Run from the probe scratch directory, after probe2.sh. The first run was
# inline and its output transcribed. Re-run as a whole with
#   nix develop <repo> -c timeout 900 bash probe3.sh > probe3.out 2>&1
# which produced output byte-identical to the transcription.
echo '--- dump diff C1Prim -O1 (driver < > ghc)'
diff out/hookd-O1/C1Prim.dump-stg-final out/ghcd-O1/C1Prim.dump-stg-final | head -20
echo '--- diff line counts per module'
for b in C1Prim C2Data C3Clos C4Rec C5Unar C6Xmod; do for O in -O0 -O1; do
  printf '%s %s %s\n' $O $b "$(diff out/hookd$O/$b.dump-stg-final out/ghcd$O/$b.dump-stg-final | grep -c '^[<>]')"
done; done
echo '--- same-dir hook vs nohook hi bytes'
# second part, inside nix develop:
P=/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14; LIB=$($P/bin/ghc --print-libdir); D=$PWD
MODS="C1Prim.hs C2Data.hs C3Clos.hs C4Rec.hs C5Unar.hs C6Xmod.hs"
for O in -O0 -O1; do
  rm -rf out/same h n; mkdir -p h n
  (cd src && PROBE_HOOK=1 ../probe "$LIB" $O -no-link -outputdir "$D/out/same" $MODS) >/dev/null 2>&1; cp out/same/*.hi out/same/*.o h/
  rm -rf out/same
  (cd src && PROBE_HOOK=0 ../probe "$LIB" $O -no-link -outputdir "$D/out/same" $MODS) >/dev/null 2>&1; cp out/same/*.hi out/same/*.o n/
  for m in $MODS; do b=${m%.hs}; echo "$O $b hook/nohook same-dir: hi=$(cmp -s h/$b.hi n/$b.hi && echo same || echo DIFF) o=$(cmp -s h/$b.o n/$b.o && echo same || echo DIFF)"; done
done
