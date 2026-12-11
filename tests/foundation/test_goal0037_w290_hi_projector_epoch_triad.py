#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w290-g12: PureTH/hi epoch caching + stale-digest refusal.

Regression: legacy projection saturated fixity precedence (99 == 9 on
the wire), accepted duplicate (module,occ,ns) records, and the epoch
tag treated duplicate digests as a different set -- stale/conflicting
interfaces reused silently. Positive (+): checked projection equals
legacy bytes for valid records, round-trips, order-free set epoch,
stamped reuse skips only on a fresh epoch. Negative (-): out-of-range
precedence, duplicate keys, stale/malformed epoch digests fail closed.
Java leg verifies blob magic via _jvm_test_cache.cached_javac.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
PROJ, REAL, REUSE = MSTG / "LegacyHiProjector.hs", MSTG / "RealGhcHi.hs", MSTG / "UnifiedReuse.hs"
PINNED = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
FLAGS = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists"]
HARNESS = r'''
{-# OPTIONS_GHC -Wno-missing-signatures #-} module Main (main) where
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified LegacyHiProjector as P
import qualified RealGhcHi as R
import qualified UnifiedReuse as U
rec occ sig sem = P.IfaceRecord "M" occ "v" "Int -> Int" [] "s" "d" P.NoFixity sig sem
sig32 = B.replicate 32 7; sem32 = B.replicate 32 9; base = rec "f" sig32 sem32
badP = base {P.irFixity = P.FixitySpec P.AssocLeft 99}
dupK = rec "f" (B.replicate 32 1) sem32
swapA = rec "g" (B.pack [97,98]) (B.pack [99]); swapB = rec "g" (B.pack [97]) (B.pack [98,99])
chk m b = unless b (error ("HARNESS-FAIL: " ++ m))
isL (Left _) = True; isL (Right _) = False
main = do
  chk "checked-eq-legacy" (P.projectLegacyHiChecked [base] == Right (P.projectLegacyHi [base]))
  chk "roundtrip" (case P.decodeLegacyHiChecked (P.projectLegacyHi [base]) of
    { Right bl -> P.blobRecords bl == [base]; Left _ -> False })
  chk "digest-boundary" (P.hiDigestBytes swapA /= P.hiDigestBytes swapB)
  chk "fp-digest-sensitive" (R.recordFingerprint base /= R.recordFingerprint dupK)
  chk "legacy-saturates-doc" (P.projectLegacyHi [badP] == P.projectLegacyHi
      [base {P.irFixity = P.FixitySpec P.AssocLeft 9}])
  chk "checked-refuses-prec99" (isL (P.projectLegacyHiChecked [badP]))
  chk "checked-refuses-prec-neg" (isL (P.projectLegacyHiChecked
      [base {P.irFixity = P.FixitySpec P.AssocLeft (-1)}]))
  chk "checked-refuses-dup" (isL (P.projectLegacyHiChecked [base, dupK]))
  chk "decodechecked-refuses-dup" (isL (P.decodeLegacyHiChecked (P.projectLegacyHi [base, dupK])))
  chk "real-refuses-dup" (case R.projectToGhcModIface "u" "M" [base, dupK] of
    { Left (R.GhcDuplicateRecord k) -> k == "f"; _ -> False })
  case R.projectToGhcModIface "u" "M" [base] of
    Right _ -> pure (); Left e -> error (R.renderGhcIfaceError e)
  let d1 = B.replicate 32 3; d2 = B.replicate 32 4; ep = U.hiEpochFingerprint [d1, d2]
  chk "epoch-dedupe-set" (U.hiEpochFingerprint [d1, d1, d2] == ep)
  chk "epoch-order-free" (U.hiEpochFingerprint [d2, d1] == ep)
  chk "epoch-boundary" (U.hiEpochFingerprint [B.pack [97,98], B.pack [99]] /=
      U.hiEpochFingerprint [B.pack [97], B.pack [98,99]])
  chk "checkepoch-ok" (U.checkHiEpoch ep [d2, d1] == Right ep)
  chk "checkepoch-stale" (isL (U.checkHiEpoch (U.hiEpochFingerprint [d1]) [d1, d2]))
  chk "checkepoch-malformed-cached" (isL (U.checkHiEpoch (B.replicate 31 0) [d1]))
  chk "checkepoch-malformed-current" (isL (U.checkHiEpoch ep [B.pack [1, 2], d2]))
  chk "records-digests" (length (P.recordsEpochDigests [base, dupK]) == 2)
  B.writeFile "blob.bin" (P.projectLegacyHi [base])
  r1 <- U.writeBytesReuseStamped True ep ep "blob.bin" (P.projectLegacyHi [base])
  chk "stamped-reuse-fresh" (r1 == Right False)
  r2 <- U.writeBytesReuseStamped True (B.replicate 32 0) ep "blob.bin" (P.projectLegacyHi [base])
  chk "stamped-reemit-stale" (r2 == Right True)
  putStrLn "HARNESS-OK"
'''
JAVA = r'''
import java.nio.file.*;
public class HiMagicCheck {
  public static void main(String[] a) throws Exception {
    byte[] b = Files.readAllBytes(Path.of(a[0]));
    byte[] m = "GHCLegHi1".getBytes(java.nio.charset.StandardCharsets.US_ASCII);
    if (b.length < 9 || !java.util.Arrays.equals(java.util.Arrays.copyOf(b, 9), m))
      throw new IllegalStateException("bad magic");
    System.out.println("JAVA-MAGIC-OK " + b.length);
  }
}
'''

class HiProjectorEpochTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w290-g12-"))
        (cls.tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
        (cls.tmp / "HiMagicCheck.java").write_text(JAVA, encoding="utf-8")
        cls.java_dir = cached_javac([cls.tmp / "HiMagicCheck.java"])
        ghc = PINNED if Path(PINNED).exists() else (shutil.which("ghc") or "ghc")
        cmd = [ghc, "--make", "-O1", *FLAGS, "-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers", "-package", "directory",
               "-package", "ghc", "-package", "ghc-boot", f"-i{MSTG}", str(cls.tmp / "Harness.hs"),
               "-outputdir", str(cls.tmp / "obj"), "-o", str(cls.tmp / "harness")]
        r = subprocess.run(cmd, capture_output=True, timeout=600, cwd=str(cls.tmp))
        assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode("utf-8", "replace")

    def run_harness(self) -> subprocess.CompletedProcess:
        return subprocess.run([str(self.tmp / "harness")], capture_output=True, timeout=120, cwd=str(self.tmp))

    def java_check(self, blob: Path) -> subprocess.CompletedProcess:
        java = str(Path(resolve_javac()).with_name("java"))
        return subprocess.run([java, "-cp", str(self.java_dir), "HiMagicCheck", str(blob)],
                              capture_output=True, timeout=120)

    def test_regression_wiring(self) -> None:
        proj, real, reuse = (p.read_text(encoding="utf-8") for p in (PROJ, REAL, REUSE))
        for n in ("projectLegacyHiChecked", "decodeLegacyHiChecked", "validateIfaceRecords",
                  "recordsEpochDigests", "Note [Hi epoch checked projection]"):
            self.assertIn(n, proj, n)
        for n in ("GhcDuplicateRecord", "duplicateRecordKey"):
            self.assertIn(n, real, n)
        for n in ("checkHiEpoch", "Note [Hi epoch fingerprint set semantics]"):
            self.assertIn(n, reuse, n)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)

    def test_plus_checked_roundtrip_epoch_java(self) -> None:
        p = self.run_harness()
        self.assertEqual(p.returncode, 0, p.stderr.decode("utf-8", "replace")[-2000:])
        self.assertIn(b"HARNESS-OK", p.stdout)
        j = self.java_check(self.tmp / "blob.bin")
        self.assertEqual(j.returncode, 0, j.stderr.decode("utf-8", "replace"))
        self.assertIn(b"JAVA-MAGIC-OK", j.stdout)
        self.assertGreater(int(j.stdout.split()[1]), 19)

    def test_negative_refusals(self) -> None:
        # Harness asserts Haskell-side refusals (prec, dup keys both
        # projectors, stale/malformed epoch); Java leg independently
        # refuses a corrupted-magic blob through the public JVM path.
        self.assertEqual(self.run_harness().returncode, 0)  # creates blob.bin
        bad = self.tmp / "badmagic.bin"
        bad.write_bytes(b"XXXXXXXXX" + (self.tmp / "blob.bin").read_bytes()[9:])
        self.assertNotEqual(self.java_check(bad).returncode, 0)

if __name__ == "__main__":
    unittest.main()
