#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w288-g04: upstream GHC 9.14 .hi fingerprint projection.

Regression: RealGhcHi stamped every declaration with constant fingerprint0,
dropping H_sig/H_sem, so digest-only changes were invisible to GHC
recompilation logic and to UnifiedReuse epochs.
Positive (+): recordFingerprint tracks H_sig/H_sem via upstream
fingerprintByteString(hiDigestBytes), framed so (ab,c)!=(a,bc);
hiEpochFingerprint is a 32-byte order-free epoch tag over digests.
Negative (-): empty unit/module, bad namespace/occurrence/precedence refuse;
tampered blobs refuse; epoch drift/empty/truncated cached fingerprints
rewrite despite identical bytes (INV-COMP-008).
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; MSTG = ROOT / "native-hs/mstg"
BUILD = ROOT / ".build/w288-g04"
HARNESS = r"""
module Main (main) where
import Control.Monad (forM_, unless)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import GHC.Utils.Fingerprint (fingerprint0, fingerprintByteString)
import qualified LegacyHiProjector as Proj
import qualified RealGhcHi as Real
import qualified UnifiedReuse as Reuse
import System.Environment (getArgs); import System.Exit (exitFailure)
import System.FilePath ((</>)); import System.IO (hPutStrLn, stderr)
failWith :: String -> IO a
failWith m = do hPutStrLn stderr m; exitFailure
must :: String -> Bool -> IO ()
must label ok = unless ok (failWith label)
rec :: BS.ByteString -> BS.ByteString -> Proj.IfaceRecord
rec sig sem = Proj.IfaceRecord { Proj.irModule = "M", Proj.irOccName = "foo"
  , Proj.irNameSpace = "v", Proj.irTypeRepr = "Int", Proj.irRoles = []
  , Proj.irStrictness = "", Proj.irDemand = "", Proj.irFixity = Proj.NoFixity
  , Proj.irHSig = sig, Proj.irHSem = sem }
sigA :: BS.ByteString; semA :: BS.ByteString; sigB :: BS.ByteString
sigA = BS.pack [1 .. 32]; semA = BS.pack [33 .. 64]; sigB = BS.pack [65 .. 96]
fpMode :: IO ()
fpMode = do
  let rA = rec sigA semA
  must "sig-drift-invisible" (Real.recordFingerprint rA /= Real.recordFingerprint (rec sigB semA))
  must "sem-drift-invisible" (Real.recordFingerprint rA /= Real.recordFingerprint (rec sigA sigB))
  must "framing-collision" (Real.recordFingerprint (rec (BS.pack [97,98]) (BS.pack [99])) /= Real.recordFingerprint (rec (BS.pack [97]) (BS.pack [98,99])))
  must "equal-digests-differ" (Real.recordFingerprint rA == Real.recordFingerprint (rec sigA semA))
  must "not-upstream-fingerprint" (Real.recordFingerprint rA == fingerprintByteString (Proj.hiDigestBytes rA))
  must "constant-fingerprint0" (Real.recordFingerprint rA /= fingerprint0)
  case Real.projectToGhcModIface "main" "M" [rA] of
    Left e -> failWith ("LEFT " ++ Real.renderGhcIfaceError e)
    Right _ -> putStrLn "FP-OK"
epochMode :: IO ()
epochMode = do
  let e1 = Reuse.hiEpochFingerprint [sigA, semA]
      e2 = Reuse.hiEpochFingerprint [semA, sigA]
      e3 = Reuse.hiEpochFingerprint [sigB, semA]
      framed1 = Reuse.hiEpochFingerprint [BS.pack [97,98], BS.pack [99]]
      framed2 = Reuse.hiEpochFingerprint [BS.pack [97], BS.pack [98,99]]
  must "epoch-ordered" (e1 == e2)
  must "epoch-drift-blind" (e1 /= e3)
  must "epoch-framing-collision" (framed1 /= framed2)
  must "epoch-not-sha256-shaped" (BS.length e1 == 32 && Reuse.isSha256 e1)
  must "legacy-framing-collision" (Proj.hiDigestBytes (rec (BS.pack [97,98]) (BS.pack [99])) /= Proj.hiDigestBytes (rec (BS.pack [97]) (BS.pack [98,99])))
  putStrLn "EPOCH-OK"
negMode :: FilePath -> IO ()
negMode dir = do
  let rA = rec sigA semA
  forM_ [("NEG-UNIT", Real.projectToGhcModIface "" "M" []), ("NEG-MOD", Real.projectToGhcModIface "main" "" []), ("NEG-NS", Real.projectToGhcModIface "main" "M" [rA { Proj.irNameSpace = "zzz" }]), ("NEG-OCC", Real.projectToGhcModIface "main" "M" [rA { Proj.irOccName = "" }]), ("NEG-PREC", Real.projectToGhcModIface "main" "M" [rA { Proj.irFixity = Proj.FixitySpec Proj.AssocLeft 99 }])] $ \(label, result) -> case result of
    Left e -> putStrLn (label ++ " " ++ Real.renderGhcIfaceError e)
    Right _ -> failWith ("accepted " ++ label)
  let flipAt i s = BS.take i s <> BS.pack [BS.index s i `xor` 1] <> BS.drop (i + 1) s
      blob = Proj.projectLegacyHi [rA]
  case Proj.decodeLegacyHi (flipAt 12 blob) of
    Left e -> putStrLn ("NEG-TAMPER " ++ take 40 e)
    Right _ -> failWith "accepted tampered blob"
  let path = dir </> "obj.bin"; bytes = BS.pack [9, 9, 9]; epoch = BS.replicate 32 7
  _ <- Reuse.writeBytesReuseStamped True epoch epoch path bytes
  reused <- Reuse.writeBytesReuseStamped True epoch epoch path bytes
  must "stamp-reuse" (reused == Right False)
  forM_ [("stamp-drift", BS.replicate 32 8), ("stamp-empty", BS.empty), ("stamp-truncated", BS.replicate 31 7)] $ \(label, cached) -> do
    rewritten <- Reuse.writeBytesReuseStamped True cached epoch path bytes
    must label (rewritten == Right True)
  putStrLn "NEG-OK"
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["fp"] -> fpMode; ["epoch"] -> epochMode
    ["neg", dir] -> negMode dir; _ -> failWith "usage"
"""
def pinned_ghc() -> str | None:
    if (env := os.environ.get("PINNED_GHC")) and Path(env).exists(): return env
    hits = sorted(glob.glob("/nix/store/*-ghc-9.14.1/bin/ghc"))
    if hits: return hits[0]
    ghc = shutil.which("ghc")
    return ghc if ghc and "9.14" in subprocess.run([ghc, "--version"], capture_output=True, text=True, timeout=60).stdout else None
def build_harness(tmp: Path) -> Path:
    ghc = pinned_ghc()
    if not ghc: raise unittest.SkipTest("no pinned GHC 9.14 available")
    (tmp / "Harness.hs").write_text(HARNESS, encoding="utf-8")
    BUILD.mkdir(parents=True, exist_ok=True); binp, obj = BUILD / "harness", BUILD / "obj"
    pkgs = [f for p in ("base", "bytestring", "containers", "directory", "filepath", "ghc", "ghc-boot") for f in ("-package", p)]
    r = subprocess.run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
                        "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                        "-threaded", "-hide-all-packages", *pkgs, f"-i{MSTG}",
                        "-main-is", "Main", str(tmp / "Harness.hs"),
                        "-outputdir", str(obj), "-o", str(binp)],
                       capture_output=True, text=True, timeout=1200)
    assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
    return binp
class HiProjectorReuseTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w288-g04-")); cls.bin = build_harness(cls.tmp)
    def go(self, *args: str):
        return subprocess.run([str(self.bin), *args], capture_output=True, text=True, timeout=300)
    def test_regression_fingerprint_tracks_digests(self) -> None:
        r = self.go("fp"); self.assertEqual((r.returncode, r.stdout.strip()), (0, "FP-OK"), r.stderr)
        probe = self.tmp / "Probe.java"
        probe.write_text("public class Probe { public static void main(String[] a) { System.out.println(42); } }\n", encoding="utf-8")
        self.assertTrue((Path(cached_javac([probe])) / "Probe.class").exists())
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_epoch_fingerprint(self) -> None:
        r = self.go("epoch"); self.assertEqual((r.returncode, r.stdout.strip()), (0, "EPOCH-OK"), r.stderr)
    def test_negative_fail_closed(self) -> None:
        r = self.go("neg", str(self.tmp))
        self.assertEqual(r.returncode, 0, r.stderr); self.assertIn("NEG-OK", r.stdout)
        for needle in ("NEG-UNIT RealGhcHi: refusing to project an empty unit name", "NEG-MOD RealGhcHi: refusing to project an empty module name",
                       "NEG-NS RealGhcHi: unknown name-space tag", "NEG-OCC RealGhcHi: refusing to project empty occurrence name",
                       "NEG-PREC RealGhcHi: fixity precedence out of range: 99", "NEG-TAMPER LegacyHi:"):
            self.assertIn(needle, r.stdout)
if __name__ == "__main__":
    unittest.main()
