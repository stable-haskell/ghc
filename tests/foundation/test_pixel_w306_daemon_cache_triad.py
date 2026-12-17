#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""W306 INV-COMP-008 daemon cache epoch/state isolation triad.

Regression: legacy planWarmRecompile planned duplicates cold yet sealed
the last duplicate (mkSealed last-wins), so the NEXT daemon request
reported it cached. Positive: unique entries seal/reuse, a capacity
rebind bumps generation. Negative: duplicates never seal, empty/control
epoch inputs refuse even when the fingerprint matches, empty/control
socket bases refuse, stale generation after rebind refuses."""
from __future__ import annotations
import hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w306/harness"
COMP, RTS, OPT, TRIPLE = "ghc-9.14.1", "rts-abi-7", "O2", "aarch64-apple-darwin"
def fp(c=COMP, r=RTS, o=OPT, t=TRIPLE):
    p = "ghcd-epoch/v1\n" + "".join(f"{len(f)}:{f}\n" for f in (c, r, o, t))
    return hashlib.sha256(p.encode()).hexdigest()
HARNESS = r'''
module Main (main) where
import DaemonWarmCache
import GHC.Driver.Daemon
import IncrementalChecker (Hash256 (..), HSig (..), ModGraph, buildModGraph)
import Data.Word (Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
sig :: Word64 -> HSig
sig n = HSig (Hash256 n n n n)
graph :: ModGraph
graph = buildModGraph [("A", []), ("B", ["A"])]
tag :: Either String ([String], [String], WarmCache) -> String
tag (Right (d, c, w)) = "dirty=" ++ show d ++ " cached=" ++ show c
  ++ " mods=" ++ show (warmCacheModules w) ++ " gen=" ++ show (warmCacheGeneration w)
tag (Left e) = "Left " ++ e
tagE :: Either String () -> String
tagE (Left e) = "Left " ++ e; tagE (Right ()) = "Right"
die :: String -> IO a
die m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["legacy"] -> do
      let dup = [("A", sig 1, sig 11), ("A", sig 9, sig 99), ("B", sig 2, sig 22)]
          (d1, c1, w1) = planWarmRecompile graph emptyWarmCache dup
          nxt = [("A", sig 9, sig 99), ("B", sig 2, sig 22)]
          (d2, c2, w2) = planWarmRecompile graph w1 nxt
      putStrLn ("dup1 dirty=" ++ show d1 ++ " cached=" ++ show c1
        ++ " mods=" ++ show (warmCacheModules w1))
      putStrLn ("dupnext " ++ "dirty=" ++ show d2 ++ " cached=" ++ show c2
        ++ " gen=" ++ show (warmCacheGeneration w2))
      let (d3, c3, _w3) = planWarmRecompile graph emptyWarmCache nxt
          (d4, c4, _w4) = planWarmRecompile graph _w3 nxt
      putStrLn ("clean1 dirty=" ++ show d3 ++ " cached=" ++ show c3)
      putStrLn ("clean2 dirty=" ++ show d4 ++ " cached=" ++ show c4)
    ["epoch", f0] -> do
      let good = DaemonEpochInputs "ghc-9.14.1" "rts-abi-7" "O2" "aarch64-apple-darwin"
          emptyIn = DaemonEpochInputs "" "" "" ""
          ctrlIn = DaemonEpochInputs "ghc\n9" "rts-abi-7" "O2" "aarch64-apple-darwin"
      putStrLn ("good " ++ tagE (checkDaemonEpoch good f0))
      putStrLn ("emptyin " ++ tagE (checkDaemonEpoch emptyIn (daemonEpochFingerprint emptyIn)))
      putStrLn ("ctrlin " ++ tagE (checkDaemonEpoch ctrlIn (daemonEpochFingerprint ctrlIn)))
      putStrLn ("validgood " ++ show (validDaemonEpochInputs good))
      putStrLn ("validempty " ++ show (validDaemonEpochInputs emptyIn))
      putStrLn ("sockok " ++ maybe "Nothing" id (daemonSocketName "ghcd" f0))
      putStrLn ("sockempty " ++ maybe "Nothing" id (daemonSocketName "" f0))
      putStrLn ("sockctrl " ++ maybe "Nothing" id (daemonSocketName "gh\27cd" f0))
    ["cap", f0] -> do
      cold <- case newWarmCacheBounded 99 f0 "seal" of Right w -> pure w; Left e -> die e
      let ents = [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
          (d1, c1, w1) = case planWarmRecompileForEpochQ f0 "seal" graph cold ents of
            Right p -> p; Left e -> error e
          gen1 = warmCacheGeneration w1
      putStrLn ("sealed dirty=" ++ show d1 ++ " cached=" ++ show c1
        ++ " gen=" ++ show gen1 ++ " mods=" ++ show (warmCacheModules w1))
      w2 <- case withWarmCacheCapacity 2 w1 of Right w -> pure w; Left e -> die e
      putStrLn ("rebound gen=" ++ show (warmCacheGeneration w2)
        ++ " cap=" ++ show (warmCacheCapacity w2))
      putStrLn ("stalegen " ++ tag (planWarmRecompileForEpochQG gen1 False f0 "seal" graph w2 ents))
      putStrLn ("newgen " ++ tag (planWarmRecompileForEpochQG (warmCacheGeneration w2) False f0 "seal" graph w2 ents))
      putStrLn ("dupq " ++ tag (planWarmRecompileForEpochQ f0 "seal" graph w2 (ents ++ ents)))
    _ -> die "usage: legacy | epoch FP | cap FP"
'''
def run(cmd, cwd, timeout=300):
    env = {k: v for k, v in os.environ.items() if k != "GHCRTS" and not k.startswith("GHC_JVM_")}
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout, env=env)
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [GHCD / n for n in ("GHC/Driver/Daemon.hs", "DaemonWarmCache.hs", "IncrementalChecker.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
      "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
      f"-i{GHCD}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"),
      str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
class W306DaemonCacheTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w306-")
        cls.work = Path(cls.tmp.name); cls.bin = build_harness(cls.work); cls.f0 = fp()
        cls.out = {}
        for mode, extra in (("legacy", []), ("epoch", [cls.f0]), ("cap", [cls.f0])):
            proc = run([str(cls.bin), mode, *extra], cls.work)
            assert proc.returncode == 0, proc.stderr[-2000:]
            cls.out[mode] = dict(line.split(" ", 1) if " " in line else (line, "") for line in proc.stdout.splitlines())
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_duplicate_never_seals(self) -> None:
        leg = self.out["legacy"]
        self.assertEqual(leg["dup1"], 'dirty=["A","B"] cached=[] mods=["B"]')
        # A unsealed => edited; its ABI cascade dirties importer B too.
        self.assertEqual(leg["dupnext"], 'dirty=["A","B"] cached=[] gen=2')
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_clean_seal_and_rebind_reuse(self) -> None:
        self.assertEqual(self.out["legacy"]["clean1"], 'dirty=["A","B"] cached=[]')
        self.assertEqual(self.out["legacy"]["clean2"], 'dirty=[] cached=["A","B"]')
        self.assertEqual(self.out["epoch"]["good"], "Right")
        self.assertEqual(self.out["epoch"]["validgood"], "True")
        self.assertEqual(self.out["epoch"]["sockok"], f"ghcd-{self.f0[:16]}")
        cap = self.out["cap"]
        self.assertEqual(cap["sealed"], 'dirty=["A","B"] cached=[] gen=1 mods=["A","B"]')
        self.assertEqual(cap["rebound"], "gen=2 cap=2")
        self.assertTrue(cap["newgen"].startswith('dirty=[] cached=["A","B"]'), cap["newgen"])
    def test_3_negative_epoch_inputs_socket_stale_gen(self) -> None:
        e = self.out["epoch"]
        self.assertIn("malformed inputs", e["emptyin"]); self.assertIn("malformed inputs", e["ctrlin"])
        self.assertEqual(e["validempty"], "False")
        self.assertEqual(e["sockempty"], "Nothing"); self.assertEqual(e["sockctrl"], "Nothing")
        cap = self.out["cap"]
        self.assertIn("stale generation", cap["stalegen"]); self.assertIn("duplicate", cap["dupq"])
if __name__ == "__main__": unittest.main()
