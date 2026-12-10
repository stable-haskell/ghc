#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s5c INV-COMP-008 daemon epoch invalidation triad.
Fingerprint = SHA-256 over compiler+RTS ABI+opt tier+target triple
(length-prefixed payload, Haskell `GHC.Driver.Daemon`); warm cache
auto-invalidates and MCP epoch tokens fail closed on drift."""
from __future__ import annotations
import hashlib, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs/ghcd"
BIN = ROOT / ".build/w275-s5c/harness"
COMP, RTS, OPT, TRIPLE = "ghc-9.14.1", "rts-abi-7", "O2", "aarch64-apple-darwin"
def payload(c=COMP, r=RTS, o=OPT, t=TRIPLE):
    return "ghcd-epoch/v1\n" + "".join(f"{len(f)}:{f}\n" for f in (c, r, o, t))
def fp(**kw): return hashlib.sha256(payload(**kw).encode()).hexdigest()
HARNESS = r'''
module Main (main) where
import DaemonWarmCache
import GHC.Driver.Daemon
import GhcdMcpEpoch
import IncrementalChecker (Hash256 (..), HSig (..), ModGraph, buildModGraph)
import Data.Word (Word64)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
inp :: String -> String -> String -> String -> DaemonEpochInputs
inp c r o t = DaemonEpochInputs c r o t
base :: DaemonEpochInputs
base = inp "ghc-9.14.1" "rts-abi-7" "O2" "aarch64-apple-darwin"
tagE :: Either String () -> String
tagE (Left e) = "Left " ++ e; tagE (Right ()) = "Right"
tagP2 :: Either String ([String], [String], WarmCache) -> String
tagP2 (Right (d, c, _w)) = "dirty=" ++ show d ++ " cached=" ++ show c
tagP2 (Left e) = "Left " ++ e
sig :: Word64 -> HSig
sig n = HSig (Hash256 n n n n)
entries :: [(String, HSig, HSig)]
entries = [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
graph :: ModGraph
graph = buildModGraph [("A", []), ("B", ["A"])]
die :: String -> IO a
die m = do hPutStrLn stderr m; exitFailure
main :: IO ()
main = do
  args <- getArgs
  case args of
    ["fps"] -> do
      mapM_ (\(n, i) -> putStrLn (n ++ " " ++ daemonEpochFingerprint i))
        [ ("base", base), ("compiler", inp "ghc-9.14.2" "rts-abi-7" "O2" "aarch64-apple-darwin")
        , ("rts", inp "ghc-9.14.1" "rts-abi-8" "O2" "aarch64-apple-darwin")
        , ("opt", inp "ghc-9.14.1" "rts-abi-7" "O0" "aarch64-apple-darwin")
        , ("triple", inp "ghc-9.14.1" "rts-abi-7" "O2" "x86_64-pc-linux-gnu")
        , ("again", base) ]
      putStrLn ("empty " ++ sha256Hex ""); putStrLn ("abc " ++ sha256Hex "abc")
      putStrLn ("long " ++ sha256Hex (replicate 200 'x'))
      let f0 = daemonEpochFingerprint base
      putStrLn ("sock " ++ maybe "Nothing" id (daemonSocketName "ghcd" f0))
      putStrLn ("sockbad " ++ maybe "Nothing" id (daemonSocketName "ghcd" "NOPE"))
      putStrLn ("checkok " ++ tagE (checkDaemonEpoch base f0))
      putStrLn ("checkbad " ++ tagE (checkDaemonEpoch base (replicate 64 '0')))
      putStrLn ("checkmalformed " ++ tagE (checkDaemonEpoch base "xyz"))
    ["warm", f0, f1] -> do
      cold <- case newWarmCache f0 of Right w -> pure w; Left e -> die e
      let (d1, c1, w1) = case planWarmRecompileForEpoch f0 graph cold entries of
            Right p -> p; Left e -> error e
      putStrLn ("cold dirty=" ++ show d1 ++ " cached=" ++ show c1
        ++ " epoch=" ++ warmCacheEpoch w1)
      putStrLn ("same " ++ tagP2 (planWarmRecompileForEpoch f0 graph w1 entries))
      putStrLn ("drift " ++ tagP2 (planWarmRecompileForEpoch f1 graph w1 entries))
      putStrLn ("checkok " ++ tagE (checkWarmCacheEpoch w1 f0)); putStrLn ("checkdrift " ++ tagE (checkWarmCacheEpoch w1 f1))
      putStrLn ("malformed " ++ tagP2 (planWarmRecompileForEpoch "ZZZ" graph w1 entries))
      putStrLn ("newmalformed " ++ tagE (newWarmCache "short" >>= \_ -> Right ()))
      let (dl, cl, _wl) = planWarmRecompile graph emptyWarmCache entries
      putStrLn ("legacy dirty=" ++ show dl ++ " cached=" ++ show cl)
    ["store", f0, f1] -> do
      mv <- newStore
      _ <- baseEpoch mv [] []
      b1 <- bindStoreFingerprint mv "bad"; b2 <- bindStoreFingerprint mv f0
      b3 <- bindStoreFingerprint mv f0; b4 <- bindStoreFingerprint mv f1
      bound <- storeFingerprint mv
      putStrLn ("binds " ++ show [b1, b2, b3, b4] ++ " bound=" ++ bound)
      ok <- validateEpochTokenBoundIO mv f0 0; bad <- validateEpochTokenBoundIO mv f1 0
      mal <- validateEpochTokenBoundIO mv "nope" 0
      putStrLn ("ok " ++ either renderEpochTokenError (const "Right") ok)
      putStrLn ("drift " ++ either renderEpochTokenError (const "Right") bad)
      putStrLn ("malformed " ++ either renderEpochTokenError (const "Right") mal)
    _ -> die "usage: fps | warm FP FP | store FP FP"
'''
def run(cmd, cwd, timeout=900):
    return subprocess.run(cmd, capture_output=True, text=True, cwd=str(cwd), timeout=timeout)
def build_harness(work: Path) -> Path:
    ghc = os.environ.get("GHC") or shutil.which("ghc"); assert ghc, "ghc 9.14 not on PATH"
    owned = [GHCD / n for n in ("GHC/Driver/Daemon.hs", "DaemonWarmCache.hs", "GhcdMcpEpoch.hs", "GhcdMcpTypes.hs", "IncrementalChecker.hs")] + [Path(__file__)]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return BIN
    BIN.parent.mkdir(parents=True, exist_ok=True); harness = work / "Harness.hs"; harness.write_text(HARNESS, encoding="utf-8")
    proc = run([ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
      "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
      f"-i{GHCD}", "-o", str(BIN), "-outputdir", str(BIN.parent / "obj"),
      str(harness)], ROOT)
    assert proc.returncode == 0, (proc.stdout + proc.stderr)[-3000:]
    return BIN
class DaemonEpochTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w275s5c-")
        cls.work = Path(cls.tmp.name); cls.bin = build_harness(cls.work)
        cls.f0, cls.f1 = fp(), fp(r="rts-abi-8")
        out = {}
        for mode, extra in (("fps", []), ("warm", [cls.f0, cls.f1]), ("store", [cls.f0, cls.f1])):
            proc = run([str(cls.bin), mode, *extra], cls.work, 300)
            assert proc.returncode == 0, proc.stderr[-2000:]
            out[mode] = dict(line.split(" ", 1) if " " in line else (line, "")
                             for line in proc.stdout.splitlines())
            out[mode + "_raw"] = proc.stdout
        cls.out = out
    @classmethod
    def tearDownClass(cls) -> None: cls.tmp.cleanup()
    def test_1_regression_sha_vectors_and_oracle(self) -> None:
        f = self.out["fps"]
        self.assertEqual(f["empty"], hashlib.sha256(b"").hexdigest()); self.assertEqual(f["abc"], hashlib.sha256(b"abc").hexdigest())
        self.assertEqual(f["long"], hashlib.sha256(b"x" * 200).hexdigest())
        self.assertEqual(f["base"], self.f0)
        self.assertEqual(f["sock"], f"ghcd-{self.f0[:16]}")
        self.assertEqual(f["checkok"], "Right")
        self.assertEqual(self.out["warm"]["cold"], f'dirty=["A","B"] cached=[] epoch={self.f0}')
        self.assertEqual(self.out["warm"]["same"], "dirty=[] cached=[\"A\",\"B\"]"); self.assertEqual(self.out["warm"]["legacy"], "dirty=[\"A\",\"B\"] cached=[]")
        self.assertTrue(self.out["store"]["ok"].startswith("Right")); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_2_positive_each_input_rekeys(self) -> None:
        f = self.out["fps"]
        self.assertEqual(f["base"], f["again"])
        for drift in ("compiler", "rts", "opt", "triple"): self.assertNotEqual(f["base"], f[drift], drift)
    def test_3_negative_drift_malformed_unbound_refused(self) -> None:
        f, w, s = self.out["fps"], self.out["warm"], self.out["store"]
        self.assertIn("mismatch", f["checkbad"]); self.assertIn("malformed", f["checkmalformed"])
        self.assertEqual(f["sockbad"], "Nothing")
        self.assertEqual(w["drift"], "dirty=[\"A\",\"B\"] cached=[]")
        self.assertIn("mismatch", w["checkdrift"]); self.assertIn("malformed", w["malformed"]); self.assertIn("malformed", w["newmalformed"])
        self.assertEqual(s["binds"], "[False,True,True,False] bound=" + self.f0)
        self.assertIn("mismatch", s["drift"]); self.assertIn("malformed", s["malformed"])
if __name__ == "__main__": unittest.main()
