#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w279-s7c: daemon warm-cache memory bound + epoch flips.

Regression: the sealed warm cache grew without bound and had no
eviction order, so rapid flag/source flips could retain every module
ever seen. Positive (+): sealing is capacity-bounded with LRU
eviction (least-recently touched dropped, MRU kept), same epoch+seal
still reuses, and repeated A->B->A epoch/seal/capacity flips each
invalidate deterministically (all dirty, nothing cached). Negative
(-): capacities <1 or >65536, malformed epoch fingerprints and
malformed MCP queries refuse fail-closed.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / "native-hs/ghcd/DaemonWarmCache.hs"
TOOLS = ROOT / "native-hs/ghcd/GhcdMcpTools.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import DaemonWarmCache
import GHC.Driver.Daemon (DaemonEpochInputs (..), daemonEpochFingerprint)
import GhcdMcpTools (McpQuery (..), boundedQuerySealOf, validateWarmCacheCapacity)
import IncrementalChecker (HSig (..), Hash256 (..), ModGraph, buildModGraph)
flat :: String -> String
flat = map (\c -> if c == '\n' then '~' else c)
sig :: Integer -> HSig
sig n = HSig (Hash256 (fromInteger n) 0 0 0)
fp1, fp2 :: String
fp1 = daemonEpochFingerprint (DaemonEpochInputs "ghc-9.14.1" "rtsA" "1" "aarch64-darwin")
fp2 = daemonEpochFingerprint (DaemonEpochInputs "ghc-9.14.1" "rtsB" "1" "aarch64-darwin")
graph :: ModGraph
graph = buildModGraph [("A", []), ("B", ["A"]), ("C", ["A"])]
e :: [(String, HSig, HSig)]
e = [("A", sig 1, sig 11), ("B", sig 2, sig 22), ("C", sig 3, sig 33)]
seal1, seal2 :: String
seal1 = case boundedQuerySealOf 2 (McpQuery [] ["base"] False "1") of Right s -> s; Left _ -> "bad"
seal2 = case boundedQuerySealOf 3 (McpQuery [] ["base"] False "1") of Right s -> s; Left _ -> "bad"
eOf :: Either String a -> String
eOf (Right _) = "RIGHT"; eOf (Left x) = "LEFT:" ++ flat x
dOf :: Either String ([String], [String], WarmCache) -> String
dOf (Right (d, c, w)) = show d ++ "/" ++ show c ++ "/sz=" ++ show (warmCacheSize w) ++ "/mods=" ++ show (warmCacheModules w)
dOf (Left x) = "LEFT:" ++ flat x
main :: IO ()
main = do
  let cap2 = case newWarmCacheBounded 2 fp1 seal1 of Right w -> w; Left _ -> emptyWarmCache
      r1 = planWarmRecomputeOf cap2
      big = case newWarmCacheBounded 99 fp1 seal1 of Right w -> w; Left _ -> emptyWarmCache
      rBig = planWarmRecompileForEpochQ fp1 seal1 graph big e
      bigC = case rBig of Right (_, _, w) -> w; Left _ -> emptyWarmCache
      shrunk = withWarmCacheCapacity 2 bigC
      r2 = planWarmRecompileForEpochQ fp1 seal1 graph cap2 [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
      c2 = case r2 of Right (_, _, w) -> w; Left _ -> cap2
      touch = [("C", sig 3, sig 33), ("B", sig 2, sig 22), ("A", sig 1, sig 11)]
      rTouch = planWarmRecompileForEpochQ fp1 seal1 graph c2 touch
      tC = case rTouch of Right (_, _, w) -> w; Left _ -> c2
      rSame = planWarmRecompileForEpochQ fp1 seal1 graph tC touch
      flip1 = planWarmRecompileForEpochQ fp2 seal1 graph tC touch
      fC = case flip1 of Right (_, _, w) -> w; Left _ -> tC
      flip2 = planWarmRecompileForEpochQ fp1 seal1 graph fC touch
      fC2 = case flip2 of Right (_, _, w) -> w; Left _ -> fC
      flip3 = planWarmRecompileForEpochQ fp2 seal1 graph fC2 touch
      fC3 = case flip3 of Right (_, _, w) -> w; Left _ -> fC2
      backA = planWarmRecompileForEpochQ fp1 seal1 graph fC3 touch
      sealFlip = planWarmRecompileForEpochQ fp1 seal2 graph tC touch
      badFlip = planWarmRecompileForEpochQ "zz" seal1 graph tC touch
      out = [ "cap2:" ++ dOf r1
            , "cap2mod:" ++ show (warmCacheModules (case r1 of Right (_,_,w) -> w; Left _ -> cap2))
            , "default-cap:" ++ show (warmCacheCapacity emptyWarmCache)
            , "big:" ++ dOf rBig
            , "shrunk:" ++ eOf (fmap (\w -> (warmCacheCapacity w, warmCacheModules w)) shrunk) ++ "/" ++
                (case shrunk of Right w -> show (warmCacheModules w); Left _ -> "-")
            , "same2:" ++ dOf r2
            , "touch:" ++ dOf rTouch
            , "resame:" ++ dOf rSame
            , "flipB:" ++ dOf flip1, "flipA:" ++ dOf flip2, "flipB2:" ++ dOf flip3, "backA:" ++ dOf backA
            , "sealflip:" ++ dOf sealFlip
            , "badfp:" ++ eOf (fmap (\(_,_,_) -> ()) badFlip)
            , "seal-diff:" ++ show (seal1 /= seal2)
            , "cap0:" ++ eOf (fmap (\_ -> ()) (newWarmCacheBounded 0 fp1 seal1))
            , "capneg:" ++ eOf (fmap (\_ -> ()) (newWarmCacheBounded (-3) fp1 seal1))
            , "caphuge:" ++ eOf (fmap (\_ -> ()) (newWarmCacheBounded 65537 fp1 seal1))
            , "capmax:" ++ eOf (fmap (\_ -> ()) (newWarmCacheBounded 65536 fp1 seal1))
            , "newbadfp:" ++ eOf (fmap (\_ -> ()) (newWarmCacheBounded 2 "nope" seal1))
            , "shrink0:" ++ eOf (fmap (\_ -> ()) (withWarmCacheCapacity 0 bigC))
            , "valcap0:" ++ eOf (fmap (\_ -> ()) (validateWarmCacheCapacity 0))
            , "valcaphuge:" ++ eOf (fmap (\_ -> ()) (validateWarmCacheCapacity 70000))
            , "valcapok:" ++ eOf (fmap (\_ -> ()) (validateWarmCacheCapacity 1024))
            , "bsealbadq:" ++ eOf (fmap (\_ -> ()) (boundedQuerySealOf 2 (McpQuery ["-package-db"] [] False "")))
            , "bsealbadcap:" ++ eOf (fmap (\_ -> ()) (boundedQuerySealOf 0 (McpQuery [] [] False "")))
            ]
  mapM_ putStrLn out
  where
    planWarmRecomputeOf c = planWarmRecompileForEpochQ fp1 seal1 graph c e
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    pkgs = ["base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath"]
    with tempfile.TemporaryDirectory(prefix="w279-s7c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/codegen", "native-hs/declscc"],
                             cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0; subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/ghcd'}", f"-i{w/'native-hs/codegen'}", f"-i{w/'native-hs/declscc'}", f"-i{w}"]
        flags = [x for p in pkgs for x in ("-package", p)]
        r = subprocess.run([ghc, "--make", "-j2", "-O0", *STRICT, "-hide-all-packages", *flags, *incs,
            "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")],
            cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=120)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertTrue(all(x in CACHE.read_text() for x in ("newWarmCacheBounded", "warmCacheSize", "trimWarmCache", "wcOrder")))
        self.assertTrue(all(x in TOOLS.read_text() for x in ("boundedQuerySealOf", "validateWarmCacheCapacity", "mcpMaxWarmCacheCapacity")))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_unbounded(self):
        caps = self.o.get("cap2", "")
        self.assertIn("/sz=2/", caps); self.assertEqual(self.o.get("cap2mod"), '["B","C"]')
        self.assertEqual(self.o.get("touch", "").split("/mods=")[-1], '["A","B"]')
    def test_positive_bounded_reuse_and_flips(self):
        self.assertEqual(self.o.get("same2"), '["A","B"]/[]/sz=2/mods=["A","B"]')
        self.assertEqual(self.o.get("resame"), '["C"]/["A","B"]/sz=2/mods=["A","B"]')
        for k in ("flipB", "flipA", "flipB2", "backA", "sealflip"):
            self.assertTrue(self.o[k].startswith('["A","B","C"]/[]'), (k, self.o[k]))
            self.assertIn("/sz=2/", self.o[k])
        self.assertIn('["B","C"]', self.o.get("shrunk", ""))
        self.assertEqual(self.o.get("seal-diff"), "True"); self.assertEqual(self.o.get("valcapok"), "RIGHT")
        self.assertEqual(self.o.get("capmax"), "RIGHT")
    def test_negative_refusals(self):
        for k in ("cap0", "capneg", "caphuge", "valcap0", "valcaphuge", "bsealbadcap", "shrink0"):
            self.assertIn("capacity refused", self.o.get(k, ""), k)
        self.assertIn("malformed fingerprint", self.o.get("newbadfp", ""))
        self.assertIn("malformed fingerprint", self.o.get("badfp", ""))
        self.assertIn("flag-like", self.o.get("bsealbadq", ""))
if __name__ == "__main__": unittest.main()
