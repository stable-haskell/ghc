#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w277-s5c: MCP warm-cache epoch + per-query isolation.

Regression: identical ABI/content under a different compiler/RTS epoch
or a different per-query flags/package-db selection stayed cached, so
stale bytecode leaked across queries. Positive (+): same epoch+seal
reuses, body-only edits keep early cutoff, legacy path preserved.
Negative (-): epoch change, seal change, malformed fingerprints and
malformed selections (flag-like/whitespace package-db, bad package
name, unknown opt tier) all refuse or invalidate fail-closed.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / "native-hs/ghcd/DaemonWarmCache.hs"
TOOLS = ROOT / "native-hs/ghcd/GhcdMcpTools.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Data.List (isInfixOf)
import DaemonWarmCache
import GHC.Driver.Daemon (DaemonEpochInputs (..), daemonEpochFingerprint)
import GhcdMcpTools
import IncrementalChecker (HSig (..), Hash256 (..), ModGraph, buildModGraph)
flat :: String -> String
flat = map (\c -> if c == '\n' then '~' else c)
sig :: Integer -> HSig
sig n = HSig (Hash256 (fromInteger n) 0 0 0)
fp1, fp2 :: String
fp1 = daemonEpochFingerprint (DaemonEpochInputs "ghc-9.14.1" "rtsA" "1" "aarch64-darwin")
fp2 = daemonEpochFingerprint (DaemonEpochInputs "ghc-9.14.1" "rtsB" "1" "aarch64-darwin")
graph :: ModGraph
graph = buildModGraph [("A", []), ("B", ["A"])]
entries :: [(String, HSig, HSig)]
entries = [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
q1, q2 :: McpQuery
q1 = McpQuery ["/db/one"] ["base"] False "1"
q2 = McpQuery ["/db/two"] ["base"] False "1"
seal1, seal2 :: String
seal1 = querySealOf q1; seal2 = querySealOf q2
planE :: Either String a -> String
planE (Right _) = "RIGHT"; planE (Left e) = "LEFT:" ++ flat e
dirtyOf :: Either String ([String], [String], WarmCache) -> String
dirtyOf (Right (d, c, _)) = show d ++ "/" ++ show c
dirtyOf (Left e) = "LEFT:" ++ flat e
main :: IO ()
main = do
  let r1 = planWarmRecompileForEpochQ fp1 seal1 graph emptyWarmCache entries
      cache1 = case r1 of Right (_, _, c) -> c; Left _ -> emptyWarmCache
      rSame = planWarmRecompileForEpochQ fp1 seal1 graph cache1 entries
      rEpoch = planWarmRecompileForEpochQ fp2 seal1 graph cache1 entries
      rSeal = planWarmRecompileForEpochQ fp1 seal2 graph cache1 entries
      rBad = planWarmRecompileForEpochQ "zz" seal1 graph cache1 entries
      bodyEdit = [("A", sig 1, sig 99), ("B", sig 2, sig 22)]
      rBody = planWarmRecompileForEpochQ fp1 seal1 graph cache1 bodyEdit
      cacheB = case rBody of Right (_, _, c) -> c; Left _ -> emptyWarmCache
      (legD, legC, _leg) = planWarmRecompile graph cacheB bodyEdit
      chk = checkWarmCacheEpochQ cache1
      out =
        [ "cold:" ++ dirtyOf r1
        , "same:" ++ dirtyOf rSame
        , "epoch:" ++ dirtyOf rEpoch
        , "seal:" ++ dirtyOf rSeal
        , "malformed:" ++ planE (fmap (\(_, _, _) -> ()) rBad)
        , "body:" ++ dirtyOf rBody
        , "legacy:" ++ show legD ++ "/" ++ show legC
        , "chk-ok:" ++ planE (chk fp1 seal1)
        , "chk-seal:" ++ planE (chk fp1 seal2)
        , "chk-epoch:" ++ planE (chk fp2 seal1)
        , "chk-badfp:" ++ planE (chk "XYZ" seal1)
        , "newq-bad:" ++ planE (fmap (\_ -> ()) (newWarmCacheQ "nope" seal1))
        , "cache-seal:" ++ show (warmCacheQuery cache1 == seal1 && warmCacheEpoch cache1 == fp1)
        , "val-ok:" ++ planE (fmap (\_ -> ()) (validateQueryArgs q1))
        , "val-def:" ++ planE (fmap (\_ -> ()) (validateQueryArgs defaultMcpQuery))
        , "val-flagdb:" ++ planE (fmap (\_ -> ()) (validateQueryArgs (McpQuery ["-package-db"] [] False "")))
        , "val-wsdb:" ++ planE (fmap (\_ -> ()) (validateQueryArgs (McpQuery ["/db/a b"] [] False "")))
        , "val-badpkg:" ++ planE (fmap (\_ -> ()) (validateQueryArgs (McpQuery [] ["bad name"] False "")))
        , "val-badopt:" ++ planE (fmap (\_ -> ()) (validateQueryArgs (McpQuery [] [] False "9")))
        , "seal-diff:" ++ show (seal1 /= seal2)
        , "seal-unambig:" ++ show (querySealOf (McpQuery ["ab"] [] False "") /= querySealOf (McpQuery [] ["ab"] False ""))
        , "res-ok:" ++ planE (checkResidentEpochQ fp1 seal1 fp1 seal1)
        , "res-seal:" ++ planE (checkResidentEpochQ fp1 seal1 fp1 seal2)
        , "res-epoch:" ++ planE (checkResidentEpochQ fp1 seal1 fp2 seal1)
        , "res-badfp:" ++ planE (checkResidentEpochQ fp1 seal1 "zz" seal1)
        , "res-unbound:" ++ planE (checkResidentEpochQ "" seal1 fp1 seal1)
        ]
  mapM_ putStrLn out
  putStrLn ("sealvar:" ++ show ("query seal mismatch" `isInfixOf` (case chk fp1 seal2 of Left e -> e; Right _ -> "")))
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    pkgs = ["base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath"]
    with tempfile.TemporaryDirectory(prefix="w277-s5c-") as td:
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
        c, t = CACHE.read_text(), TOOLS.read_text()
        self.assertTrue(all(x in c for x in ("planWarmRecompileForEpochQ", "wcQuery", "checkWarmCacheEpochQ")))
        self.assertTrue(all(x in t for x in ("McpQuery", "validateQueryArgs", "querySealOf", "checkResidentEpochQ")))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression_leak(self):
        self.assertEqual(self.o.get("seal"), '["A","B"]/[]'); self.assertEqual(self.o.get("epoch"), '["A","B"]/[]')
        self.assertIn("malformed fingerprint", self.o.get("malformed", ""))
    def test_positive_isolation(self):
        self.assertEqual(self.o.get("cold"), '["A","B"]/[]'); self.assertEqual(self.o.get("same"), '[]/["A","B"]')
        self.assertEqual(self.o.get("body"), '["A"]/["B"]'); self.assertEqual(self.o.get("legacy"), '[]/["A","B"]')
        self.assertEqual(self.o.get("chk-ok"), "RIGHT"); self.assertEqual(self.o.get("sealvar"), "True")
        self.assertEqual(self.o.get("cache-seal"), "True"); self.assertEqual(self.o.get("seal-diff"), "True")
        self.assertEqual(self.o.get("seal-unambig"), "True")
        self.assertEqual(self.o.get("val-ok"), "RIGHT"); self.assertEqual(self.o.get("val-def"), "RIGHT")
        self.assertEqual(self.o.get("res-ok"), "RIGHT")
    def test_negative_refusals(self):
        self.assertIn("query seal mismatch", self.o.get("chk-seal", ""))
        self.assertIn("epoch mismatch", self.o.get("chk-epoch", ""))
        self.assertIn("malformed fingerprint", self.o.get("chk-badfp", ""))
        self.assertIn("malformed fingerprint", self.o.get("newq-bad", ""))
        self.assertIn("flag-like", self.o.get("val-flagdb", "")); self.assertIn("whitespace", self.o.get("val-wsdb", ""))
        self.assertIn("invalid package name", self.o.get("val-badpkg", "")); self.assertIn("unknown opt tier", self.o.get("val-badopt", ""))
        self.assertIn("query seal mismatch", self.o.get("res-seal", ""))
        self.assertIn("epoch mismatch", self.o.get("res-epoch", ""))
        self.assertIn("malformed fingerprint", self.o.get("res-badfp", ""))
        self.assertIn("unbound resident epoch", self.o.get("res-unbound", ""))
if __name__ == "__main__": unittest.main()
