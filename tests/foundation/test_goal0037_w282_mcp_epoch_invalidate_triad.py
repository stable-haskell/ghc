#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w282-s7c: MCP epoch invalidation on artifact edits + clean cancel.

Regression: edits naming sealed .hi/.bmstg artifacts were accepted
(silently minting a child epoch), dispatchOne bypassed the W280/W281
schema+epoch gates, and checkMcpRequestEpoch validated only the first
epoch token under a presented daemon_epoch. (+): valid .ws edits under
the bound fingerprint mint an epoch; fresh warm plans cache.
(-): artifact edits, mismatched fingerprints, stale second epochs and
cancelled/stale warm plans refuse fail-closed and mutate nothing.
"""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / "native-hs/ghcd/GhcdMcpTools.hs"; CACHE = ROOT / "native-hs/ghcd/DaemonWarmCache.hs"
RPC = ROOT / "native-hs/ghcd/GhcdMcpJsonRpc.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Control.Concurrent.MVar (MVar)
import Data.Maybe (isJust)
import DaemonWarmCache
import GhcdMcpEpoch
import GhcdMcpJson (JVal (..), renderJson)
import GhcdMcpJsonRpc (RpcEnv (..), dispatch, dispatchOne)
import GhcdMcpTools
import IncrementalChecker (HSig (..), Hash256 (..), ModGraph, buildModGraph)
flat :: String -> String
flat = map (\c -> if c == '\n' then '~' else c)
fpA, fpB :: String
fpA = replicate 64 'a'; fpB = replicate 64 'b'
sig :: Integer -> HSig
sig n = HSig (Hash256 (fromInteger n) 0 0 0)
graph :: ModGraph
graph = buildModGraph [("A", []), ("B", ["A"])]
entries :: [(String, HSig, HSig)]
entries = [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
wc :: Either String ([String], [String], WarmCache) -> String
wc (Left e) = "LEFT:" ++ flat e
wc (Right (d, c, w)) = "OK:" ++ show d ++ "/" ++ show c ++ "/gen=" ++ show (warmCacheGeneration w) ++ "/mods=" ++ show (warmCacheModules w)
vs :: Either String [TextEdit] -> String
vs (Left e) = "LEFT:" ++ flat e
vs (Right _) = "OK"
spec :: String -> String -> String
spec f fp = "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ghcd.speculate_patch\",\"params\":{\"base_epoch\":0,\"daemon_epoch\":\"" ++ fp ++ "\",\"edits\":[{\"file\":\"" ++ f ++ "\",\"start_line\":2,\"end_line\":2,\"replacement\":[\"def f x = (+ x 1)\"]}]}}"
chkE :: MVar EpochStore -> String -> IO String
chkE mv s = case validateMcpRequestText s of
  Left e -> pure ("schema:" ++ show (mreCode e) ++ ":" ++ flat (mreMessage e))
  Right r -> do
    x <- checkMcpRequestEpoch mv r
    pure (case x of Right _ok -> "OK"; Left e -> show (mreCode e) ++ ":" ++ flat (mreMessage e))
dj :: Maybe JVal -> String
dj Nothing = "NOTHING"
dj (Just v) = flat (renderJson v)
main :: IO ()
main = do
  mv <- newStore
  _ <- baseEpoch mv [("A.ws", ["sig f :: Int -> Int", "def f x = x"])] []
  _ <- bindStoreFingerprint mv fpA
  let env = RpcEnv mv
  dHi <- dispatch env (spec "A.hi" fpA)
  dBm <- dispatch env (spec "A.bmstg" fpA)
  dBad <- dispatch env (spec "A.ws" fpB)
  live1a <- lookupEpoch mv 1
  dOk <- dispatch env (spec "A.ws" fpA)
  live1b <- lookupEpoch mv 1
  dCancel <- dispatchOne env (JObject [("jsonrpc", JString "2.0"), ("id", JNumber 9), ("method", JString "$/cancelRequest"), ("params", JObject [("requestId", JNumber 1)])])
  dCancelN <- dispatch env "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"requestId\":1}}"
  stale2 <- chkE mv ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ghcd.check_equiv\",\"params\":{\"old_epoch\":0,\"new_epoch\":9999,\"daemon_epoch\":\"" ++ fpA ++ "\",\"symbol\":\"f\"}}")
  ok2 <- chkE mv ("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ghcd.check_equiv\",\"params\":{\"old_epoch\":0,\"new_epoch\":0,\"daemon_epoch\":\"" ++ fpA ++ "\",\"symbol\":\"f\"}}")
  let base = emptyWarmCache; g0 = warmCacheGeneration base
      fresh = planWarmRecompileForEpochQG g0 False fpA "s" graph base entries
      sealed = case fresh of Right (_, _, w) -> w; Left _e -> base
      flipped = planWarmRecompileForEpochQG (warmCacheGeneration sealed) False fpB "s" graph sealed entries
      again = planWarmRecompileForEpochQG (warmCacheGeneration sealed) False fpA "s" graph sealed entries
      canc = planWarmRecompileForEpochQG (warmCacheGeneration sealed) True fpA "s" graph sealed entries
      artE = [("A.hi", sig 1, sig 11)]
      art = planWarmRecompileForEpochQG (warmCacheGeneration sealed) False fpA "s" graph sealed artE
      leg = planWarmRecompile graph sealed (entries ++ artE)
  mapM_ putStrLn
    [ "vhi:" ++ vs (validateSpeculateArgs [TextEdit "A.hi" 1 1 ["x"]])
    , "vbm:" ++ vs (validateSpeculateArgs [TextEdit "A.BMSTG" 1 1 ["x"]])
    , "vws:" ++ vs (validateSpeculateArgs [TextEdit "A.ws" 1 1 ["x"]])
    , "dhi:" ++ maybe "NOTHING" flat dHi
    , "dbm:" ++ maybe "NOTHING" flat dBm
    , "dbadfp:" ++ maybe "NOTHING" flat dBad
    , "nomint:" ++ show (isJust live1a)
    , "dok:" ++ maybe "NOTHING" flat dOk
    , "minted:" ++ show (isJust live1b)
    , "cancel:" ++ dj dCancel
    , "cancelnotif:" ++ maybe "NOTHING" flat dCancelN
    , "stale2:" ++ stale2
    , "ok2:" ++ ok2
    , "wcfresh:" ++ wc fresh
    , "wcflip:" ++ wc flipped
    , "wcagain:" ++ wc again
    , "wccancel:" ++ wc canc ++ "/gen=" ++ show (warmCacheGeneration sealed)
    , "wcart:" ++ wc art
    , "wcleg:" ++ show leg ]
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    pkgs = ["base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath"]
    with tempfile.TemporaryDirectory(prefix="w282-s7c-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/codegen", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0; subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/ghcd'}", f"-i{w/'native-hs/codegen'}", f"-i{w/'native-hs/declscc'}", f"-i{w}"]
        flags = [x for p in pkgs for x in ("-package", p)]
        r = subprocess.run([ghc, "--make", "-j2", "-O1", *STRICT, "-hide-all-packages", *flags, *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")], cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=180)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        t, c, r = TOOLS.read_text(), CACHE.read_text(), RPC.read_text()
        self.assertTrue(all(x in t for x in ("artifact edit refused", "goBound", "validateSpeculateArgs")))
        self.assertTrue(all(x in c for x in ("artifactName", "planWarmRecompileForEpochQG")))
        self.assertTrue(all(x in r for x in ("checkMcpRequestEpoch", "mcpCancelTargetId", "validateSpeculateArgs")))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_regression(self):
        self.assertIn("artifact edit refused", self.o.get("vhi", "")); self.assertIn("artifact edit refused", self.o.get("vbm", ""))
        self.assertIn('"code":-32602', self.o.get("dhi", "")); self.assertIn("artifact", self.o.get("dhi", ""))
        self.assertIn('"code":-32602', self.o.get("dbm", "")); self.assertEqual(self.o.get("nomint"), "False")
        self.assertTrue(self.o.get("stale2", "").startswith("-32000:"), self.o.get("stale2")); self.assertIn("9999", self.o.get("stale2", ""))
    def test_positive(self):
        self.assertEqual(self.o.get("vws"), "OK"); self.assertEqual(self.o.get("ok2"), "OK"); self.assertEqual(self.o.get("minted"), "True")
        self.assertIn('"epoch":1', self.o.get("dok", ""))
        self.assertTrue(self.o.get("wcfresh", "").startswith('OK:["A","B"]/[]/gen=1'), self.o.get("wcfresh"))
        self.assertTrue(self.o.get("wcagain", "").startswith('OK:[]/["A","B"]'), self.o.get("wcagain"))
    def test_negative(self):
        self.assertIn('"code":-32000', self.o.get("dbadfp", "")); self.assertIn("mismatch", self.o.get("dbadfp", ""))
        self.assertIn('"result":null', self.o.get("cancel", "")); self.assertEqual(self.o.get("cancelnotif"), "NOTHING")
        self.assertTrue(self.o.get("wcflip", "").startswith('OK:["A","B"]/[]'), self.o.get("wcflip"))
        self.assertIn("cancelled", self.o.get("wccancel", "")); self.assertTrue(self.o.get("wccancel", "").endswith("/gen=1"))
        self.assertIn("artifact", self.o.get("wcart", "")); self.assertNotIn("A.hi", self.o.get("wcleg", ""))
if __name__ == "__main__": unittest.main()
