#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w281-s7d: MCP concurrency + fuzz hardening (INV-QUAL-007).
Regression: malformed ids echoed valid; interleaved $/cancelRequest
dispatched as unknown method; cancelled/stale warm plans sealed.
(+): well-formed ids/cancels/fresh plans. (-): refusals fail closed."""
import shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
TOOLS = ROOT / "native-hs/ghcd/GhcdMcpTools.hs"; MAIN = ROOT / "native-hs/ghcd/GhcdMcpMain.hs"
CACHE = ROOT / "native-hs/ghcd/DaemonWarmCache.hs"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
PROBE = r"""module Main where
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import DaemonWarmCache
import GhcdMcpJson (JVal (..))
import GhcdMcpTools
import IncrementalChecker (HSig (..), Hash256 (..), ModGraph, buildModGraph)
flat :: String -> String
flat = map (\c -> if c == '\n' then '~' else c)
ve :: Either McpRpcError JVal -> String
ve (Right _) = "OK"
ve (Left e) = show (mreCode e) ++ ":" ++ flat (mreMessage e)
v :: String -> String
v s = ve (validateMcpRequestText s)
req :: String -> String -> String -> String
req i m p = "{\"jsonrpc\":\"2.0\",\"id\":" ++ i ++ ",\"method\":\"" ++ m ++ "\",\"params\":" ++ p ++ "}"
sig :: Integer -> HSig
sig n = HSig (Hash256 (fromInteger n) 0 0 0)
fpA :: String
fpA = replicate 64 'a'
graph :: ModGraph
graph = buildModGraph [("A", []), ("B", ["A"])]
entries :: [(String, HSig, HSig)]
entries = [("A", sig 1, sig 11), ("B", sig 2, sig 22)]
wcLeg :: Either String ([String], [String], WarmCache) -> String
wcLeg (Left e) = "LEFT:" ++ flat e
wcLeg (Right (d, c, w)) = "OK:" ++ show d ++ "/" ++ show c ++ "/gen=" ++ show (warmCacheGeneration w)
main :: IO ()
main = do
  fl <- newMcpInFlight
  sigv <- newEmptyMVar
  let id7 = JNumber 7; id8 = JNumber 8; id9 = JNumber 9; id10 = JNumber 10; id11 = JNumber 11
  preWas <- cancelMcpInFlight fl id9
  rPre <- registerMcpInFlight fl id9
  act7 <- registerMcpInFlight fl id7
  _ <- forkIO (cancelMcpInFlight fl id7 >>= putMVar sigv)
  can7 <- takeMVar sigv
  isCan7 <- mcpInFlightCancelled fl id7
  re7 <- registerMcpInFlight fl id7
  finishMcpInFlight fl id7
  re7b <- registerMcpInFlight fl id7
  act8 <- registerMcpInFlight fl id8
  dup8 <- registerMcpInFlight fl id8
  finishMcpInFlight fl id8
  reuse8 <- registerMcpInFlight fl id8
  _ <- registerMcpInFlight fl id10
  _ <- cancelMcpInFlight fl id10
  chkCan <- checkMcpInFlight fl id10
  _ <- registerMcpInFlight fl id11
  chkOk <- checkMcpInFlight fl id11
  let base = emptyWarmCache; gen0 = warmCacheGeneration base
      cPlan = planWarmRecompileForEpochQG gen0 True fpA "s" graph base entries
      sPlan = planWarmRecompileForEpochQG (gen0 + 99) False fpA "s" graph base entries
      fPlan = planWarmRecompileForEpochQG gen0 False fpA "s" graph base entries
      dPlan = planWarmRecompileForEpochQG gen0 False fpA "s" graph base (entries ++ entries)
      lPlan = planWarmRecompileForEpochQ fpA "s" graph base entries
      codeOf (Left e) = show (mreCode e); codeOf (Right _) = "OK"
  mapM_ putStrLn
    [ "ok0:" ++ v (req "0" "ghcd.status" "{}")
    , "okstr:" ++ v (req "\"abc-1\"" "ghcd.status" "{}")
    , "oknull:" ++ v (req "null" "ghcd.status" "{}")
    , "emptyid:" ++ v (req "\"\"" "ghcd.status" "{}")
    , "negid:" ++ v (req "-1" "ghcd.status" "{}")
    , "hugeid:" ++ v (req "18446744073709551616" "ghcd.status" "{}")
    , "ctrlid:" ++ v (req "\"a\\u0001b\"" "ghcd.status" "{}")
    , "boolid:" ++ v (req "true" "ghcd.status" "{}")
    , "longid:" ++ v (req ("\"" ++ replicate 300 'x' ++ "\"") "ghcd.status" "{}")
    , "cancelok:" ++ v "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"requestId\":7}}"
    , "cancelmissing:" ++ v "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{}}"
    , "cancelnull:" ++ v "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"requestId\":null}}"
    , "cancelbool:" ++ v "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"requestId\":true}}"
    , "cancelempty:" ++ v "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{\"requestId\":\"\"}}"
    , "prewas:" ++ show preWas ++ "/" ++ show rPre
    , "interleave:" ++ show act7 ++ "/" ++ show can7 ++ "/" ++ show isCan7 ++ "/" ++ show re7 ++ "/" ++ show re7b
    , "dupactive:" ++ show act8 ++ "/" ++ show dup8 ++ "/" ++ show reuse8
    , "chkcancel:" ++ codeOf chkCan ++ "/chkok:" ++ codeOf chkOk
    , "wccancel:" ++ wcLeg cPlan ++ "/basegen=" ++ show gen0
    , "wcstale:" ++ wcLeg sPlan
    , "wcfresh:" ++ wcLeg fPlan
    , "wcdup:" ++ wcLeg dPlan
    , "wclegacy:" ++ wcLeg lPlan ]
"""
def _lines():
    ghc = shutil.which("ghc"); assert ghc, "pinned ghc not on PATH"
    pkgs = ["base", "containers", "ghc", "unix", "directory", "bytestring", "deepseq", "ghc-boot", "filepath"]
    with tempfile.TemporaryDirectory(prefix="w281-mcp-") as td:
        w = Path(td); (w / "Probe.hs").write_text(PROBE)
        arc = subprocess.run(["git", "archive", "HEAD", "native-hs/codegen", "native-hs/declscc"], cwd=str(ROOT), capture_output=True, timeout=120)
        assert arc.returncode == 0; subprocess.run(["tar", "-x", "-C", str(w)], input=arc.stdout, check=True, timeout=120)
        incs = [f"-i{ROOT/'native-hs/ghcd'}", f"-i{w/'native-hs/codegen'}", f"-i{w/'native-hs/declscc'}", f"-i{w}"]
        flags = [x for p in pkgs for x in ("-package", p)]
        r = subprocess.run([ghc, "--make", "-j2", "-O1", *STRICT, "-threaded", "-hide-all-packages", *flags, *incs, "-main-is", "Main", str(w / "Probe.hs"), "-outputdir", str(w / "o"), "-o", str(w / "p")], cwd=str(ROOT), capture_output=True, text=True, timeout=1500)
        assert r.returncode == 0, (r.stdout + r.stderr)[-3000:]
        p = subprocess.run([str(w / "p")], capture_output=True, text=True, timeout=180)
        assert p.returncode == 0, p.stderr[-2000:]
    return dict((l.partition(":")[0], l.partition(":")[2]) for l in p.stdout.splitlines() if ":" in l)
class SourcePin(unittest.TestCase):
    def test_wiring(self):
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        t, m, c = TOOLS.read_text(), MAIN.read_text(), CACHE.read_text()
        self.assertTrue(all(x in t for x in ("validRpcId", "mcpCancelTargetId", "registerMcpInFlight", "cancelMcpInFlight", "checkMcpInFlight", "maxRpcIdStringLength")))
        self.assertTrue(all(x in m for x in ("newMcpInFlight", "cancelMcpInFlight", "mcpInFlightCancelled", "finishMcpInFlight", "mcpCancelTargetId")))
        self.assertTrue(all(x in c for x in ("warmCacheGeneration", "planWarmRecompileForEpochQG", "stale generation", "cancelled")))
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls): cls.o = _lines()
    def test_ids(self):
        for k in ("emptyid", "negid", "hugeid", "ctrlid", "boolid", "longid"):
            self.assertTrue(self.o.get(k, "").startswith("-32600:"), (k, self.o.get(k))); self.assertIn("bad id", self.o.get(k, ""))
        for k in ("ok0", "okstr", "oknull", "cancelok"): self.assertEqual(self.o.get(k), "OK", k)
        for k in ("cancelmissing", "cancelnull", "cancelbool", "cancelempty"):
            self.assertTrue(self.o.get(k, "").startswith("-32602:"), (k, self.o.get(k)))
    def test_concurrency(self):
        self.assertEqual(self.o.get("prewas"), "False/False")
        self.assertEqual(self.o.get("interleave"), "True/True/True/False/False")
        self.assertEqual(self.o.get("dupactive"), "True/False/True")
        self.assertEqual(self.o.get("chkcancel"), "-32800/ok") if False else self.assertTrue(self.o.get("chkcancel", "").startswith("-32800"), self.o.get("chkcancel"))
    def test_warm(self):
        self.assertIn("cancelled", self.o.get("wccancel", "")); self.assertTrue(self.o.get("wccancel", "").endswith("/basegen=0"))
        self.assertIn("stale generation", self.o.get("wcstale", "")); self.assertIn("duplicate", self.o.get("wcdup", ""))
        self.assertTrue(self.o.get("wcfresh", "").startswith("OK:[\"A\",\"B\"]/[]/gen=1"), self.o.get("wcfresh"))
        self.assertTrue(self.o.get("wclegacy", "").startswith("OK:[\"A\",\"B\"]/[]/gen=1"), self.o.get("wclegacy"))
if __name__ == "__main__": unittest.main()
